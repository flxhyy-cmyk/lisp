;;; TXTPICK.lsp -- 点选文字, 查明它显示为问号(?)的真正原因
;;; 命令: TXTPICK  逐个点选有问题的文字, 输出这条文字的详细诊断
;;;       TXTQM    统计整张图里"内容只有问号"的文字分布
;;; 用法: APPLOAD 加载后输入命令
;;; 注意: 本文件必须保存为 ANSI(GBK) 编码

(vl-load-com)

(setq *txp-fh* nil *txp-olderr* nil)
(setq *tq-st* nil *tq-blk* nil *tq-smp* nil *tq-n* 0)

;;; ---------- 基础工具 ----------

(defun txp:out (s)
  (princ (strcat "\n" s))
  (if *txp-fh* (write-line s *txp-fh*))
  (princ)
)

(defun txp:gv (nm / r)
  (setq r (vl-catch-all-apply 'getvar (list nm)))
  (if (vl-catch-all-error-p r) nil r)
)

(defun txp:ext (fn / p)
  (setq p (vl-string-position (ascii ".") fn 0 T))
  (if p (strcase (substr fn (+ p 2))) "")
)

(defun txp:split (s sep / res p)
  (while (setq p (vl-string-search sep s))
    (setq res (cons (substr s 1 p) res))
    (setq s (substr s (+ p 1 (strlen sep))))
  )
  (reverse (cons s res))
)

(defun txp:join (lst sep / r x)
  (setq r "")
  (foreach x lst
    (setq r (if (= r "") x (strcat r sep x)))
  )
  r
)

;; 在支持路径 / Windows字体目录 / 用户字体目录中查找文件
(defun txp:find1 (fn / r d)
  (setq r (findfile fn))
  (if (and (null r) (setq d (getenv "windir")))
    (setq r (findfile (strcat d "\\Fonts\\" fn)))
  )
  (if (and (null r) (setq d (getenv "localappdata")))
    (setq r (findfile (strcat d "\\Microsoft\\Windows\\Fonts\\" fn)))
  )
  r
)

;; 查找字体: .ttf 找不到时再试 .ttc (宋体在Windows里是 simsun.ttc)
(defun txp:findfont (fn / e r)
  (cond
    ((or (null fn) (= fn "")) nil)
    ((member (setq e (txp:ext fn)) '("SHX" "TTF" "TTC" "OTF"))
     (setq r (txp:find1 fn))
     (if (and (null r) (= e "TTF"))
       (setq r (txp:find1 (strcat (substr fn 1 (- (strlen fn) 3)) "ttc")))
     )
     (if (and (null r) (= e "TTC"))
       (setq r (txp:find1 (strcat (substr fn 1 (- (strlen fn) 3)) "ttf")))
     )
     r
    )
    ;; 注意: AutoLISP 的 or 只返回 T/nil, 要拿到路径必须用 cond
    (T (cond
         ((txp:find1 (strcat fn ".shx")))
         ((txp:find1 (strcat fn ".ttf")))
         ((txp:find1 (strcat fn ".ttc")))
       )
    )
  )
)

;; 该字体名看起来是否含汉字字形
(defun txp:cnfont-p (fn)
  (wcmatch (strcase fn T) "*hz*,*chinese*,*gbc*,*sim*,*song*,*hei*,*kai*,*fang*,*yahei*,*msyh*")
)

(defun txp:cnt (c lst / n x)
  (setq n 0)
  (foreach x lst (if (= x c) (setq n (1+ n))))
  n
)

(defun txp:cnthi (lst / n x)
  (setq n 0)
  (foreach x lst (if (> x 127) (setq n (1+ n))))
  n
)

(defun txp:cntsub (sub s / n p)
  (setq n 0 p 0)
  (while (and (< p (strlen s)) (setq p (vl-string-search sub s p)))
    (setq n (1+ n) p (+ p (strlen sub)))
  )
  n
)

;; 字节转十六进制, 只取前48个字节
(defun txp:hex (lst / out i dg c)
  (setq out "" i 0 dg "0123456789ABCDEF")
  (foreach c lst
    (if (< i 48)
      (setq out (strcat out (substr dg (1+ (/ c 16)) 1) (substr dg (1+ (rem c 16)) 1) " "))
    )
    (setq i (1+ i))
  )
  out
)

;; 图层状态说明
(defun txp:laystate (lay / ld fl col r)
  (setq r "")
  (if (setq ld (tblsearch "LAYER" lay))
    (progn
      (setq fl (cdr (assoc 70 ld)) col (cdr (assoc 62 ld)))
      (if (and fl (/= 0 (logand 1 fl))) (setq r (strcat r " [图层冻结]")))
      (if (and fl (/= 0 (logand 4 fl))) (setq r (strcat r " [图层锁定]")))
      (if (and col (< col 0)) (setq r (strcat r " [图层关闭]")))
    )
  )
  r
)

;; 字体行: 显示文件名和是否找到
(defun txp:fontline (label fn / p)
  (cond
    ((or (null fn) (= fn "")) (strcat "  " label ": (空)"))
    ((setq p (txp:findfont fn)) (strcat "  " label ": " fn "  -> 找到: " p))
    (T (strcat "  " label ": " fn "  -> 【本机找不到】"))
  )
)

;; 标注样式所用的文字样式名
(defun txp:dimtxsty (dn / d h ed)
  (if (and dn (setq d (tblsearch "DIMSTYLE" dn)) (setq h (cdr (assoc 340 d))))
    (progn
      (setq ed (vl-catch-all-apply 'entget (list h)))
      (if (and ed (not (vl-catch-all-error-p ed)))
        (cdr (assoc 2 ed))
      )
    )
  )
)

;; 取文字内容: TEXT/ATTRIB/ATTDEF/MTEXT, 其他类型返回 nil
(defun txp:gettext (ed / typ s x)
  (setq typ (cdr (assoc 0 ed)))
  (cond
    ((member typ '("TEXT" "ATTRIB" "ATTDEF"))
     (setq s (cdr (assoc 1 ed)))
     (if s s "")
    )
    ((= typ "MTEXT")
     (setq s "")
     (foreach x ed
       (if (member (car x) '(1 3))
         (setq s (strcat s (cdr x)))
       )
     )
     s
    )
    (T nil)
  )
)

;; 提取 MTEXT 内嵌字体名
(defun txp:inlinefonts (s / len pos ch e spec p res nm)
  (setq len (strlen s) pos 0)
  (while (and (< pos len) (setq pos (vl-string-search "\\" s pos)))
    (setq ch (substr s (+ pos 2) 1))
    (if (or (= ch "f") (= ch "F"))
      (if (setq e (vl-string-search ";" s pos))
        (progn
          (setq spec (substr s (+ pos 3) (max 0 (- e pos 2))))
          (if (setq p (vl-string-search "|" spec))
            (setq spec (substr spec 1 p))
          )
          (foreach nm (txp:split spec ",")
            (if (/= nm "")
              (if (or (= ch "F") (member (txp:ext nm) '("SHX" "TTF" "TTC")))
                (setq res (cons nm res))
              )
            )
          )
        )
      )
    )
    (setq pos (+ pos 2))
  )
  (reverse res)
)

;;; ---------- TXTPICK: 单个文字诊断 ----------

(defun txp:textpart (e ed typ / dn sty d f3 f4 s lst tot qn hi uc falt alt msgs inl nm hgt wf pct miss m)
  ;; 1. 文字样式与字体
  (setq dn (if (= typ "DIMENSION")
             (txp:dimtxsty (cdr (assoc 3 ed)))
             (cdr (assoc 7 ed))
           )
  )
  (setq sty (if dn dn "STANDARD"))
  (if (= typ "DIMENSION")
    (txp:out (strcat "标注样式: " (if (cdr (assoc 3 ed)) (cdr (assoc 3 ed)) "?")))
  )
  (txp:out (strcat "文字样式: " sty))
  (setq d (tblsearch "STYLE" sty) falt (txp:gv "FONTALT") f3 "" f4 "")
  (if d
    (progn
      (setq f3 (if (cdr (assoc 3 d)) (cdr (assoc 3 d)) "")
            f4 (if (cdr (assoc 4 d)) (cdr (assoc 4 d)) "")
      )
      (txp:out (txp:fontline "主字体" f3))
      (txp:out (txp:fontline "大字体" f4))
      (if (member (txp:ext f3) '("TTF" "TTC"))
        (txp:out "  (TrueType样式: CAD按字体名匹配系统字体, 文件名对不上不一定有问题)")
      )
    )
    (txp:out "  样式表里找不到这个样式(对象引用了不存在的样式)")
  )
  (txp:out (strcat "  替换字体 FONTALT: " (if (and falt (/= falt "")) falt "(未设置)")))

  ;; 2. 字高 / 宽度因子
  (setq hgt (cdr (assoc 40 ed)))
  (if hgt
    (txp:out (strcat "字高: " (rtos hgt 2 3)
                     (if (and (= typ "TEXT") (cdr (assoc 41 ed)))
                       (strcat "   宽度因子: " (rtos (cdr (assoc 41 ed)) 2 3))
                       ""
                     )
             )
    )
  )

  ;; 3. 内容分析
  (setq s (txp:gettext ed))
  (if (and (null s) (= typ "DIMENSION")) (setq s (cdr (assoc 1 ed))))
  (if (null s) (setq s ""))
  (setq lst (vl-string->list s) tot (length lst))
  (setq qn (txp:cnt 63 lst) hi (txp:cnthi lst) uc (txp:cntsub "\\U+" s))
  (txp:out "")
  (txp:out (strcat "内容(原样" (if (> tot 200) ", 只显示前200字节" "") "): "
                   (if (> tot 200) (substr s 1 200) s)))
  (txp:out (strcat "字节数=" (itoa tot) "  问号(0x3F)=" (itoa qn)
                   "  非ASCII字节(汉字等)=" (itoa hi) "  \\U+转义=" (itoa uc)))
  (txp:out (strcat "十六进制(前48字节): " (txp:hex lst)))

  ;; 另一接口读取(可能不存在, 出错就忽略)
  (if (member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF"))
    (progn
      (setq alt (vl-catch-all-apply 'getpropertyvalue
                  (list e (if (= typ "MTEXT") "Contents" "TextString"))))
      (if (and (not (vl-catch-all-error-p alt)) (= (type alt) 'STR) (/= alt s))
        (txp:out (strcat "另一接口读到的内容: " alt))
      )
    )
  )

  (setq inl (if (= typ "MTEXT") (txp:inlinefonts s) nil))
  (if inl (txp:out (strcat "MTEXT内嵌字体: " (txp:join inl ", "))))

  ;; 4. 判断
  (txp:out "")
  (txp:out "---- 判断 ----")
  (cond
    ;; 内容为空
    ((= tot 0)
     (txp:out "内容为空(标注则表示显示实测值), 这条不是问号问题.")
    )
    ;; 只有问号, 没有汉字
    ((and (> qn 0) (= hi 0) (= uc 0))
     (setq pct (/ (* 100 qn) tot))
     (txp:out (strcat "【内容里只有问号, 没有汉字】问号占 " (itoa pct) "%."))
     (txp:out "  CAD读到的内容里本来就是真正的问号(0x3F), 不是字体渲染出来的.")
     (txp:out "  可能原因:")
     (txp:out "   (1) 汉字在转换/保存(如导出T3、换代码页另存)时已经丢失;")
     (txp:out "   (2) 汉字没丢, 只是CAD读取时转不成当前代码页, 读出来就成了 ?.")
     (txp:out "  快速验证(直接分辨 1 和 2):")
     (txp:out (strcat "   用 STYLE 把样式 " sty " 的字体改成 simsun.ttc(宋体), 取消大字体, 然后 REGEN."))
     (txp:out "   汉字显示出来 -> 是(2), 内容没坏, 是字体/读取问题;")
     (txp:out "   还是问号 -> 是(1), 内容确实损坏, 只能向发图方要原图或手工重写.")
     (txp:out "  另外: 若同一位置手机端能看到汉字, 请把上面的十六进制和手机上的字发给我.")
    )
    ;; 内容含汉字, 看字体
    ((or (> hi 0) (> uc 0))
     (setq msgs nil miss nil)
     (if (null d)
       (setq msgs (cons (strcat "文字样式 " sty " 不存在, CAD会回退到默认字体") msgs))
     )
     (if (and (/= f3 "") (null (txp:findfont f3)))
       (setq miss T
             msgs (cons (strcat "主字体 " f3 " 本机找不到, CAD改用替换字体, 汉字缺字形就显示为 ?") msgs))
     )
     (if (and (/= f4 "") (null (txp:findfont f4)))
       (setq miss T
             msgs (cons (strcat "大字体 " f4 " 本机找不到, 汉字缺字库就显示为 ?") msgs))
     )
     (if (and (= f4 "") (/= f3 "")
              (member (txp:ext f3) '("SHX" ""))
              (not (txp:cnfont-p f3))
         )
       (setq msgs (cons (strcat "主字体 " f3 " 是西文SHX且没有设大字体, 它没有汉字字形, 汉字显示为 ?") msgs))
     )
     (foreach nm inl
       (if (null (txp:findfont nm))
         (setq miss T
               msgs (cons (strcat "MTEXT内嵌字体 " nm " 本机找不到") msgs))
       )
     )
     (if miss
       (cond
         ((or (null falt) (= falt ""))
          (setq msgs (cons "替换字体 FONTALT 没有设置, 缺字体时汉字无法被替换显示" msgs)))
         ((null (txp:findfont falt))
          (setq msgs (cons (strcat "替换字体 FONTALT=" falt " 本机找不到, 等于没有替换") msgs)))
         ((not (txp:cnfont-p falt))
          (setq msgs (cons (strcat "替换字体 FONTALT=" falt " 不含汉字字形, 替换后汉字仍然是 ?") msgs)))
       )
     )
     (if (and hgt (<= hgt 0.0))
       (setq msgs (cons "字高为 0 或负数, 文字无法正常显示" msgs))
     )
     (if msgs
       (progn
         (txp:out "【内容正常(含汉字), 问号是字体问题】原因:")
         (foreach m (reverse msgs)
           (txp:out (strcat "  - " m))
         )
         (txp:out "  处理: 补装缺的字体; 或用 STYLE 把该样式改成 simsun.ttc(宋体);")
         (txp:out "        或改成 simplex.shx + 大字体 gbcbig.shx; 或在 gcad.fmp 里加映射.")
       )
       (progn
         (txp:out "【内容正常(含汉字), 字体文件也都找到了】没有发现明显的缺字体.")
         (txp:out "  还可能是:")
         (txp:out "   (1) SHX/大字体里没有这些字(生僻字、繁体字); (2) 字体文件本身损坏;")
         (txp:out "   (3) 显示缓存, 先试 REGENALL.")
         (txp:out (strcat "  验证: 用 STYLE 把样式 " sty " 临时改成 simsun.ttc, 看汉字是否出现."))
       )
     )
    )
    ;; 其他
    (T
     (txp:out "内容里既没有汉字也没有问号, 不属于汉字变问号.")
    )
  )
)

(defun txp:report (r / e ed typ h lay blk c px)
  (setq e (car r) ed (entget e) typ (cdr (assoc 0 ed)))
  (setq h (cdr (assoc 5 ed)) lay (cdr (assoc 8 ed)))
  (txp:out "")
  (txp:out "==================== 文字诊断 ====================")
  (txp:out (strcat "对象类型: " typ "   句柄: " (if h h "?")))
  (txp:out (strcat "图层: " (if lay lay "?") (if lay (txp:laystate lay) "")))
  ;; 所在位置: 块内 或 空间
  (if (> (length r) 3)
    (progn
      (foreach c (nth 3 r)
        (setq blk (cons (cdr (assoc 2 (entget c))) blk))
      )
      (setq blk (reverse blk))
      (txp:out (strcat "所在块(由内到外): " (txp:join blk " < ")))
      (if (vl-some '(lambda (x) (vl-string-search "$0$" x)) blk)
        (txp:out "  块名含 $0$: 这是外部参照绑定(Bind)进来的内容")
      )
    )
    (txp:out (strcat "所在空间: " (if (= 1 (cdr (assoc 67 ed))) "图纸空间" "模型空间")))
  )
  (cond
    ((member typ '("ACAD_PROXY_ENTITY" "ACAD_ZOMBIE_ENTITY"))
     (txp:out (strcat "这是代理对象, 原类名: " (if (setq px (cdr (assoc 430 ed))) px "(未知)")))
     (txp:out "  自定义对象(如天正/探索者)缺少插件时, CAD用占位图形显示, 属于缺插件, 不是字体问题.")
    )
    ((not (member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF" "DIMENSION")))
     (txp:out "该对象不是普通文字, 请点选文字本身.")
     (if (= typ "INSERT")
       (txp:out "  这是块参照, 文字在块里面; 直接点文字应能选到块内的文字或属性.")
     )
    )
    (T (txp:textpart e ed typ))
  )
)

(defun txp:err (m)
  (if *txp-fh* (progn (close *txp-fh*) (setq *txp-fh* nil)))
  (if (and m (not (wcmatch (strcase m) "*BREAK*,*CANCEL*,*EXIT*")))
    (princ (strcat "\n出错: " m))
  )
  (setq *error* *txp-olderr*)
  (princ)
)

(defun c:TXTPICK (/ r res tmp rp)
  (setq *txp-olderr* *error* *error* txp:err)
  (setq tmp (getenv "TEMP"))
  (setq rp (strcat (if tmp tmp "C:") "\\TXTPICK_report.txt"))
  (setq *txp-fh* (open rp "w"))
  (txp:out (strcat "图纸: " (getvar "DWGPREFIX") (getvar "DWGNAME")))
  (princ "\n逐个点选显示为问号的文字, 回车结束.")
  (while (setq r (nentsel "\n选择显示为问号的文字(回车结束): "))
    (setq res (vl-catch-all-apply 'txp:report (list r)))
    (if (vl-catch-all-error-p res)
      (txp:out (strcat "  诊断这个对象时出错: " (vl-catch-all-error-message res)))
    )
  )
  (txp:out "")
  (txp:out "已结束. 若是误点了空白处, 请重新运行 TXTPICK.")
  (if *txp-fh*
    (progn
      (txp:out (strcat "报告已保存到: " rp))
      (close *txp-fh*)
      (setq *txp-fh* nil)
    )
  )
  (setq *error* *txp-olderr*)
  (vl-catch-all-apply 'textscr nil)
  (princ)
)

;;; ---------- TXTQM: 整图统计 ----------

;; 计数: sym 保存 ((键 总数 含汉字数 只有问号数) ...)
(defun txp:bump3 (sym key h q / lst p)
  (setq lst (eval sym))
  (if (setq p (assoc key lst))
    (set sym (subst (list key (1+ (nth 1 p)) (+ (nth 2 p) h) (+ (nth 3 p) q)) p lst))
    (set sym (cons (list key 1 h q) lst))
  )
)

;; 处理一个图元
(defun txp:qm1 (ed bn / s lst qn hi uc sty h q)
  (if (setq s (txp:gettext ed))
    (progn
      (setq lst (vl-string->list s))
      (setq qn (txp:cnt 63 lst) hi (txp:cnthi lst) uc (txp:cntsub "\\U+" s))
      (setq sty (strcase (if (cdr (assoc 7 ed)) (cdr (assoc 7 ed)) "STANDARD")))
      (setq h (if (or (> hi 0) (> uc 0)) 1 0))
      (setq q (if (and (> qn 0) (= hi 0) (= uc 0)) 1 0))
      (setq *tq-n* (1+ *tq-n*))
      (txp:bump3 '*tq-st* sty h q)
      (txp:bump3 '*tq-blk* bn h q)
      (if (and (= q 1) (< (length *tq-smp*) 10))
        (setq *tq-smp*
          (cons (list (cdr (assoc 5 ed)) bn (if (> (strlen s) 40) (substr s 1 40) s)) *tq-smp*)
        )
      )
    )
  )
)

;; 遍历所有块定义(含模型/图纸空间), 对每个图元调用 fn
(defun txp:walk (fn / b fl e ed bn ss i)
  (setq b (tblnext "BLOCK" T))
  (while b
    (setq fl (cdr (assoc 70 b)) bn (cdr (assoc 2 b)))
    (if (and fl (= 0 (logand 20 fl)))
      (progn
        (setq e (cdr (assoc -2 b)))
        (while e
          (setq ed (entget e))
          (if (= (cdr (assoc 0 ed)) "ENDBLK")
            (setq e nil)
            (progn
              (vl-catch-all-apply fn (list ed bn))
              (setq e (entnext e))
            )
          )
        )
      )
    )
    (setq b (tblnext "BLOCK"))
  )
  ;; 备用: 块遍历没扫到文字时用选择集
  (if (= *tq-n* 0)
    (if (setq ss (ssget "X" '((0 . "TEXT,MTEXT"))))
      (repeat (setq i (sslength ss))
        (setq i (1- i))
        (vl-catch-all-apply fn (list (entget (ssname ss i)) "(选择集)"))
      )
    )
  )
)

(defun c:TXTQM (/ n h q it k)
  (setq *tq-st* nil *tq-blk* nil *tq-smp* nil *tq-n* 0)
  (setq *txp-fh* nil)
  (princ "\n正在统计, 请稍候...")
  (txp:walk 'txp:qm1)
  (setq n 0 h 0 q 0)
  (foreach it *tq-st*
    (setq n (+ n (nth 1 it)) h (+ h (nth 2 it)) q (+ q (nth 3 it)))
  )
  (txp:out "")
  (txp:out "============ 问号文字统计 ============")
  (txp:out (strcat "文字总数: " (itoa n)))
  (txp:out (strcat "  含汉字(内容正常)的文字: " (itoa h)))
  (txp:out (strcat "  内容只有问号(没有汉字)的文字: " (itoa q)
                   "  (占 " (itoa (/ (* 100 q) (max 1 n))) "%)"))
  (txp:out "")
  (txp:out "[按文字样式]  总数 / 含汉字 / 只有?")
  (foreach it (reverse *tq-st*)
    (txp:out (strcat "  " (car it) "   " (itoa (nth 1 it)) " / " (itoa (nth 2 it)) " / " (itoa (nth 3 it))))
  )
  (txp:out "")
  (txp:out "[按所在块/空间](只列有问号的)  总数 / 含汉字 / 只有?")
  (setq k 0)
  (foreach it (reverse *tq-blk*)
    (if (and (> (nth 3 it) 0) (< k 30))
      (progn
        (setq k (1+ k))
        (txp:out (strcat "  " (car it) "   " (itoa (nth 1 it)) " / " (itoa (nth 2 it)) " / " (itoa (nth 3 it))))
      )
    )
  )
  (txp:out "")
  (txp:out "[样本: 只有问号的文字]")
  (if *tq-smp*
    (foreach it (reverse *tq-smp*)
      (txp:out (strcat "  句柄 " (car it) "  所在 " (cadr it) "  内容: " (caddr it)))
    )
    (txp:out "  (无)")
  )
  (txp:out "")
  (txp:out "[解读]")
  (cond
    ((= q 0)
     (txp:out "  没有发现内容只有问号的文字, 说明屏幕上的 ? 是字体显示造成的, 内容没坏.")
     (txp:out "  请用 TXTPICK 点选一条显示为 ? 的文字, 看它的样式和字体.")
    )
    ((= h 0)
     (txp:out "  整张图里没有读到任何含汉字的文字, 全是问号. 有两种可能:")
     (txp:out "   (1) 汉字在转换/保存时确实丢光了;")
     (txp:out "   (2) 汉字没丢, 只是CAD读取时转不成当前代码页.")
     (txp:out "  用 TXTPICK 点选一条, 按它给出的快速验证(把样式改成 simsun.ttc)即可分辨.")
    )
    (T
     (txp:out "  同一张图里既有含汉字的文字, 也有只有问号的文字, 损坏是局部的.")
     (txp:out "  对照上面的样式和块统计, 找出只有问号的集中在哪些样式/块, 再用 TXTPICK 点选分析.")
    )
  )
  (vl-catch-all-apply 'textscr nil)
  (princ)
)

;;; ---------- TXTVER: DWG 文件版本与代码页 ----------

;; 读取磁盘上DWG文件头6个字符, 如 AC1032
(defun txp:dwgver (path / f s)
  (if (and path (setq f (open path "r")))
    (progn
      (setq s (read-line f))
      (close f)
      (if (and s (>= (strlen s) 6)) (substr s 1 6) nil)
    )
  )
)

(defun txp:vername (v)
  (cond
    ((null v) "(读取失败)")
    ((= v "AC1014") "R14")
    ((= v "AC1015") "AutoCAD 2000")
    ((= v "AC1018") "AutoCAD 2004")
    ((= v "AC1021") "AutoCAD 2007")
    ((= v "AC1024") "AutoCAD 2010")
    ((= v "AC1027") "AutoCAD 2013")
    ((= v "AC1032") "AutoCAD 2018")
    (T "未知版本")
  )
)

(defun c:TXTVER (/ path v dcp scp)
  (setq path (strcat (getvar "DWGPREFIX") (getvar "DWGNAME")))
  (setq v (txp:dwgver path))
  (setq dcp (txp:gv "DWGCODEPAGE") scp (txp:gv "SYSCODEPAGE"))
  (princ "\n============ DWG 版本与代码页 ============")
  (princ (strcat "\n文件: " path))
  (princ (strcat "\n磁盘上的DWG版本: " (if v v "?") "  (" (txp:vername v) ")"))
  (princ (strcat "\n图纸代码页 DWGCODEPAGE: " (if dcp dcp "?")))
  (princ (strcat "\n系统代码页 SYSCODEPAGE: " (if scp scp "(无法读取)")))
  (princ (strcat "\n当前CAD版本 ACADVER: " (if (txp:gv "ACADVER") (txp:gv "ACADVER") "?")))
  (princ (strcat "\n当前CAD产品 PRODUCT: " (if (txp:gv "PRODUCT") (txp:gv "PRODUCT") "?")))
  (princ (strcat "\n界面语言 LOCALE: " (if (txp:gv "LOCALE") (txp:gv "LOCALE") "?")))
  (princ "\n---- 解读 ----")
  (cond
    ((null v)
     (princ "\n读不到文件头(文件可能被占用或路径含特殊字符), 把图纸另存到简单路径再试."))
    ((member v '("AC1014" "AC1015" "AC1018"))
     (princ "\n这是 2004 及更早的DWG格式: 文字以代码页(单字节/双字节)存放, 不是Unicode.")
     (princ "\n汉字能否正常显示取决于图纸代码页和读取方的处理, 不同软件(电脑/手机)处理不同, 就会一边正常一边是 ?.")
     (if (and scp dcp (/= (strcase scp) (strcase dcp)))
       (princ "\n注意: 系统代码页与图纸代码页不一致, 这是汉字变 ? 的常见原因.")
     )
    )
    (T
     (princ "\n这是 2007 及以上的DWG格式: 文字以Unicode存放, 一般不存在代码页问题.")
     (princ "\n如果这样的文件在电脑上读出来是 ?, 而手机正常, 要重点怀疑: 手机打开的并不是这同一份文件.")
    )
  )
  (princ)
)

(princ "\nTXTPICK / TXTQM / TXTVER 已加载. TXTPICK: 点选文字诊断; TXTQM: 整图问号文字统计; TXTVER: DWG版本与代码页.")
(princ)
