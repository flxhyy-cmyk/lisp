;;; ============================================================
;;; DBQ.LSP  v1.0
;;; CAD 标签自动排版系统
;;; 适用：配电柜/控制柜/铭牌批量标签生成
;;; ============================================================
;;; 使用方法：
;;;   1. 将本文件拷贝到 AutoCAD 支持路径
;;;   2. APPLOAD 加载 DBQ.LSP
;;;   3. 命令行输入 DBQ 启动
;;; ============================================================

(vl-load-com)

;;; 弹出对话框期间临时关闭动态输入(DYNMODE)，避免动态输入提示框残留在对话框上方；
;;; 对话框关闭后恢复原状态（原本就是关闭的则不改动）
(defun dbq:start-dialog (/ old ret)
  (setq old (getvar "DYNMODE"))
  (if (and old (> old 0)) (setvar "DYNMODE" (- old)))
  (setq ret (start_dialog))
  (if (and old (> old 0)) (setvar "DYNMODE" old))
  ret
)

;;; ─────────────────────────────────────────────────────────
;;; 初始化全局常量
;;; ─────────────────────────────────────────────────────────
(defun dbq:init ()
  ;; 标签尺寸（内框为主，外框自动跟随）
  (setq dbq:iw  (if (and (boundp '*dbq-iw*) *dbq-iw*) *dbq-iw* 79)  ; 文字矩形宽（主）
        dbq:ih  (if (and (boundp '*dbq-ih*) *dbq-ih*) *dbq-ih* 20)  ; 文字矩形高（主）
        ;; 外框尺寸：优先读用户输入，否则按内框+2派生
        dbq:ow  (if (and (boundp '*dbq-ow*) *dbq-ow*) *dbq-ow* (+ dbq:iw 2))
        dbq:oh  (if (and (boundp '*dbq-oh*) *dbq-oh*) *dbq-oh* (+ dbq:ih 2))
        dbq:io  (/ (- dbq:ow dbq:iw) 2.0)  ; 内外框间隙（动态计算）
        dbq:th  (if (and (boundp '*dbq-th*) *dbq-th*) *dbq-th* 10) ; 文字高度
        dbq:ns  (if (and (boundp '*dbq-ns*) *dbq-ns*) *dbq-ns* 5)  ; 压缩阈值（≤N字用WF=1居中）
        dbq:cb  (if (and (boundp '*dbq-cb*) *dbq-cb*) *dbq-cb* 5.0) ; 压缩基准（填满N字宽）
  )
  ;; 纸张参数（可配置：A4=297x210, A3=420x297, 自定义）
  (setq dbq:pw (if (and (boundp '*dbq-pw*) *dbq-pw*) *dbq-pw* 297)
        dbq:ph (if (and (boundp '*dbq-ph*) *dbq-ph*) *dbq-ph* 210)
        dbq:amx  7.0
        dbq:amy  7.0
  )
  ;; 排版参数 ― 按纸张可用空间智能计算列数/行数
  (setq dbq:hg  (if (and (boundp '*dbq-hg*) *dbq-hg*) *dbq-hg* 7)
        dbq:vg  (if (and (boundp '*dbq-vg*) *dbq-vg*) *dbq-vg* 7)
        ;; 可用区 = 纸张尺寸 - 2×最小边距
        dbq:nc  (max 1 (fix (/ (+ (- dbq:pw (* 2 dbq:amx)) dbq:hg) (+ dbq:ow dbq:hg))))
        dbq:nr  (max 1 (fix (/ (+ (- dbq:ph (* 2 dbq:amy)) dbq:vg) (+ dbq:oh dbq:vg))))
        dbq:pg  (* dbq:nc dbq:nr)
        dbq:hs  (+ dbq:ow dbq:hg)
        dbq:vs  (+ dbq:oh dbq:vg)
        dbq:cw  (+ (* dbq:nc dbq:ow) (* (1- dbq:nc) dbq:hg))
        dbq:ch  (+ (* dbq:nr dbq:oh) (* (1- dbq:nr) dbq:vg))
        dbq:ox  (/ (- dbq:pw (float dbq:cw)) 2.0)
        dbq:oy  (/ (- dbq:ph (float dbq:ch)) 2.0)
        dbq:gh  (+ dbq:ph 50)
  )
  ;; 全局数据容器
  (if (not (boundp '*dbq-data*)) (setq *dbq-data* nil))
  (if (not (boundp '*dbq-path*)) (setq *dbq-path* ""))
  (if (not (boundp '*dbq-title*)) (setq *dbq-title* ""))
  (if (not (boundp '*dbq-paper*)) (setq *dbq-paper* 0))
  (if (not (boundp '*dbq-pw*)) (setq *dbq-pw* 297))
(if (not (boundp '*dbq-ph*)) (setq *dbq-ph* 210))
(if (not (boundp '*dbq-summary-only*)) (setq *dbq-summary-only* 0))
(if (not (boundp '*dbq-no-summary*)) (setq *dbq-no-summary* 0))
(if (not (boundp '*dbq-popup-summary*)) (setq *dbq-popup-summary* 0))
(if (not (boundp '*dbq-smart-merge*)) (setq *dbq-smart-merge* 0))
  (if (not (boundp '*dbq-smart-merge-row*)) (setq *dbq-smart-merge-row* 0))
  (if (not (boundp '*dbq-merge-rows*)) (setq *dbq-merge-rows* 3))
  (if (not (boundp '*dbq-append*)) (setq *dbq-append* 0))
  (if (not (boundp '*dbq-backup-data*)) (setq *dbq-backup-data* nil))
  (if (not (boundp '*dbq-sel-ents*)) (setq *dbq-sel-ents* nil))
  (if (not (boundp '*dbq-batch-ents*)) (setq *dbq-batch-ents* nil))
  (if (not (boundp '*dbq-sel-hist*)) (setq *dbq-sel-hist* nil))
  (if (not (boundp '*dbq-sel-backup*)) (setq *dbq-sel-backup* nil))
  (if (not (boundp '*dbq-dedup-base*)) (setq *dbq-dedup-base* nil))
  (if (not (boundp '*dbq-dup-skipped*)) (setq *dbq-dup-skipped* 0))
  (if (not (and (boundp '*dbq-rowtol*) *dbq-rowtol* (= (type *dbq-rowtol*) 'REAL))) (setq *dbq-rowtol* 0.5))
  (if (not (boundp '*dbq-match-height*)) (setq *dbq-match-height* 0))
  (if (not (boundp '*dbq-captured-height*)) (setq *dbq-captured-height* nil))
  (if (not (boundp '*dbq-configs*)) (setq *dbq-configs* (dbq:load-configs)))
  (if (not (boundp '*dbq-cfg-index*)) (setq *dbq-cfg-index* 0))
  (dbq:load-state)
)

;;; ─────────────────────────────────────────────────────────
;;; 字符计数（中英混合）
;;; 中文双字节字符（GBK/ANSI）= 1个视觉字符
;;; 英文单字节字符             = 1个视觉字符
;;; ─────────────────────────────────────────────────────────
(defun dbq:nchar (s / i n c)
  (setq i 1 n 0)
  (while (<= i (strlen s))
    (setq c (ascii (substr s i 1)))
    (if (>= c 128)
      (setq i (+ i 2))   ; 中文双字节，跳2
      (setq i (+ i 1))   ; 英文单字节，跳1
    )
    (setq n (1+ n))
  )
  n
)

;;; ─────────────────────────────────────────────────────────
;;; 写出编码检测/转换的PowerShell脚本（内容为纯ASCII）
;;; 脚本内容固定：每个CAD会话只写一次，之后直接复用；
;;; 若临时文件被外部删除则自动重写
;;; 返回：脚本路径，失败返回nil
;;; ─────────────────────────────────────────────────────────
(defun dbq:write-ansi-script (/ ps1 fp)
  (setq ps1 (strcat (getenv "TEMP") "\\dbq_to_ansi.ps1"))
  ;; 本会话已写过且文件还在 → 直接复用，不重写
  (if (and (boundp '*dbq-ps1-ready*) *dbq-ps1-ready* (findfile ps1))
    ps1
    (progn
      (setq fp (open ps1 "w"))
      (if fp
        (progn
          (foreach s (list
            "param([string]$Path)"
            "$ErrorActionPreference = 'Stop'"
            "try {"
            "  if (-not (Test-Path -LiteralPath $Path)) { exit 1 }"
            "  $bytes = [System.IO.File]::ReadAllBytes($Path)"
            "  if ($bytes.Length -eq 0) { exit 0 }"
            "  $ansi = [System.Text.Encoding]::Default"
            "  if ($bytes.Length -ge 2 -and $bytes[0] -eq 0xFF -and $bytes[1] -eq 0xFE) {"
            "    $text = [System.Text.Encoding]::Unicode.GetString($bytes, 2, $bytes.Length - 2)"
            "    [System.IO.File]::WriteAllBytes($Path, $ansi.GetBytes($text))"
            "    exit 2"
            "  }"
            "  if ($bytes.Length -ge 2 -and $bytes[0] -eq 0xFE -and $bytes[1] -eq 0xFF) {"
            "    $text = [System.Text.Encoding]::BigEndianUnicode.GetString($bytes, 2, $bytes.Length - 2)"
            "    [System.IO.File]::WriteAllBytes($Path, $ansi.GetBytes($text))"
            "    exit 2"
            "  }"
            "  $start = 0"
            "  $hasBom = $false"
            "  if ($bytes.Length -ge 3 -and $bytes[0] -eq 0xEF -and $bytes[1] -eq 0xBB -and $bytes[2] -eq 0xBF) {"
            "    $hasBom = $true"
            "    $start = 3"
            "  }"
            "  $strict = New-Object System.Text.UTF8Encoding($false, $true)"
            "  $isUtf8 = $true"
            "  $text = ''"
            "  try { $text = $strict.GetString($bytes, $start, $bytes.Length - $start) } catch { $isUtf8 = $false }"
            "  if (-not $isUtf8) { exit 0 }"
            "  $hasHigh = $false"
            "  for ($i = $start; $i -lt $bytes.Length; $i++) { if ($bytes[$i] -ge 128) { $hasHigh = $true; break } }"
            "  if ($hasBom -or $hasHigh) {"
            "    [System.IO.File]::WriteAllBytes($Path, $ansi.GetBytes($text))"
            "    exit 2"
            "  }"
            "  exit 0"
            "} catch { exit 1 }"
          )
            (write-line s fp)
          )
          (close fp)
          (setq *dbq-ps1-ready* T)
          ps1
        )
        nil
      )
    )
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 安全更新底部状态栏 t_status
;;; 对话框未打开时 set_tile 会报错，故用 vl-catch-all-apply 静默忽略
;;; ─────────────────────────────────────────────────────────
(defun dbq:set-status (msg)
  (vl-catch-all-apply 'set_tile (list "t_status" msg))
)

;;; ─────────────────────────────────────────────────────────
;;; 确保TXT文件为ANSI编码
;;; 检测 UTF-8(含BOM/无BOM) / UTF-16 LE / UTF-16 BE，
;;; 若不是ANSI则先自动转换为ANSI后再读取
;;; 实现：复用会话内已写出的PowerShell脚本，隐藏窗口同步执行
;;; 脚本退出码：0=本身已是ANSI  2=已转换  1=失败
;;; ─────────────────────────────────────────────────────────
(defun dbq:ensure-ansi (fn / ps1 wsh cmd ret)
  (if (and fn (findfile fn))
    (progn
      ;; 1. 获取检测脚本（会话内只写一次，后续直接复用）
      (setq ps1 (dbq:write-ansi-script))
      (if ps1
        (progn
          ;; 2. 隐藏窗口同步执行，等待转换完成后才继续读文件
          (setq wsh (vlax-create-object "WScript.Shell"))
          (if wsh
            (progn
              ;; 转码需要时间，先在底部状态栏提示用户等待
              (dbq:set-status "正在检测TXT编码，非ANSI将自动转换，请稍候...")
              (setq cmd (strcat "powershell.exe -NoProfile -ExecutionPolicy Bypass -File \"" ps1 "\" \"" fn "\""))
              (setq ret (vl-catch-all-apply 'vlax-invoke-method (list wsh 'Run cmd 0 :vlax-true)))
              (vlax-release-object wsh)
              (cond
                ((vl-catch-all-error-p ret)
                 (dbq:set-status "编码检测执行失败，已按原文件直接读取")
                 (prompt "\n[DBQ] 编码检测执行失败，按原文件直接读取。"))
                ((= ret 2)
                 (dbq:set-status "检测到UTF-8/UTF-16编码，已自动转换为ANSI")
                 (prompt (strcat "\n[DBQ] 检测到非ANSI编码(UTF-8/UTF-16)，已自动转换为ANSI：" fn)))
                ((= ret 1)
                 (dbq:set-status "编码转换失败，已按原文件直接读取")
                 (prompt "\n[DBQ] 编码转换失败，按原文件直接读取。"))
                (t
                 (dbq:set-status "")) ; 本身已是ANSI，清空提示
              )
            )
            (prompt "\n[DBQ] 无法创建WScript.Shell，跳过编码检测。")
          )
        )
        (prompt "\n[DBQ] 无法写出编码检测脚本，跳过编码检测。")
      )
    )
  )
  fn
)

;;; ─────────────────────────────────────────────────────────
;;; 读取TXT文件
;;; 支持：ANSI / UTF-8(含BOM/无BOM) / UTF-16（非ANSI自动先转ANSI）
;;; 自动过滤：空行、\r、首尾空格
;;; ─────────────────────────────────────────────────────────
(defun dbq:read-txt (fn / fp ln lst)
  (setq lst nil)
  ;; 读取前先确保文件为ANSI编码（非ANSI自动转换）
  (dbq:ensure-ansi fn)
  (setq fp (open fn "r"))
  (if (null fp)
    (progn (alert (strcat "无法打开文件：\n" fn)) nil)
    (progn
      (while (setq ln (read-line fp))
        ;; 去除 UTF-8 BOM (0xEF=239, 0xBB=187, 0xBF=191)，三字节完整匹配（转换失败时的兜底）
        (if (and (>= (strlen ln) 3)
                 (= (ascii (substr ln 1 1)) 239)
                 (= (ascii (substr ln 2 1)) 187)
                 (= (ascii (substr ln 3 1)) 191))
          (setq ln (substr ln 4))
        )
        ;; 去除首尾空白和回车
        (setq ln (vl-string-trim " \t\r" ln))
        ;; 非空行加入列表
        (if (/= ln "")
          (setq lst (cons ln lst))
        )
      )
      (close fp)
      (reverse lst)
    )
  )
)

(defun dbq:write-txt (fn lines append-mode / fp mode)
  (setq mode (if (= append-mode 1) "a" "w"))
  (setq fp (open fn mode))
  (if (null fp)
    (progn (alert (strcat "无法写入文件：\n" fn)) nil)
    (progn
      (foreach ln lines
        (progn
          (princ ln fp)
          (princ "\n" fp)
        )
      )
      (close fp)
      t
    )
  )
)

(defun dbq:split-lines (s / p part rest out)
  (setq rest s out nil)
  ;; 统一换行符: \P (MTEXT 原始码) 转为 \n
  (while (setq p (vl-string-search "\\P" rest))
    (setq rest (strcat (substr rest 1 p) "\n" (substr rest (+ p 3))))
  )
  ;; 按 \n 拆分
  (while (setq p (vl-string-search "\n" rest))
    (setq part (substr rest 1 p)
          rest (substr rest (+ p 2))
          part (vl-string-trim " \t\r" part)
    )
    (if (/= part "") (setq out (append out (list part))))
  )
  (setq rest (vl-string-trim " \t\r" rest))
  (if (/= rest "") (setq out (append out (list rest))))
  out
)

(defun dbq:clean-mtext-string (s / i n ch nx q out)
  (setq i 1
        n (strlen s)
        out "")
  (while (<= i n)
    (setq ch (substr s i 1))
    (if (= ch "\\")
      (progn
        (if (< i n)
          (progn
            (setq nx (substr s (+ i 1) 1))
            (cond
              ;; MTEXT new paragraph
              ((= nx "P")
               (setq out (strcat out "\n")
                     i (+ i 2)))
              ;; non-breaking space
              ((= nx "~")
               (setq out (strcat out " ")
                     i (+ i 2)))
              ;; escaped literal chars
              ((or (= nx "\\") (= nx "{") (= nx "}"))
               (setq out (strcat out nx)
                     i (+ i 2)))
               ;; formatting code, consume until ';'
               ;; 已知码优先处理，另外对字母开头的控制码做兜底清理
               ((or (= nx "C") (= nx "H") (= nx "W") (= nx "T") (= nx "F")
                    (= nx "A") (= nx "Q") (= nx "L") (= nx "O") (= nx "K")
                    (= nx "S") (= nx "U") (= nx "o") (= nx "p")
                    (wcmatch nx "[A-Za-z]"))
                (setq q (+ i 2))
                (while (and (<= q n) (/= (substr s q 1) ";"))
                  (setq q (1+ q)))
               (if (<= q n)
                 (setq i (1+ q))
                 (setq i (+ i 2))))
              ;; 未知转义序列，保留反斜杠
              (t
               (setq out (strcat out ch)
                     i (1+ i)))
            )
          )
          (setq i (1+ i))
        )
      )
      (progn
        (setq out (strcat out ch)
              i (1+ i))
      )
    )
  )
  out
)

(defun dbq:get-selected-text-lines (/ ss i en ed tp txt lines h vobj clean)
  (setq lines nil)
  (prompt "\n请选择需要写回TXT的文字对象（TEXT/MTEXT），回车结束：")
  (setq ss (dbq:ssget-batch '((0 . "TEXT,MTEXT"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq en (ssname ss i)
              ed (entget en)
              tp (if (assoc 0 ed) (cdr (assoc 0 ed)) "")
              txt (if (assoc 1 ed) (cdr (assoc 1 ed)) "")
        )
        (if (and txt (/= (vl-string-trim " \t\r\n" txt) ""))
          (progn
            ;; 捕获文字高度
            (if (= i 0)
              (progn
                (cond
                  ((= tp "MTEXT")
                   (progn
                     (setq h 0.0)
                     (vl-catch-all-apply
                       (function
                         (lambda ()
                           (setq vobj (vlax-ename->vla-object en))
                           (setq h (vlax-get vobj 'Height))
                           (vlax-release-object vobj))))
                     (if (not (and (numberp h) (> h 0.0))) (setq h (if (assoc 40 ed) (cdr (assoc 40 ed)) nil)))
                   )
                  )
                  (t (setq h (if (assoc 40 ed) (cdr (assoc 40 ed)) nil)))
                )
                (if (and (numberp h) (> h 0.0)) (setq *dbq-captured-height* h))
              )
            )
            ;; MTEXT: 多行合并为一行（"-"连接）; TEXT: 直接使用
            (if (= tp "MTEXT")
              (progn
                (setq vobj nil clean nil)
                (vl-catch-all-apply
                  (function (lambda ()
                    (setq vobj (vlax-ename->vla-object en))
                    (setq clean (vla-get-textstring vobj)))))
                (if vobj (vlax-release-object vobj))
                (if (and clean (= (type clean) 'STR))
                  (setq lines (append lines
                    (list (dbq:_join-no-sep (dbq:split-lines (dbq:clean-mtext-string clean))))))
                  ;; fallback: 若 vla-get-textstring 失败，用 DXF 1 值
                  (setq lines (append lines (list (vl-string-trim " \t\r\n" txt))))
                )
              )
              (setq lines (append lines (list (vl-string-trim " \t\r\n" txt))))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  lines
)

(defun dbq:_join-with-hyphen (lst / out)
  (if (null lst)
    ""
    (progn
      (setq out (car lst)
            lst (cdr lst))
      (foreach s lst
        (setq out (strcat out "-" s))
      )
      out
    )
  )
)

(defun dbq:_join-no-sep (lst / out)
  (if (null lst)
    ""
    (progn
      (setq out (car lst)
            lst (cdr lst))
      (foreach s lst
        (setq out (strcat out s))
      )
      out
    )
  )
)

;;; 收集各行文本统计：((text count) ...)
(defun dbq:_collect-text-stats (rows / counts r it txt found pair)
  (setq counts nil)
  (foreach r rows
    (foreach it r
      (setq txt (nth 3 it) found nil)
      (foreach pair counts
        (if (= (car pair) txt) (setq found pair))
      )
      (if found
        (setq counts
          (mapcar '(lambda (p)
                     (if (= (car p) txt)
                       (cons (car p) (1+ (cdr p)))
                       p))
                   counts))
        (setq counts (append counts (list (cons txt 1))))
      )
    )
  )
  counts
)

;;; 结构模板：字母=L，数字=D，中文/双字节=C，常见分隔符保留，其它=S；连续同类压缩
(defun dbq:text-structure-template (s / i n ch code cat prev run out)
  (setq i 1 n (strlen s) prev "" run 0 out "")
  (while (<= i n)
    (setq ch (substr s i 1)
          code (ascii ch))
    (cond
      ((or (= ch "-") (= ch "_") (= ch "/") (= ch ".")) (setq cat ch))
      ((and (>= code 48) (<= code 57)) (setq cat "D"))
      ((or (and (>= code 65) (<= code 90)) (and (>= code 97) (<= code 122))) (setq cat "L"))
      ((>= code 128) (setq cat "C"))
      (t (setq cat "S"))
    )
    (if (= cat prev)
      (setq run (1+ run))
      (progn
        (if (/= prev "") (setq out (strcat out prev (itoa run))))
        (setq prev cat
              run 1)
      )
    )
    (if (>= code 128)
      (setq i (+ i 2))
      (setq i (1+ i))
    )
  )
  (if (/= prev "") (setq out (strcat out prev (itoa run))))
  out
)

;;; 基于首列结构模板，返回需要默认选中的排除索引串（如 "1 3 5"）
(defun dbq:_median (nums / sorted n)
  (setq sorted (vl-sort nums '<)
        n (length sorted))
  (cond
    ((= n 0) 0.0)
    ((= (rem n 2) 1) (nth (/ n 2) sorted))
    (t (/ (+ (nth (/ n 2) sorted) (nth (1- (/ n 2)) sorted)) 2.0))
  )
)

(defun dbq:_row-count-mode (rows / counts r n pair best best-count)
  (setq counts nil)
  (foreach r rows
    (setq n (length r)
          pair (assoc n counts))
    (if pair
      (setq counts (subst (cons n (1+ (cdr pair))) pair counts))
      (setq counts (cons (cons n 1) counts))
    )
  )
  (setq best nil best-count -1)
  (foreach pair counts
    (if (or (> (cdr pair) best-count)
            (and (= (cdr pair) best-count) (or (null best) (< (car pair) best))))
      (setq best (car pair) best-count (cdr pair))
    )
  )
  best
)

(defun dbq:_item-cx (it)
  (if (and (nth 4 it) (numberp (nth 4 it))) (nth 4 it) (car it))
)

(defun dbq:_build-col-x-refs (rows n / c xs cxs r it refs)
  (setq refs nil c 0)
  (while (< c n)
    (setq xs nil cxs nil)
    (foreach r rows
      (setq it (nth c r))
      (if it
        (progn
          (setq xs (cons (car it) xs))
          (setq cxs (cons (dbq:_item-cx it) cxs))
        )
      )
    )
    (setq refs (append refs (list (list (dbq:_median xs) (dbq:_median cxs)))))
    (setq c (1+ c))
  )
  refs
)

(defun dbq:_x-align-score (it ref / dx dcx)
  (setq dx (abs (- (car it) (car ref)))
        dcx (abs (- (dbq:_item-cx it) (cadr ref))))
  (+ (* 0.4 dx) (* 0.6 dcx))
)

(defun dbq:_best-kept-indexes-by-x (items refs / best best-score n)
  (setq best nil
        best-score nil
        n (length refs))
  (dbq:_best-kept-indexes-by-x-rec items refs 0 0 nil 0.0 n)
  best
)

(defun dbq:_best-kept-indexes-by-x-rec (items refs item-idx col-idx chosen score n / remain-items remain-cols it new-score)
  (setq remain-items (- (length items) item-idx)
        remain-cols (- n col-idx))
  (cond
    ((= col-idx n)
     (if (or (null best-score) (< score best-score))
       (setq best-score score
             best (reverse chosen))
     )
    )
    ((< remain-items remain-cols) nil)
    (t
      (setq it (nth item-idx items)
            new-score (+ score (dbq:_x-align-score it (nth col-idx refs))))
      (dbq:_best-kept-indexes-by-x-rec items refs (1+ item-idx) (1+ col-idx) (cons item-idx chosen) new-score n)
      (if (> remain-items remain-cols)
        (dbq:_best-kept-indexes-by-x-rec items refs (1+ item-idx) col-idx chosen score n)
      )
    )
  )
)

(defun dbq:auto-exclude-indexes-by-x-align (rows vals / target-row max-len r txt pairs p found maxc picktexts idx out n normal-rows refs texts keep it)
  ;; 新逻辑优先：取“数量最多行”，按该行文本频次自动预选（并列最多全部选中）
  (setq target-row nil
        max-len 0)
  (foreach r rows
    (if (> (length r) max-len)
      (progn
        (setq max-len (length r))
        (setq target-row r)
      )
    )
  )
  (if (and target-row (> max-len 0))
    (progn
      (setq pairs nil)
      (foreach it target-row
        (setq txt (nth 3 it))
        (if (and txt (/= (vl-string-trim " \t\r\n" txt) ""))
          (progn
            (setq found nil)
            (setq pairs
              (mapcar
                '(lambda (q)
                   (if (= (car q) txt)
                     (progn (setq found t) (cons (car q) (1+ (cdr q))))
                     q))
                pairs))
            (if (not found) (setq pairs (cons (cons txt 1) pairs)))
          )
        )
      )
      (setq maxc 0)
      (foreach p pairs
        (if (> (cdr p) maxc) (setq maxc (cdr p)))
      )
      (setq picktexts nil)
      (if (> maxc 0)
        (foreach p pairs
          (if (= (cdr p) maxc)
            (setq picktexts (cons (car p) picktexts))
          )
        )
      )
      (setq idx 0 out "")
      (foreach p vals
        (if (member (car p) picktexts)
          (progn
            (if (/= out "") (setq out (strcat out " ")))
            (setq out (strcat out (itoa idx)))
          )
        )
        (setq idx (1+ idx))
      )
      (if (/= out "")
        out
        ;; 方案3：新逻辑为空时，回退旧 x 对齐逻辑
        (progn
          (setq n (dbq:_row-count-mode rows))
          (if (or (null n) (<= n 0))
            ""
            (progn
              (setq normal-rows nil)
              (foreach r rows
                (if (= (length r) n) (setq normal-rows (cons r normal-rows)))
              )
              (if (null normal-rows)
                ""
                (progn
                  (setq refs (dbq:_build-col-x-refs normal-rows n)
                        texts nil)
                  (foreach r rows
                    (if (> (length r) n)
                      (progn
                        (setq keep (dbq:_best-kept-indexes-by-x r refs)
                              idx 0)
                        (foreach it r
                          (if (not (member idx keep))
                            (if (not (member (nth 3 it) texts))
                              (setq texts (cons (nth 3 it) texts))
                            )
                          )
                          (setq idx (1+ idx))
                        )
                      )
                    )
                  )
                  (setq idx 0 out "")
                  (foreach p vals
                    (if (member (car p) texts)
                      (progn
                        (if (/= out "") (setq out (strcat out " ")))
                        (setq out (strcat out (itoa idx)))
                      )
                    )
                    (setq idx (1+ idx))
                  )
                  out
                )
              )
            )
          )
        )
      )
    )
    ""
  )
)

(defun dbq:auto-exclude-indexes-by-first-col (rows vals / first-templates r first-it txt tpl idx out)
  (setq first-templates nil)
  (foreach r rows
    (if (and r (setq first-it (car r)) (setq txt (nth 3 first-it)) (/= (vl-string-trim " \t\r\n" txt) ""))
      (progn
        (setq tpl (dbq:text-structure-template txt))
        (if (and (/= tpl "") (not (member tpl first-templates)))
          (setq first-templates (cons tpl first-templates))
        )
      )
    )
  )
  (if (null first-templates)
    ""
    (progn
      (setq idx 0 out "")
      (foreach p vals
        (setq tpl (dbq:text-structure-template (car p)))
        (if (not (member tpl first-templates))
          (progn
            (if (/= out "") (setq out (strcat out " ")))
            (setq out (strcat out (itoa idx)))
          )
        )
        (setq idx (1+ idx))
      )
      out
    )
  )
)

;;; 调试：返回首列结构模板集合
(defun dbq:first-col-template-list (rows / first-templates r first-it txt tpl)
  (setq first-templates nil)
  (foreach r rows
    (if (and r (setq first-it (car r)) (setq txt (nth 3 first-it)) (/= (vl-string-trim " \t\r\n" txt) ""))
      (progn
        (setq tpl (dbq:text-structure-template txt))
        (if (and (/= tpl "") (not (member tpl first-templates)))
          (setq first-templates (cons tpl first-templates))
        )
      )
    )
  )
  first-templates
)

;;; 排除文本 DCL 对话框，返回用户选定排除的文本列表，nil=取消
(defun dbq:write-exclude-dcl (text-stats / fn fp)
  (setq fn (strcat (getenv "TEMP") "\\dbq_ex.dcl"))
  (if (not (findfile fn))
    (progn
      (setq fp (open fn "w"))
      (foreach s (list
    "dbq_exclude : dialog {"
    "  label = \"选择要排除的文本\";"
    "  : list_box {"
    "    key         = \"lb_texts\";"
    "    multiple_select = true;"
    "    width       = 60;"
    "    height      = 20;"
    "  }"
    "  spacer_1;"
    "  : row {"
    "    : button { key = \"b_selall\"; label = \"全选\";   fixed_width = true; width = 8; }"
    "    : button { key = \"b_desel\"; label = \"全不选\"; fixed_width = true; width = 8; }"
    "    spacer_0;"
    "    ok_only;"
    "  }"
    "}"
  )
      (write-line s fp)
    )
    (close fp)
  )
  )
  fn
)

(defun dbq:do-smart-merge-exclude-dialog (rows / dcl-fn dcl-id vals val i idx excluded auto-excluded tpl-debug dlgret)
  (setq vals (dbq:_collect-text-stats rows))
  (if (null vals) (progn (alert "没有可排除的文本。") nil)
    (progn
      (setq dcl-fn (dbq:write-exclude-dcl vals))
      (setq dcl-id (load_dialog dcl-fn))
      (if (or (null dcl-id) (minusp dcl-id))
        (progn (alert "DCL 加载失败！") nil)
        (progn
          (if (not (new_dialog "dbq_exclude" dcl-id))
            (progn (alert "对话框初始化失败！") (unload_dialog dcl-id) nil)
            (progn
              ;; 填充列表
              (setq val nil i 0)
              (foreach p vals
                (setq val (append val (list (strcat (car p) "  (含此文本的行: " (itoa (cdr p)) ")"))))
                (setq i (1+ i))
              )
              (start_list "lb_texts")
              (mapcar 'add_list val)
              (end_list)

              ;; 自动预选：结构不符合首列模板的项
              (setq auto-excluded (dbq:auto-exclude-indexes-by-x-align rows vals))
              (prompt (strcat "\n[DBQ-DEBUG] x-align auto indexes='" auto-excluded "'"))
              (if (/= auto-excluded "") (set_tile "lb_texts" auto-excluded))
              ;; 按钮回调
              (action_tile "b_selall"
                (vl-prin1-to-string
                  '(progn
                     (setq excluded "")
                     (setq idx 0)
                     (foreach p vals
                       (if (> idx 0) (setq excluded (strcat excluded " ")))
                       (setq excluded (strcat excluded (itoa idx)))
                       (setq idx (1+ idx))
                     )
                     (set_tile "lb_texts" excluded)
                   )
                )
              )
              (action_tile "b_desel" "(set_tile \"lb_texts\" \"\")")
              (action_tile "accept"
                "(progn (setq excluded (get_tile \"lb_texts\")) (done_dialog 1))"
              )
              (action_tile "cancel"
                "(progn (setq excluded nil) (done_dialog 0))"
              )
              (setq excluded auto-excluded)
              (setq dlgret (dbq:start-dialog))
              (unload_dialog dcl-id)
              (cond
                ;; 用户取消
                ((/= dlgret 1) nil)
                ;; 用户确认但未选择任何排除项：返回空列表，而不是 nil
                ;; 这样外层可区分“取消”和“确认无排除”
                ((or (null excluded) (= excluded "")) (list))
                (t
                 (progn
                   (setq excluded (dbq:_split-comma excluded))
                   (setq excluded (mapcar '(lambda (idx-str)
                                             (car (nth (atoi idx-str) vals)))
                                           excluded))
                   excluded
                 )
                )
              )
            )
          )
        )
      )
    )
  )
)

(defun dbq:_split-comma (s / p out)
  (setq out nil)
  (while (setq p (vl-string-search " " s))
    (if (> p 0) (setq out (append out (list (substr s 1 p)))))
    (setq s (substr s (+ p 2)))
  )
  (if (/= s "") (setq out (append out (list s))))
  out
)

(defun dbq:get-selected-text-lines-smart-merge (/ ss i en ed tp txt pt items k heights sorted_heights n_h H_rep eps min_eps max_eps overlap_thresh rows it y foundrow r row_y ri yi hi it_h min1 max1 min2 max2 ov out cols ok c vals existing sumy cnt new_y new_row h vobj clean cx *dbq:_excluded* *dbq:_retry* _retry-count _retry-max _last-item-count)
  (setq items nil
        ;; 将用户输入的 *dbq-rowtol* 作为比例因子 k（默认 0.5）
        ;; 必须用 type 守卫阻止 DCL 遗留的空字符串炸掉 (> "" 0.0)
        k (if (and (boundp '*dbq-rowtol*) *dbq-rowtol* (= (type *dbq-rowtol*) 'REAL) (> *dbq-rowtol* 0.0))
            *dbq-rowtol* 0.5))
  (prompt "\n请选择需要写回TXT的文字对象（TEXT/MTEXT），回车结束：")
  (setq ss (dbq:ssget-batch '((0 . "TEXT,MTEXT"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq en (ssname ss i)
              ed (entget en)
              tp (if (assoc 0 ed) (cdr (assoc 0 ed)) "")
              txt (if (assoc 1 ed) (cdr (assoc 1 ed)) "")
              pt  (if (assoc 10 ed) (cdr (assoc 10 ed)) nil)
        )
        (if (and txt pt (/= (vl-string-trim " \t\r\n" txt) ""))
          (progn
            ;; 捕获第一个文字的高度
            (if (= i 0)
              (progn
                (cond
                  ((= tp "MTEXT")
                   (progn
                     (setq h 0.0)
                     (vl-catch-all-apply
                       (function
                         (lambda ()
                           (setq vobj (vlax-ename->vla-object en))
                           (setq h (vlax-get vobj 'Height))
                           (vlax-release-object vobj))))
                     (if (not (and (numberp h) (> h 0.0))) (setq h (if (assoc 40 ed) (cdr (assoc 40 ed)) nil)))
                   )
                  )
                  (t (setq h (if (assoc 40 ed) (cdr (assoc 40 ed)) nil)))
                )
                (if (and (numberp h) (> h 0.0)) (setq *dbq-captured-height* h))
              )
            )
            ;; 计算实体高度：TEXT 使用 assoc 40，MTEXT 尝试用 vla-getboundingbox
            (cond
              ((= tp "MTEXT")
               (progn
                 (setq h 0.0)
                 (vl-catch-all-apply
                   (function
                      (lambda ()
                        (setq vobj (vlax-ename->vla-object en))
                        (vla-getboundingbox vobj 'dbq:bbmin 'dbq:bbmax)
                        (setq dbq:bbmin (vlax-safearray->list dbq:bbmin)
                              dbq:bbmax (vlax-safearray->list dbq:bbmax)
                              h (abs (- (cadr dbq:bbmax) (cadr dbq:bbmin))))
                        (vlax-release-object vobj))))
                 ;; 如果获取失败，退回到默认文字高度
                 (if (not (and (numberp h) (> h 0.0)))
                   (setq h (if (and (boundp '*dbq-th*) (numberp *dbq-th*) (> *dbq-th* 0)) *dbq-th* 10)))
               )
              )
               (t (setq h (if (assoc 40 ed) (cdr (assoc 40 ed)) nil)))
             )
               ;; 将文本拆分为单行项（MTEXT 多行合并为一行）并记录 (x y height text)
              (setq cx (car pt))
              (vl-catch-all-apply
                (function
                  (lambda ()
                    (setq vobj (vlax-ename->vla-object en))
                    (vla-getboundingbox vobj 'dbq:bbmin 'dbq:bbmax)
                    (setq dbq:bbmin (vlax-safearray->list dbq:bbmin)
                          dbq:bbmax (vlax-safearray->list dbq:bbmax)
                          cx (/ (+ (car dbq:bbmin) (car dbq:bbmax)) 2.0))
                    (vlax-release-object vobj))))
              (if (= tp "MTEXT")
                (progn
                  (setq vobj nil clean nil)
                  (vl-catch-all-apply
                    (function (lambda ()
                      (setq vobj (vlax-ename->vla-object en))
                      (setq clean (vla-get-textstring vobj)))))
                  (if vobj (vlax-release-object vobj))
                  (if (and clean (= (type clean) 'STR))
                    (setq items (append items
                      (list (list (car pt) (cadr pt) (if h h 0.0)
                        (dbq:_join-no-sep (dbq:split-lines (dbq:clean-mtext-string clean))) cx))))
                    ;; fallback: 使用 DXF 1 值
                    (setq items (append items
                      (list (list (car pt) (cadr pt) (if h h 0.0)
                        (vl-string-trim " \t\r\n" txt) cx))))
                  )
                )
                (setq items (append items
                  (list (list (car pt) (cadr pt) (if h h 0.0)
                    (vl-string-trim " \t\r\n" txt) cx))))
              )
          )
        )
        (setq i (1+ i))
      )

      (if (null items)
        nil
        (progn
          ;; 按 Y(降序) 与 X(升序) 排序项
          (setq items (vl-sort items '(lambda (a b) (if (/= (cadr a) (cadr b)) (> (cadr a) (cadr b)) (< (car a) (car b))))))

          ;; 计算代表高度（中位数），用以确定自适应容差 eps
          (setq heights (mapcar '(lambda (it) (nth 2 it)) items))
          (setq sorted_heights (vl-sort heights '<))
          (setq n_h (length sorted_heights))
          (if (> n_h 0)
            (progn
              (if (= (rem n_h 2) 1)
                (setq H_rep (nth (/ n_h 2) sorted_heights))
                (setq H_rep (/ (+ (nth (/ n_h 2) sorted_heights) (nth (1- (/ n_h 2)) sorted_heights)) 2.0))
              )
            )
            (setq H_rep 1.0)
          )
          (if (<= H_rep 0.0) (setq H_rep 1.0))
          (setq eps (* H_rep k))
          ;; 限定 eps 的上下界，防止极端值
          (setq min_eps (* H_rep 0.1))
          (setq max_eps (* H_rep 2.0))
          (if (< eps min_eps) (setq eps min_eps))
          (if (> eps max_eps) (setq eps max_eps))
          (setq overlap_thresh 0.3)

          ;; 分组循环：支持排除文本后重新计算
          (setq *dbq:_excluded* nil *dbq:_retry* t)
          (setq _retry-count 0 _retry-max 20 _last-item-count (length items))
          (while *dbq:_retry*
            (setq _retry-count (1+ _retry-count))
            (if (> _retry-count _retry-max)
              (progn
                (prompt "\n[DBQ] 自动排除重试达到上限，已退出智能重试。")
                (setq *dbq:_retry* nil)
              )
            )
            ;; 按自适应 eps 与垂直重叠进行行分组
            (setq rows nil)
            (foreach it items
              (setq y (nth 1 it) foundrow nil)
              (foreach r rows
                (if (not foundrow)
                  (progn
                    (setq row_y (car r))
                    (if (<= (abs (- y row_y)) eps)
                      (setq foundrow r)
                      (foreach ri (cdr r)
                        (if (not foundrow)
                          (progn
                            (setq yi (nth 1 ri)
                                  hi (nth 2 ri)
                                  it_h (nth 2 it)
                                  min1 (- yi (/ hi 2.0))
                                  max1 (+ yi (/ hi 2.0))
                                  min2 (- y (/ it_h 2.0))
                                  max2 (+ y (/ it_h 2.0))
                                  ov (- (min max1 max2) (max min1 min2))
                            )
                            (if (> ov 0.0)
                              (progn
                                (setq ov_ratio (/ ov (min hi it_h)))
                                (if (>= ov_ratio overlap_thresh) (setq foundrow r))
                              )
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )
              (if foundrow
                (progn
                  (setq existing (cdr foundrow)
                        sumy 0 cnt 0)
                  (foreach ex existing (setq sumy (+ sumy (nth 1 ex)) cnt (1+ cnt)))
                  (setq new_y (/ (+ sumy y) (1+ cnt)))
                  (setq new_row (cons new_y (append existing (list it))))
                  (setq rows (subst new_row foundrow rows))
                )
                (setq rows (append rows (list (cons y (list it)))))
              )
            )
            ;; 将 rows 转为行项列表并按 X 排序每行内项
            (setq rows (vl-sort rows '(lambda (a b) (> (car a) (car b)))))
            (setq rows (mapcar '(lambda (r) (vl-sort (cdr r) '(lambda (a b) (if (/= (car a) (car b)) (< (car a) (car b)) (< (cadr a) (cadr b)))))) rows))
            ;; 一致性检查
            (if (null rows)
              (setq ok nil)
              (progn
                (setq cols (length (car rows)) ok t)
                (foreach r rows (if (/= (length r) cols) (setq ok nil)))
              )
            )
            (if ok
              (setq *dbq:_retry* nil)
              (progn
                ;; 弹出排除对话框
                (setq *dbq:_excluded* (dbq:do-smart-merge-exclude-dialog rows))
                (if (null *dbq:_excluded*)
                  ;; 取消：退出智能合并流程
                  (setq *dbq:_retry* nil)
                  (progn
                    ;; 用户确认（包含“无排除项”）：仅在有排除项时过滤
                    (if (> (length *dbq:_excluded*) 0)
                      (progn
                        (setq items
                          (vl-remove-if
                            '(lambda (it) (member (nth 3 it) *dbq:_excluded*))
                            items))
                        ;; 重新计算 eps
                        (setq heights (mapcar '(lambda (it) (nth 2 it)) items))
                        (setq sorted_heights (vl-sort heights '<))
                        (setq n_h (length sorted_heights))
                        (if (> n_h 0)
                          (progn
                            (if (= (rem n_h 2) 1)
                              (setq H_rep (nth (/ n_h 2) sorted_heights))
                              (setq H_rep (/ (+ (nth (/ n_h 2) sorted_heights) (nth (1- (/ n_h 2)) sorted_heights)) 2.0))
                            )
                          )
                          (setq H_rep 1.0)
                        )
                        (if (<= H_rep 0.0) (setq H_rep 1.0))
                        (setq eps (* H_rep k))
                        (setq min_eps (* H_rep 0.1))
                        (setq max_eps (* H_rep 2.0))
                        (if (< eps min_eps) (setq eps min_eps))
                        (if (> eps max_eps) (setq eps max_eps))
                        (if (null items)
                          (progn (alert "排除后无剩余文本。") (setq *dbq:_retry* nil))
                          ;; 有排除且仍有数据：继续 while，重新分组/重算 ok
                          (setq *dbq:_retry* t)
                        )
                      )
                      ;; 用户确认但未选择排除项：结束重试，避免重复弹窗
                      (setq *dbq:_retry* nil)
                    )
                  )
                )
              )
            )
            ;; 防止重试过程无变化导致循环反复
            (if (and *dbq:_retry* (= (length items) _last-item-count))
              (progn
                (prompt "\n[DBQ] 本轮排除未改变数据，已自动退出重试。")
                (setq *dbq:_retry* nil)
              )
              (setq _last-item-count (length items))
            )
          )
          ;; 输出结果
          (if (and ok rows)
            (progn
              (setq out nil c 0)
              (while (< c cols)
                (setq vals nil)
                (foreach r rows
                  (setq vals (append vals (list (nth 3 (nth c r)))))
                )
                (setq out (append out (list (dbq:_join-with-hyphen vals))))
                (setq c (1+ c))
              )
              out
            )
            (dbq:get-selected-text-lines)
          )
        )
      )
    )
  )
)

(defun dbq:get-selected-text-lines-smart-merge-row (/ n ss i en ed tp txt pt y h lines result j chunk vobj clean)
  (setq n (if (and (boundp '*dbq-merge-rows*) *dbq-merge-rows* (= (type *dbq-merge-rows*) 'INT) (> *dbq-merge-rows* 1)) *dbq-merge-rows* 3))
  (setq lines nil)
  (prompt "\n请选择需要写回TXT的文字对象（TEXT/MTEXT），回车结束：")
  (setq ss (dbq:ssget-batch '((0 . "TEXT,MTEXT"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq en (ssname ss i)
              ed (entget en)
              tp (if (assoc 0 ed) (cdr (assoc 0 ed)) "")
              txt (if (assoc 1 ed) (cdr (assoc 1 ed)) "")
              pt (if (assoc 10 ed) (cdr (assoc 10 ed)) nil)
              y  (if (and pt (listp pt) (> (length pt) 1)) (cadr pt) 0.0)
        )
        (if (and txt (/= (vl-string-trim " \t\r\n" txt) ""))
          (progn
            ;; 捕获第一个文字的高度
            (if (= i 0)
              (progn
                (cond
                  ((= tp "MTEXT")
                   (progn
                     (setq h 0.0)
                     (vl-catch-all-apply
                       (function
                         (lambda ()
                           (setq vobj (vlax-ename->vla-object en))
                           (setq h (vlax-get vobj 'Height))
                           (vlax-release-object vobj))))
                     (if (not (and (numberp h) (> h 0.0))) (setq h (if (assoc 40 ed) (cdr (assoc 40 ed)) nil)))
                   )
                  )
                  (t (setq h (if (assoc 40 ed) (cdr (assoc 40 ed)) nil)))
                )
                (if (and (numberp h) (> h 0.0)) (setq *dbq-captured-height* h))
              )
            )
            (if (= tp "MTEXT")
              (setq txt (dbq:_join-no-sep (dbq:split-lines (dbq:clean-mtext-string txt))))
              (setq txt (vl-string-trim " \t\r\n" txt))
            )
            ;; 保存为 (y text)
            (setq lines (append lines (list (list y txt))))
          )
        )
        (setq i (1+ i))
      )
      ;; 稳定排序：按视觉从上到下（Y 从大到小）
      (setq lines (vl-sort lines (function (lambda (a b) (> (car a) (car b))))))
      (setq result nil i 0)
      (while (< i (length lines))
        (setq chunk nil j 0)
        (while (and (< j n) (< (+ i j) (length lines)))
          (setq chunk (append chunk (list (cadr (nth (+ i j) lines)))))
          (setq j (1+ j))
        )
        (setq result (append result (list (dbq:_join-with-hyphen chunk))))
        (setq i (+ i n))
      )
      result
    )
    nil
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 绘制封闭矩形 LWPOLYLINE
;;; blx,bly = 左下角坐标   w = 宽   h = 高
;;; ─────────────────────────────────────────────────────────
(defun dbq:rect (blx bly w h / x2 y2)
  (setq x2 (+ blx w)
        y2 (+ bly h))
  (entmakex
    (list
      (cons  0 "LWPOLYLINE")
      (cons 100 "AcDbEntity")
      (cons 100 "AcDbPolyline")
      (cons  90 4)               ; 顶点数
      (cons  70 1)               ; 闭合标志
      (cons  10 (list blx bly))
      (cons  10 (list x2  bly))
      (cons  10 (list x2  y2 ))
      (cons  10 (list blx y2 ))
    )
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 绘制单行文字 TEXT（MC 居中对齐）
;;; cx,cy = 文字中心点   s = 内容   h = 高度   wf = 宽度因子
;;; ─────────────────────────────────────────────────────────
(defun dbq:text (cx cy s h wf)
  (entmakex
    (list
      (cons   0 "TEXT")
      (cons 100 "AcDbEntity")
      (cons 100 "AcDbText")
      (cons  10 (list cx cy 0.0))  ; 初始插入点
      (cons  40 h)                  ; 文字高度
      (cons   1 s)                  ; 文字内容
      (cons  41 wf)                 ; 宽度因子
      (cons  72 1)                  ; 水平对齐：1=Center
      (cons  11 (list cx cy 0.0))  ; MC对齐基准点
      (cons 100 "AcDbText")
      (cons  73 2)                  ; 垂直对齐：2=Middle
    )
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 绘制单个双线矩形标签
;;;
;;; lx = 外框左边X坐标
;;; ly = 外框顶边Y坐标（左上角）
;;; txt = 标签文字内容
;;;
;;; 外框：81×22（blx=lx, bly=ly-22）
;;; 内框：79×20（blx=lx+1, bly=ly-21）
;;; 文字：中心点=(lx+40.5, ly-11)
;;;
;;; 字符数≤5：WF=1.0，居中
;;; 字符数>5：WF=5/n（保持与5字等宽，等比压缩）
;;; ─────────────────────────────────────────────────────────
(defun dbq:label (lx ly txt / bly n wf cx cy)
  (setq bly (- ly dbq:oh))
  ;; 外框 81×22
  (dbq:rect lx bly dbq:ow dbq:oh)
  ;; 内框 79×20（四边各偏移1）
  (dbq:rect
    (+ lx dbq:io)
    (+ bly dbq:io)
    dbq:iw
    dbq:ih
  )
  ;; 计算文字参数
  (setq n  (dbq:nchar txt)
        wf (if (<= n dbq:ns)
             1.0
             (/ dbq:cb (float n))   ; 布满压缩：WF=cb/n
           )
        cx (+ lx (/ (float dbq:ow) 2.0))   ; 标签水平中心
        cy (- ly (/ (float dbq:oh) 2.0))   ; 标签垂直中心
  )
  (dbq:text cx cy txt dbq:th wf)
)

;;; ─────────────────────────────────────────────────────────
;;; 增强排序辅助函数（移植自 VBA 增强升序排列）
;;; 从文本末尾提取连续数字，剩余部分作为前缀
;;; 先按前缀(字符串)升序，前缀相同时按数字(数值)升序
;;; 示例："断路器10" → ("断路器" 10)  "接触器" → ("接触器" 0)
;;; ─────────────────────────────────────────────────────────
(defun dbq:parse-trailing-number (text / codes n i numcodes numlen)
  (setq codes (vl-string->list text)
        n     (length codes)
        i     (1- n)
        numcodes nil)
  (while (>= i 0)
    (if (and (>= (nth i codes) 48) (<= (nth i codes) 57))
      (setq numcodes (cons (nth i codes) numcodes)
            i (1- i))
      (setq i -1)))
  (if numcodes
    (progn
      (setq numlen (length numcodes))
      (list (substr text 1 (- (strlen text) numlen))
            (atoi (vl-list->string numcodes))))
    (list text 0)))

(defun dbq:enhanced-less-p (a b / pa pb)
  (setq pa (dbq:parse-trailing-number a)
        pb (dbq:parse-trailing-number b))
  (cond
    ((< (car pa) (car pb)) t)
    ((> (car pa) (car pb)) nil)
    (t (< (cadr pa) (cadr pb)))))

;;; ─────────────────────────────────────────────────────────
;;; 统计标签分类
;;; 返回关联列表：((分类名 . 数量) ...)
;;; 分类规则：保留原始文本，不按冒号截断
;;; 结果按增强升序排列（前缀+数字）
;;; ─────────────────────────────────────────────────────────
(defun dbq:classify-labels (data / result cat found)
  (setq result nil)
  (foreach txt data
    ;; 提取分类：保留原始文本，不按冒号截断
    (setq cat txt)
    ;; 去除首尾空格
    (setq cat (vl-string-trim " \t" cat))
    ;; 统计
    (setq found nil)
    (setq result
      (mapcar
        '(lambda (pair)
           (if (= (car pair) cat)
             (progn
               (setq found t)
               (cons (car pair) (1+ (cdr pair)))
             )
             pair
           )
         )
        result
      )
    )
    (if (not found)
      (setq result (append result (list (cons cat 1))))
    )
  )
  ;; 增强升序排序（前缀+数字）
  (vl-sort result '(lambda (a b) (dbq:enhanced-less-p (car a) (car b))))
)

;;; ─────────────────────────────────────────────────────────
;;; 绘制分类汇总
;;; rx = 汇总区域左边X坐标（通常是第一页纸张框右侧）
;;; ry = 汇总区域顶部Y坐标（与第一页纸张框顶部对齐）
;;; stats = 分类统计列表 ((分类名 . 数量) ...)
;;; use-captured-height = 是否使用捕获的文字高度
;;; ─────────────────────────────────────────────────────────
(defun dbq:draw-summary (rx ry stats use-captured-height / y line-h total num-x maxw row-idx row-color title-h text-h text-spacing total-spacing sn-x name-x sn-maxw i)
  ;; 确定文字高度和间距（智能匹配）
  (if (and use-captured-height *dbq-captured-height* (> *dbq-captured-height* 0.0))
    (progn
      ;; 使用捕获的字高进行智能计算
      ;; ─────────────────────────────────────────────
      ;; 智能匹配规则：
      ;; 1. 标题高度 = 字高 × 1.2（比正文大20%）
      ;; 2. 行间距 = 字高 × 1.5（字高 + 字高的50%作为行距）
      ;; 3. 文本间距 = 字高 × 1.6（约1.5-2个字符宽度）
      ;; 4. 总计前间距 = 字高 × 0.3（小间隔分隔）
      ;; ─────────────────────────────────────────────
      (setq text-h *dbq-captured-height*
            title-h (* *dbq-captured-height* 1.2)
            line-h (* *dbq-captured-height* 1.5)
            text-spacing (* *dbq-captured-height* 1.6)
            total-spacing (* *dbq-captured-height* 0.3))
    )
    (progn
      ;; 使用默认值（字高10的情况）
      (setq text-h 10
            title-h 12
            line-h 15
            text-spacing 16.0
            total-spacing 5)
    )
  )
  (setq maxw 0.0)
  (foreach pair stats
    (setq maxw (max maxw
      ((lambda (s h / tb)
         (setq tb (textbox (list (cons 40 h) (cons 41 1.0) (cons 1 s))))
         (if tb (- (caadr tb) (caar tb)) 0.0)
       ) (car pair) text-h)
    ))
  )
  (setq maxw (max maxw
    ((lambda (s h / tb)
       (setq tb (textbox (list (cons 40 h) (cons 41 1.0) (cons 1 s))))
       (if tb (- (caadr tb) (caar tb)) 0.0)
     ) "总计" text-h)
  ))
  ;; 计算序号列最大宽度
  (setq sn-maxw 0.0
        i 1)
  (foreach pair stats
    (setq sn-maxw (max sn-maxw
      ((lambda (s h / tb)
         (setq tb (textbox (list (cons 40 h) (cons 41 1.0) (cons 1 s))))
         (if tb (- (caadr tb) (caar tb)) 0.0)
       ) (itoa i) text-h)
    ))
    (setq i (1+ i))
  )
  (setq y ry
        total 0
        sn-x rx
        name-x (+ rx sn-maxw text-spacing)
        num-x (+ name-x maxw text-spacing)
  )
  ;; 标题
  (entmakex
    (list
      (cons   0 "TEXT")
      (cons 100 "AcDbEntity")
      (cons  62 1)  ; 颜色：红色
      (cons 100 "AcDbText")
      (cons  10 (list rx y 0.0))
      (cons  40 title-h)
      (cons   1 "【分类汇总】")
      (cons  41 1.0)
      (cons  72 0)
      (cons  73 0)
    )
  )
  (setq y (- y line-h))
  
  ;; 分类明细
  (setq row-idx 0
        i 1)
  (foreach pair stats
    (setq total (+ total (cdr pair)))
    (setq row-color (if (= (rem row-idx 2) 0) 7 3))
    ;; 左侧序号（独立文本）
    (entmakex
      (list
        (cons   0 "TEXT")
        (cons 100 "AcDbEntity")
        (cons  62 row-color)
        (cons 100 "AcDbText")
        (cons  10 (list sn-x y 0.0))
        (cons  40 text-h)
        (cons   1 (itoa i))
        (cons  41 1.0)
        (cons  72 0)
        (cons  73 0)
      )
    )
    ;; 分类名文本
    (entmakex
      (list
        (cons   0 "TEXT")
        (cons 100 "AcDbEntity")
        (cons  62 row-color)
        (cons 100 "AcDbText")
        (cons  10 (list name-x y 0.0))
        (cons  40 text-h)
        (cons   1 (car pair))
        (cons  41 1.0)
        (cons  72 0)
        (cons  73 0)
      )
    )
    ;; 右侧数量文本（统一中心对齐到同一基准）
    (entmakex
      (list
        (cons   0 "TEXT")
        (cons 100 "AcDbEntity")
        (cons  62 row-color)
        (cons 100 "AcDbText")
        (cons  10 (list num-x y 0.0))
        (cons  40 text-h)
        (cons   1 (itoa (cdr pair)))
        (cons  41 1.0)
        (cons  72 1)
        (cons  11 (list num-x y 0.0))
        (cons 100 "AcDbText")
        (cons  73 0)
      )
    )
    (setq y (- y line-h))
    (setq row-idx (1+ row-idx))
    (setq i (1+ i))
  )
  
  ;; 总计
  (setq y (- y total-spacing))
  (entmakex
    (list
      (cons   0 "TEXT")
      (cons 100 "AcDbEntity")
      (cons  62 1)  ; 颜色：红色
      (cons 100 "AcDbText")
      (cons  10 (list name-x y 0.0))
      (cons  40 text-h)
      (cons   1 "总计")
      (cons  41 1.0)
      (cons  72 0)
      (cons  73 0)
    )
  )
  (entmakex
    (list
      (cons   0 "TEXT")
      (cons 100 "AcDbEntity")
      (cons  62 1)
      (cons 100 "AcDbText")
      (cons  10 (list num-x y 0.0))
      (cons  40 text-h)
      (cons   1 (itoa total))
      (cons  41 1.0)
      (cons  72 1)
      (cons  11 (list num-x y 0.0))
      (cons 100 "AcDbText")
      (cons  73 0)
    )
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 绘制纸张包围框
;;; a4x,a4y = 本页纸张框左上角坐标
;;;
;;; 纸张框左下角：(a4x, a4y - ph)
;;; ─────────────────────────────────────────────────────────
(defun dbq:a4-box (a4x a4y)
  (dbq:rect
    a4x
    (- a4y dbq:ph)
    dbq:pw
    dbq:ph
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 排版主逻辑
;;; sp = 用户点选的起点（A4框左上角）
;;;
;;; 位置计算（第i个标签，0起）：
;;;   组号  g = i / pg
;;;   组内序 k = i mod pg
;;;   行号  r = k / nc
;;;   列号  c = k mod nc
;;;
;;;   A4框左上角   a4x = sx
;;;                a4y = sy - g × gh
;;;
;;;   标签阵列左上角（居中后）：
;;;     content_lx = a4x + ox      (ox = 水平居中偏移)
;;;     content_ly = a4y - oy      (oy = 垂直居中偏移)
;;;
;;;   标签左上角 lx = content_lx + c × hs
;;;              ly = content_ly - r × vs
;;; ─────────────────────────────────────────────────────────
(defun dbq:layout (sp use-captured-height / sx sy i g r c lx ly a4x a4y clx cly cur-grp ngrp stats)
  (setq sx      (car sp)
        sy      (cadr sp)
        i       0
        cur-grp -1
        ngrp    0
        stats   (dbq:classify-labels *dbq-data*)  ; 统计分类
  )
  (foreach txt *dbq-data*
    (setq g   (/ i dbq:pg)
          r   (/ (rem i dbq:pg) dbq:nc)
          c   (rem i dbq:nc)
          ;; 当前组的A4框左上角
          a4x sx
          a4y (- sy (* g dbq:gh))
          ;; 标签内容区域左上角（水平居中）
          clx (+ a4x dbq:ox)
          cly (- a4y dbq:oy)
          ;; 当前标签左上角
          lx  (+ clx (* c dbq:hs))
          ly  (- cly (* r dbq:vs))
    )
    ;; 新组时先绘制A4包围框
    (if (/= g cur-grp)
      (progn
        (dbq:a4-box a4x a4y)
        ;; 如果是第一页（g=0）且未勾选"不生成分类汇总"，在右侧绘制分类汇总
        (if (and (= g 0) (/= *dbq-no-summary* 1) (/= *dbq-popup-summary* 1))
          (dbq:draw-summary (+ a4x dbq:pw 20) a4y stats use-captured-height)
        )
        (setq cur-grp g
              ngrp    (1+ ngrp))
      )
    )
    ;; 绘制标签
    (dbq:label lx ly txt)
    (setq i (1+ i))
  )
  ngrp   ; 返回实际组数（页数）
)

;;; ─────────────────────────────────────────────────────────
;;; Excel 列号转列字母（1->A, 27->AA）
;;; ─────────────────────────────────────────────────────────
(defun dbq:col->letter (col / res r)
  (setq res "")
  (while (> col 0)
    (setq r   (rem (1- col) 26)
          res (strcat (chr (+ 65 r)) res)
          col (/ (1- col) 26))
  )
  res
)

;;; ─────────────────────────────────────────────────────────
;;; 将数字列表写入当前激活的Excel工作表：
;;; 从当前活动单元格开始，一行一个，逐行往下填写
;;; nums = (12 5 8 ...)
;;; 成功返回 (T 写入区域地址 写完后选中的单元格地址)
;;; 失败返回 (nil 错误提示)
;;; ─────────────────────────────────────────────────────────
(defun dbq:excel-put-column (nums / xl wbs sh ac r c n ary rng nxt addr nxtaddr out o)
  (vl-load-com)
  (setq xl (vl-catch-all-apply 'vlax-get-or-create-object '("Excel.Application")))
  (if (or (null xl) (vl-catch-all-error-p xl))
    (list nil "未检测到Excel，请先打开Excel并选中起始单元格")
    (progn
      (setq out
        (vl-catch-all-apply
          '(lambda ()
             (if (equal :vlax-false (vlax-get-property xl 'visible))
               (vla-put-visible xl 1))
             (setq wbs (vlax-get-property xl 'workbooks))
             (if (= 0 (vla-get-count wbs)) (vlax-invoke wbs 'add))
             (setq sh (vlax-get-property xl 'activesheet)
                   ac (vlax-get-property xl 'ActiveCell)
                   r  (vlax-get-property ac 'Row)
                   c  (vlax-get-property ac 'Column)
                   n  (length nums))
             ;; 组成 n 行 1 列的二维数组，一次性写入 Value2
             (setq ary (vlax-make-safearray vlax-vbVariant (cons 0 (1- n)) (cons 0 0)))
             (vlax-safearray-fill ary (mapcar 'list nums))
             (setq addr (strcat (dbq:col->letter c) (itoa r) ":"
                                (dbq:col->letter c) (itoa (+ r n -1))))
             (setq rng (vlax-get-property sh 'Range addr))
             (vlax-put-property rng 'Value2 ary)
             T)))
      (if (and (not (vl-catch-all-error-p out)) rng)
        (progn
          ;; 选中位置移到写入区域下方一格，方便继续往下写
          (setq nxtaddr (strcat (dbq:col->letter c) (itoa (+ r n))))
          (vl-catch-all-apply
            '(lambda ()
               (setq nxt (vlax-get-property sh 'Range nxtaddr))
               (vlax-invoke-method nxt 'Select)))
        )
      )
      (foreach o (list rng nxt ac sh wbs xl)
        (if (and o (= (type o) 'VLA-OBJECT))
          (vl-catch-all-apply 'vlax-release-object (list o))))
      (if (or (vl-catch-all-error-p out) (null rng))
        (list nil "写入Excel失败，请确认Excel未处于单元格编辑状态")
        (list T addr nxtaddr)
      )
    )
  )
)

;;; [patch] Write name + count (2 columns) into Excel at the active cell
(defun dbq:excel-put-table (mult / xl wbs sh ac r c n ary rng rngn nxt addr nxtaddr out o)
  (vl-load-com)
  (setq xl (vl-catch-all-apply 'vlax-get-or-create-object '("Excel.Application")))
  (if (or (null xl) (vl-catch-all-error-p xl))
    (list nil "\316\264\274\354\262\342\265\275Excel\243\254\307\353\317\310\264\362\277\252Excel\262\242\321\241\326\320\306\360\312\274\265\245\324\252\270\361")
    (progn
      (setq out
        (vl-catch-all-apply
          '(lambda ()
             (if (equal :vlax-false (vlax-get-property xl 'visible))
               (vla-put-visible xl 1))
             (setq wbs (vlax-get-property xl 'workbooks))
             (if (= 0 (vla-get-count wbs)) (vlax-invoke wbs 'add))
             (setq sh (vlax-get-property xl 'activesheet)
                   ac (vlax-get-property xl 'ActiveCell)
                   r  (vlax-get-property ac 'Row)
                   c  (vlax-get-property ac 'Column)
                   n  (length *dbq-sum-stats*))
             ;; name column as text so names like "10" are not turned into numbers
             (setq rngn (vlax-get-property sh 'Range
                          (strcat (dbq:col->letter c) (itoa r) ":" (dbq:col->letter c) (itoa (+ r n -1)))))
             (vlax-put-property rngn 'NumberFormat "@")
             (setq ary (vlax-make-safearray vlax-vbVariant (cons 0 (1- n)) (cons 0 1)))
             (vlax-safearray-fill ary
               (mapcar '(lambda (pr) (list (car pr) (* (cdr pr) mult))) *dbq-sum-stats*))
             (setq addr (strcat (dbq:col->letter c) (itoa r) ":"
                                (dbq:col->letter (1+ c)) (itoa (+ r n -1))))
             (setq rng (vlax-get-property sh 'Range addr))
             (vlax-put-property rng 'Value2 ary)
             T)))
      (if (and (not (vl-catch-all-error-p out)) rng)
        (progn
          (setq nxtaddr (strcat (dbq:col->letter c) (itoa (+ r n))))
          (vl-catch-all-apply
            '(lambda ()
               (setq nxt (vlax-get-property sh 'Range nxtaddr))
               (vlax-invoke-method nxt 'Select)))
        )
      )
      (foreach o (list rng rngn nxt ac sh wbs xl)
        (if (and o (= (type o) 'VLA-OBJECT))
          (vl-catch-all-apply 'vlax-release-object (list o))))
      (if (or (vl-catch-all-error-p out) (null rng))
        (list nil "\320\264\310\353Excel\312\247\260\334\243\254\307\353\310\267\310\317Excel\316\264\264\246\323\332\265\245\324\252\270\361\261\340\274\255\327\264\314\254")
        (list T addr nxtaddr)
      )
    )
  )
)


;;; 弹窗按钮回调：每个分类的数量 * mult，写入Excel当前活动单元格起向下一行一个
(defun dbq:copy-counts (mult / nums res)
  (setq nums (mapcar '(lambda (pr) (* (cdr pr) mult)) *dbq-sum-stats*))
  (setq res  (if (and (boundp '*dbq-excel-2col*) (= *dbq-excel-2col* 1)) (dbq:excel-put-table mult) (dbq:excel-put-column nums)))
  (set_tile "t_msg"
    (if (car res)
      (strcat "已写入 " (cadr res)
              (if (= mult 1) "" (strcat "（数量*" (itoa mult) "）"))
              "，选中移至 " (caddr res))
      (cadr res)))
)

;;; ─────────────────────────────────────────────────────────
;;; 排除功能：DCL 文本转义（双引号、&）
;;; ─────────────────────────────────────────────────────────
(defun dbq:_dcl-esc (s / out i ch)
  (setq out "" i 1)
  (while (<= i (strlen s))
    (setq ch (substr s i 1))
    (setq out
      (strcat out
        (cond
          ((= ch "\"") "\\\"")
          ((= ch "&") "&&")
          (t ch))))
    (setq i (1+ i))
  )
  out
)

;;; 全选 / 全不选
(defun dbq:_ex-setall (v / i)
  (setq i 0)
  (repeat (length *dbq-ex-all*)
    (set_tile (strcat "t" (itoa i)) v)
    (setq i (1+ i))
  )
)

;;; 收集未勾选（需排除）的类型名，结果存入 *dbq-ex-result*
(defun dbq:_ex-collect (/ i p)
  (setq *dbq-ex-result* nil i 0)
  (foreach p *dbq-ex-all*
    (if (= (get_tile (strcat "t" (itoa i))) "0")
      (setq *dbq-ex-result* (append *dbq-ex-result* (list (car p))))
    )
    (setq i (1+ i))
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 排除对话框：列出全部文字类型（带复选框），取消勾选 = 排除
;;; all-stats = 完整统计 ((分类名 . 数量) ...)；excl = 当前已排除的分类名列表
;;; 返回新的已排除分类名列表；取消则原样返回 excl
;;; ─────────────────────────────────────────────────────────
(defun dbq:exclude-category-dialog (all-stats excl / fn fp id n cols per c r idx p ret)
  (setq n    (length all-stats)
        cols (cond ((<= n 15) 1) ((<= n 30) 2) ((<= n 45) 3) (t 4))
        per  (/ (+ n cols -1) cols)
        fn   (strcat (getenv "TEMP") "\\dbq_exc.dcl"))
  (setq fp (open fn "w"))
  (if (null fp)
    (progn (alert "无法写出排除弹窗的DCL文件！") excl)
    (progn
      (write-line "dbq_excl : dialog {" fp)
      (write-line "  label = \"排除文字类型\";" fp)
      (write-line "  : text { key = \"t_n\"; label = \"\"; }" fp)
      (write-line "  : text { label = \"取消勾选的类型，确定后将从统计结果中剔除\"; }" fp)
      (write-line "  : row {" fp)
      (setq c 0)
      (while (< c cols)
        (write-line "    : column {" fp)
        (setq r 0)
        (while (< r per)
          (setq idx (+ (* c per) r))
          (if (< idx n)
            (progn
              (setq p (nth idx all-stats))
              (write-line
                (strcat "      : toggle { key = \"t" (itoa idx) "\"; label = \""
                        (dbq:_dcl-esc (strcat (car p) "  (" (itoa (cdr p)) ")"))
                        "\"; }")
                fp)
            )
          )
          (setq r (1+ r))
        )
        (write-line "    }" fp)
        (setq c (1+ c))
      )
      (write-line "  }" fp)
      (write-line "  spacer_1;" fp)
      (write-line "  : row {" fp)
      (write-line "    : button { key = \"b_all\"; label = \"全选\"; fixed_width = true; width = 10; }" fp)
      (write-line "    : button { key = \"b_none\"; label = \"全不选\"; fixed_width = true; width = 10; }" fp)
      (write-line "  }" fp)
      (write-line "  ok_cancel;" fp)
      (write-line "}" fp)
      (close fp)
      (setq id (load_dialog fn))
      (cond
        ((or (null id) (minusp id))
         (alert "排除弹窗DCL加载失败！")
         excl)
        ((not (new_dialog "dbq_excl" id))
         (alert "排除弹窗初始化失败！")
         (unload_dialog id)
         excl)
        (t
         (setq *dbq-ex-all* all-stats)
         (set_tile "t_n" (strcat "共 " (itoa n) " 个文字类型"))
         (setq idx 0)
         (foreach p all-stats
           (set_tile (strcat "t" (itoa idx)) (if (member (car p) excl) "0" "1"))
           (setq idx (1+ idx))
         )
         (action_tile "b_all" "(dbq:_ex-setall \"1\")")
         (action_tile "b_none" "(dbq:_ex-setall \"0\")")
         (action_tile "accept" "(progn (dbq:_ex-collect) (done_dialog 1))")
         (action_tile "cancel" "(done_dialog 0)")
         (setq ret (dbq:start-dialog))
         (unload_dialog id)
         (if (= ret 1) *dbq-ex-result* excl))
      )
    )
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 补充选择：在当前文本数据基础上，再选一批文字追加汇入统计
;;; 沿用当前的选取模式（普通 / 智能合并 / 智能合并行）
;;; 返回新增的行列表（无新增为 nil）
;;; ─────────────────────────────────────────────────────────
(defun dbq:supplement-select (/ lines)
  (setq *dbq-dedup-base* *dbq-sel-ents*)
  (cond
    ((= *dbq-smart-merge* 1)
     (setq lines (dbq:get-selected-text-lines-smart-merge)))
    ((= *dbq-smart-merge-row* 1)
     (setq lines (dbq:get-selected-text-lines-smart-merge-row)))
    (t
     (setq lines (dbq:get-selected-text-lines)))
  )
  (if (and lines (> (length lines) 0))
    (progn
      (setq *dbq-data* (append *dbq-data* lines)
            *dbq-sel-ents* (append *dbq-sel-ents* *dbq-batch-ents*))
      ;; 同步追加到TXT文件
      (if (and (boundp '*dbq-path*) *dbq-path* (/= *dbq-path* ""))
        (dbq:write-txt *dbq-path* lines 1)
      )
      (princ (strcat "\n[OK] 已补充 " (itoa (length lines))
                     " 行，当前共 " (itoa (length *dbq-data*)) " 行。"))
      lines
    )
    (progn (princ "\n未选择任何可补充的文字对象。") nil)
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 重新选择：丢弃当前数据，重新选取文字并替换统计数据
;;; 沿用当前的选取模式；未选到任何文字则保持原数据不变
;;; 返回 t=已替换，nil=未改动
;;; ─────────────────────────────────────────────────────────
(defun dbq:reselect-lines (/ lines)
  (cond
    ((= *dbq-smart-merge* 1)
     (setq lines (dbq:get-selected-text-lines-smart-merge)))
    ((= *dbq-smart-merge-row* 1)
     (setq lines (dbq:get-selected-text-lines-smart-merge-row)))
    (t
     (setq lines (dbq:get-selected-text-lines)))
  )
  (if (and lines (> (length lines) 0))
    (progn
      (setq *dbq-data* lines
            *dbq-sel-ents* *dbq-batch-ents*)
      ;; 覆盖写入TXT文件
      (if (and (boundp '*dbq-path*) *dbq-path* (/= *dbq-path* ""))
        (dbq:write-txt *dbq-path* lines 0)
      )
      (princ (strcat "\n[OK] 已重新选择，共 " (itoa (length lines)) " 行。"))
      t
    )
    (progn (princ "\n未选择任何文字对象，保持原数据。") nil)
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 数量下放：安全取点（ESC 不抛错，返回 nil）
;;; base 非 nil 时用 getcorner（以 base 为基点的矩形框选）
;;; ─────────────────────────────────────────────────────────
(defun dbq:_safe-pick (base msg / r)
  (initget 0)
  (setq r (vl-catch-all-apply
            (if base 'getcorner 'getpoint)
            (if base (list base msg) (list msg))))
  (if (vl-catch-all-error-p r) nil r)
)

;;; ─────────────────────────────────────────────────────────
;;; 数量下放：把当前统计总数用单行文字写到图纸上
;;;   h = nil  ：首次，框选范围确定高度（适配范围宽高），文字居中放在范围中心
;;;   h = 数值 ：复用记忆高度，文字居中放在用户点击处
;;; 返回 (高度 写入的数字) ；取消/失败返回 nil
;;; ─────────────────────────────────────────────────────────
(defun dbq:drop-total (total h / str sty p1 p2 w hh tb tw pt wpt)
  (setq str (itoa total)
        sty (getvar "TEXTSTYLE"))
  (if (null h)
    (progn
      (prompt "\n请框选一个范围，数字高度将适配该范围。")
      (setq p1 (dbq:_safe-pick nil "\n指定范围第一角点："))
      (if p1 (setq p2 (dbq:_safe-pick p1 "\n指定范围对角点：")))
      (if (and p1 p2)
        (progn
          (setq w  (abs (- (car p2) (car p1)))
                hh (abs (- (cadr p2) (cadr p1))))
          (if (or (< w 1e-6) (< hh 1e-6))
            (progn (alert "框选范围无效（宽度或高度为0）。") (setq h nil))
            (progn
              (setq h hh)
              ;; 数字过宽时，按宽度等比缩小高度，使其完全落在范围内
              (setq tb (textbox (list (cons 1 str) (cons 40 h) (cons 7 sty))))
              (if tb
                (progn
                  (setq tw (- (caadr tb) (caar tb)))
                  (if (> tw w) (setq h (* h (/ w tw))))
                )
              )
              (setq pt (list (/ (+ (car p1) (car p2)) 2.0)
                             (/ (+ (cadr p1) (cadr p2)) 2.0)
                             (caddr p1)))
              (princ (strcat "\n已记住数字高度：" (rtos h 2 3)))
            )
          )
        )
      )
    )
    (setq pt (dbq:_safe-pick nil
               (strcat "\n点击数字放置位置（高度 " (rtos h 2 3) "）：")))
  )
  (if (and h pt)
    (progn
      (setq wpt (trans pt 1 0))
      (entmakex (list (cons 0 "TEXT") (cons 100 "AcDbEntity")
                      (cons 100 "AcDbText")
                      (cons 10 wpt) (cons 40 h) (cons 1 str)
                      (cons 7 sty)
                      (cons 72 1) (cons 11 wpt)
                      (cons 100 "AcDbText") (cons 73 2)))
      (list h total)
    )
    nil
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 数量下放连续模式：询问下一步，回车=继续选择文字，E/ESC=退出
;;; 返回 "E" 表示退出，其它（nil）表示继续
;;; ─────────────────────────────────────────────────────────
(defun dbq:_ask-next (/ k)
  (initget 0 "E")
  (setq k (vl-catch-all-apply 'getkword
            (list "\n数量已写入。回车继续选择文字，或输入 E 退出 [退出(E)] <继续>：")))
  (if (vl-catch-all-error-p k) "E" k)
)

;;; ─────────────────────────────────────────────────────────
;;; 查看选择：返回图形界面，高亮当前选择的文字并自动范围缩放
;;; 回车返回汇总弹窗；输入 Z 可重新缩放（平移/缩放后高亮丢失时使用）
;;; ─────────────────────────────────────────────────────────

;;; 图元是否仍然有效（未被删除）
(defun dbq:_ent-valid-p (en / r)
  (setq r (vl-catch-all-apply
            '(lambda ()
               (and en
                    (entget en)
                    (not (vlax-erased-p (vlax-ename->vla-object en)))))))
  (if (vl-catch-all-error-p r) nil r)
)

;;; 计算一组图元的整体范围，返回 ((minx miny) (maxx maxy))，失败返回 nil
(defun dbq:_ents-extents (ents / en pmin pmax vo pn px r)
  (foreach en ents
    (setq pn nil px nil vo nil)
    (setq vo (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
    (if (and vo (not (vl-catch-all-error-p vo)))
      (progn
        (setq r (vl-catch-all-apply 'vla-getboundingbox (list vo 'pn 'px)))
        (if (and (not (vl-catch-all-error-p r)) pn px)
          (progn
            (setq pn (vlax-safearray->list pn)
                  px (vlax-safearray->list px))
            (setq pmin (if pmin
                         (list (min (car pmin) (car pn)) (min (cadr pmin) (cadr pn)))
                         (list (car pn) (cadr pn)))
                  pmax (if pmax
                         (list (max (car pmax) (car px)) (max (cadr pmax) (cadr px)))
                         (list (car px) (cadr px))))
          )
        )
        (vl-catch-all-apply 'vlax-release-object (list vo))
      )
    )
  )
  (if (and pmin pmax) (list pmin pmax) nil)
)

;;; 范围缩放到这些图元（四周留 10% 边距）
(defun dbq:_zoom-to-ents (ents / ext p1 p2 m)
  (setq ext (dbq:_ents-extents ents))
  (if ext
    (progn
      (setq p1 (car ext)
            p2 (cadr ext)
            m  (* 0.1 (max (- (car p2) (car p1)) (- (cadr p2) (cadr p1)))))
      (if (< m 1e-6) (setq m 1.0))
      (vl-catch-all-apply 'vla-zoomwindow
        (list (vlax-get-acad-object)
              (vlax-3d-point (- (car p1) m) (- (cadr p1) m) 0.0)
              (vlax-3d-point (+ (car p2) m) (+ (cadr p2) m) 0.0)))
      t
    )
    nil
  )
)

;;; 高亮 / 取消高亮（mode: 3=高亮 4=取消）
(defun dbq:_hilite-ents (ents mode / en)
  (foreach en ents
    (vl-catch-all-apply 'redraw (list en mode))
  )
)

(defun dbq:view-selection (/ ents n k go)
  (setq ents (vl-remove-if-not 'dbq:_ent-valid-p *dbq-sel-ents*))
  (if (null ents)
    (alert "当前没有可查看的图形选择。\n（数据可能来自TXT文件，或所选文字已被删除）")
    (progn
      (setq n  (length ents)
            go t)
      (while go
        (dbq:_zoom-to-ents ents)
        (dbq:_hilite-ents ents 3)
        (prompt (strcat "\n[DBQ] 当前选择了 " (itoa n) " 个文字对象，已高亮并缩放显示。"))
        (initget "Z")
        (setq k (vl-catch-all-apply 'getkword
                  (list "\n回车返回汇总窗口 [重新缩放(Z)] <返回>: ")))
        (dbq:_hilite-ents ents 4)
        (if (and (not (vl-catch-all-error-p k)) (= k "Z"))
          nil
          (setq go nil)
        )
      )
    )
  )
  (princ)
)

;;; ─────────────────────────────────────────────────────────
;;; 弹窗显示分类汇总结果（带“排除”“补充选择”“重新选择”“数量下放”按钮，
;;; 循环直至用户点确定）
;;; 数量下放的高度记忆、累计和仅在本函数内存活，退出前显示总和并清空
;;; ─────────────────────────────────────────────────────────
(defun dbq:show-summary-dialog (stats / excl ret shown drop-h drop-sum drop-n r go)
  (setq excl nil ret 2 drop-h nil drop-sum 0 drop-n 0)
  (while (member ret '(2 3 4 5 6))
    (setq shown
      (vl-remove-if '(lambda (p) (member (car p) excl)) stats))
    (setq ret (dbq:_show-summary-once shown (length excl)))
    (cond
      ((= ret 2)
       (setq excl (dbq:exclude-category-dialog stats excl)))
      ((= ret 3)
       (if (dbq:supplement-select)
         (setq stats (dbq:classify-labels *dbq-data*))))
      ((= ret 4)
       (if (dbq:reselect-lines)
         (setq stats (dbq:classify-labels *dbq-data*)
               excl  nil)))
      ((= ret 6)
       ;; 查看选择：返回图形界面，高亮并缩放显示当前选择的文字，回车后重新弹出本窗口
       (dbq:view-selection))
      ((= ret 5)
       ;; 写入一次后不返回界面：连续「重新选择文字 → 下放数量」，输入 E 退出
       (setq r  (dbq:drop-total (apply '+ (mapcar 'cdr shown)) drop-h)
             go (if r t nil))
       (while go
         (if r
           (setq drop-h   (car r)
                 drop-sum (+ drop-sum (cadr r))
                 drop-n   (1+ drop-n)))
         (cond
           ((= (dbq:_ask-next) "E") (setq go nil))
           ((dbq:reselect-lines)
            (setq stats (dbq:classify-labels *dbq-data*)
                  excl  nil
                  shown stats)
            (setq r (dbq:drop-total (apply '+ (mapcar 'cdr shown)) drop-h)))
           ;; 没有选到文字：结束连续选择，返回界面
           (t (setq go nil))
         )
       ))
    )
  )
  ;; 关闭前最后一件事：命令栏显示写入数字总和，然后清空高度记忆
  (if (> drop-n 0)
    (princ (strcat "\n[数量下放] 共写入 " (itoa drop-n)
                   " 次，写入数字总和：" (itoa drop-sum))))
  (setq drop-h nil drop-sum 0 drop-n 0)
  t
)

;;; ─────────────────────────────────────────────────────────
;;; 汇总列表框高度自适应
;;; nitems = 列表总行数（表头 + 各分类 + 总计）
;;; 高度按行数自动增长，上限不超过 CAD 窗口总高度（扣除弹窗其余部分占用）
;;; 超过上限时列表出现滚动条
;;; 说明：DCL 高度单位≈10 像素(96DPI)；每行文字约占 0.75 个单位，故按 1.35 倍留余量
;;; ─────────────────────────────────────────────────────────
(defun dbq:_list-height (nitems / dpi pxu winh r maxlh want)
  ;; 系统缩放 DPI（读不到按 96）
  (setq dpi (vl-catch-all-apply 'vl-registry-read
              (list "HKEY_CURRENT_USER\\Control Panel\\Desktop\\WindowMetrics" "AppliedDPI")))
  (if (not (and (numberp dpi) (> dpi 0))) (setq dpi 96))
  (setq pxu (* 10.0 (/ dpi 96.0)))
  ;; CAD 主窗口高度（像素）；取不到则用绘图区高度加估算的界面占用
  (setq r (vl-catch-all-apply
            '(lambda () (vla-get-windowheight (vlax-get-acad-object)))))
  (setq winh
    (cond
      ((and (numberp r) (> r 0)) r)
      (t (+ (cadr (getvar "SCREENSIZE")) 150))))
  ;; 弹窗其余部分（标题栏、两行文字、三排按钮、边距）约占 16 个单位
  (setq maxlh (max 6 (- (fix (/ winh pxu)) 16)))
  (setq want  (1+ (fix (+ (* nitems 1.35) 0.999))))
  (max 6 (min want maxlh))
)

;;; ─────────────────────────────────────────────────────────
;;; 弹窗显示分类汇总结果（不写入图纸，无需点选位置）
;;; stats = 分类统计列表 ((分类名 . 数量) ...)
;;; ─────────────────────────────────────────────────────────
(defun dbq:_show-summary-once (stats nexcl / fn fp id namew total w1 w2 dlgw lh i p s ret)
  (setq namew 20
        total 0)
  (foreach p stats
    (setq namew (max namew (strlen (car p)))
          total (+ total (cdr p)))
  )
  (setq namew (min namew 60)
        w1    6
        w2    (+ w1 namew 3)
        dlgw  (+ w2 10)
        lh    (dbq:_list-height (+ (length stats) 2))
        fn    (strcat (getenv "TEMP") "\\dbq_sum.dcl"))
  (setq fp (open fn "w"))
  (if (null fp)
    (progn (alert "无法写出汇总弹窗的DCL文件！") nil)
    (progn
      (foreach s (list
          "dbq_sumdlg : dialog {"
          "  label = \"分类汇总结果\";"
          "  : text {"
          "    key = \"t_info\";"
          "    label = \"\";"
          (strcat "    width = " (itoa dlgw) ";")
          "  }"
          "  : list_box {"
          "    key = \"lb_sum\";"
          (strcat "    width = " (itoa dlgw) ";")
          (strcat "    height = " (itoa lh) ";")
          (strcat "    tabs = \"" (itoa w1) " " (itoa w2) "\";")
          "    tab_truncate = true;"
          "    fixed_width_font = false;"
          "  }"
          "  : text {"
          "    key = \"t_msg\";"
          "    label = \"\";"
          (strcat "    width = " (itoa dlgw) ";")
          "  }"
          "  : toggle { key = \"cb_xl2\"; label = \"\303\373\263\306+\312\375\301\277\266\274\320\264\310\353Excel\"; }"
          "  : row {"
          "    : button {"
          "      key = \"b_cp1\";"
          "      label = \"写入数量\";"
          "    }"
          "    : button {"
          "      key = \"b_cp2\";"
          "      label = \"写入数量*2\";"
          "    }"
          "    : button {"
          "      key = \"b_cp3\";"
          "      label = \"写入数量*3\";"
          "    }"
          "  }"
          "  : row {"
          "    : button {"
          "      key = \"b_excl\";"
          "      label = \"排除...\";"
          "    }"
          "    : button {"
          "      key = \"b_add\";"
          "      label = \"补充选择...\";"
          "    }"
          "    : button {"
          "      key = \"b_resel\";"
          "      label = \"重新选择...\";"
          "    }"
          "  }"
          "  : row {"
          "    : button {"
          "      key = \"b_drop\";"
          "      label = \"数量下放\";"
          "    }"
          "    : button {"
          "      key = \"b_view\";"
          "      label = \"查看选择\";"
          "    }"
          "    ok_only;"
          "  }"
          "}")
        (write-line s fp)
      )
      (close fp)
      (setq id (load_dialog fn))
      (cond
        ((or (null id) (minusp id))
         (alert "汇总弹窗DCL加载失败！")
         nil)
        ((not (new_dialog "dbq_sumdlg" id))
         (alert "汇总弹窗初始化失败！")
         (unload_dialog id)
         nil)
        (t
         (set_tile "t_info"
           (strcat "共 " (itoa total) " 个标签，" (itoa (length stats)) " 个分类"
                   (if (> nexcl 0) (strcat "（已排除 " (itoa nexcl) " 个类型）") "")))
         (start_list "lb_sum")
         (add_list "序号\t分类\t数量")
         (setq i 1)
         (foreach p stats
           (add_list (strcat (itoa i) "\t" (car p) "\t" (itoa (cdr p))))
           (setq i (1+ i))
         )
         (add_list (strcat "\t总计\t" (itoa total)))
         (end_list)
         (setq *dbq-sum-stats* stats)
         (set_tile "cb_xl2" (if (and (boundp '*dbq-excel-2col*) (= *dbq-excel-2col* 1)) "1" "0"))
         (action_tile "cb_xl2" "(setq *dbq-excel-2col* (atoi (get_tile \"cb_xl2\")))")
         (action_tile "b_cp1" "(dbq:copy-counts 1)")
         (action_tile "b_cp2" "(dbq:copy-counts 2)")
         (action_tile "b_cp3" "(dbq:copy-counts 3)")
         (action_tile "b_excl" "(done_dialog 2)")
         (action_tile "b_add" "(done_dialog 3)")
         (action_tile "b_resel" "(done_dialog 4)")
         (action_tile "b_drop" "(done_dialog 5)")
         (action_tile "b_view" "(done_dialog 6)")
         (action_tile "accept" "(done_dialog 1)")
         (setq ret (dbq:start-dialog))
         (unload_dialog id)
         ret)
      )
    )
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 将 DCL 对话框定义写入临时文件
;;; ─────────────────────────────────────────────────────────
(defun dbq:write-dcl (/ fn fp)
  (setq fn (strcat (getenv "TEMP") "\\dbq.dcl"))
  (if T
    (progn
      (setq fp (open fn "w"))
      (foreach s (list
    "dbq_dlg : dialog {"
    "  label = \"CAD 标签排版系统（DBQ）\";"
    "  : boxed_row {"
    "    label = \"TXT 文件\";"
    "    : edit_box {"
    "      key        = \"epath\";"
    "      width      = 44;"
    "      is_enabled = false;"
    "    }"
    "    : button {"
    "      key         = \"bsel\";"
    "      label       = \"选择TXT\";"
    "      width       = 10;"
    "      fixed_width = true;"
    "    }"
    "    : button {"
    "      key         = \"bwrite\";"
    "      label       = \"写回TXT\";"
    "      width       = 10;"
    "      fixed_width = true;"
    "    }"
    "  }"
    "  : edit_box {"
    "      key         = \"e_title\";"
    "      label       = \"标题说明:\";"
    "      width       = 48;"
    "    }"
    "  spacer_1;"
    "  : boxed_row {"
    "    label = \"纸张\";"
    "    : radio_row {"
    "      : radio_button { key = \"rb_a4\"; label = \"A4\"; }"
    "      : radio_button { key = \"rb_a3\"; label = \"A3\"; }"
    "      : radio_button { key = \"rb_custom\"; label = \"自定义\"; }"
    "    }"
    "    : edit_box { key = \"e_pw\"; label = \"宽:\"; width = 8; edit_width = 6; is_enabled = false; }"
    "    : edit_box { key = \"e_ph\"; label = \"高:\"; width = 8; edit_width = 6; is_enabled = false; }"
    "  }"
    "  spacer_1;"
    "  : boxed_row {"
    "    label = \"文字矩形\";"
    "    : edit_box {"
    "      key         = \"e_iw\";"
    "      label       = \"内框宽(W):\";"
    "      width       = 8;"
    "      edit_width  = 6;"
    "    }"
    "    : edit_box {"
    "      key         = \"e_ih\";"
    "      label       = \"内框高(H):\";"
    "      width       = 8;"
    "      edit_width  = 6;"
    "    }"
    "  }"
    "  : boxed_row {"
    "    label = \"外框尺寸\";"
    "    : edit_box {"
    "      key         = \"e_ow\";"
    "      label       = \"外框宽(W):\";"
    "      width       = 8;"
    "      edit_width  = 6;"
    "    }"
    "    : edit_box {"
    "      key         = \"e_oh\";"
    "      label       = \"外框高(H):\";"
    "      width       = 8;"
    "      edit_width  = 6;"
    "    }"
    "  }"
    "  : boxed_row {"
    "    label = \"文字压缩\";"
    "    : edit_box {"
    "      key         = \"e_ns\";"
    "      label       = \"阈值(字):\";"
    "      width       = 8;"
    "      edit_width  = 6;"
    "    }"
    "    : edit_box {"
    "      key         = \"e_cb\";"
    "      label       = \"压缩基准:\";"
    "      width       = 8;"
    "      edit_width  = 6;"
    "    }"
    "    : edit_box {"
    "      key         = \"e_th\";"
    "      label       = \"字高:\";"
    "      width       = 6;"
    "      edit_width  = 5;"
    "    }"
    "  }"
    "  : boxed_row {"
    "    label = \"标签间距\";"
    "    : edit_box {"
    "      key         = \"e_hg\";"
    "      label       = \"左右间距:\";"
    "      width       = 10;"
    "      edit_width  = 6;"
    "    }"
    "    : edit_box {"
    "      key         = \"e_vg\";"
    "      label       = \"上下间距:\";"
    "      width       = 10;"
    "      edit_width  = 6;"
    "    }"
    "  }"
    "  : boxed_row {"
    "    label = \"配置管理\";"
    "    : edit_box {"
    "      key         = \"e_cfgname\";"
    "      label       = \"名称:\";"
    "      width       = 14;"
    "    }"
    "    : button {"
    "      key         = \"b_cfgsave\";"
    "      label       = \"保存\";"
    "      width       = 6;"
    "      fixed_width = true;"
    "    }"
    "    : button {"
    "      key         = \"b_cfgdel\";"
    "      label       = \"删除\";"
    "      width       = 6;"
    "      fixed_width = true;"
    "    }"
    "  }"
    "  : popup_list {"
    "    key         = \"e_cfglist\";"
    "    width       = 46;"
    "  }"
     "  : row {"
     "    : toggle {"
     "      key         = \"cb_summary_only\";"
     "      label       = \"仅生成分类汇总\";"
     "      value       = \"0\";"
     "    }"
     "    : toggle {"
     "      key         = \"cb_no_summary\";"
     "      label       = \"不生成分类汇总\";"
     "      value       = \"0\";"
     "    }"
     "    : toggle {"
     "      key         = \"cb_popup_summary\";"
     "      label       = \"弹窗显示结果\";"
     "      value       = \"0\";"
     "    }"
     "  }"
     "  : toggle {"
     "    key         = \"cb_match_height\";"
     "    label       = \"字高匹配（使用写回TXT时捕获的文字高度）\";"
     "    value       = \"0\";"
     "  }"
     "  : row {"
     "    : toggle {"
     "      key         = \"cb_smart_merge\";"
     "      label       = \"写回TXT启用智能按列合并\";"
     "      value       = \"0\";"
     "    }"
      "    : toggle {"
      "      key         = \"cb_append\";"
      "      label       = \"追加写回\";"
      "      value       = \"0\";"
      "    }"
      "    : text {"
      "      key         = \"t_file_lines\";"
      "      label       = \"\";"
      "      width       = 6;"
      "      fixed_width = true;"
      "    }"
      "  }"
      "  : row {"
     "    : toggle {"
     "      key         = \"cb_smart_merge_row\";"
     "      label       = \"写回TXT启用智能按行合并\";"
     "      value       = \"0\";"
     "    }"
     "    : edit_box {"
     "      key         = \"e_merge_rows\";"
     "      label       = \"合并行数:\";"
     "      width       = 10;"
     "      edit_width  = 4;"
     "      value       = \"3\";"
     "    }"
     "  }"
      "  : edit_box {"
      "    key         = \"e_rowtol\";"
      "    label       = \"分行容差 (k):\";"
      "    width       = 12;"
      "    edit_width  = 8;"
      "  }"
      "  : text {"
      "    key         = \"t_rowtol_hint\";"
      "    label       = \"k 为高度比例，默认 0.5，建议 0.3-0.7（范围 0.1-2.0）\";"
      "    width       = 50;"
      "  }"
    "  spacer_1;"
    "  : text {"
    "    key         = \"t_preview\";"
    "    label       = \"\";"
    "    width       = 50;"
    "    alignment   = centered;"
    "  }"
    "  spacer_1;"
    "  : row {"
    "    : button {"
    "      key         = \"accept\";"
    "      label       = \"确定\";"
    "      is_default  = true;"
    "      width       = 10;"
    "      fixed_width = true;"
    "    }"
    "    : button {"
    "      key         = \"cancel\";"
    "      label       = \"取消\";"
    "      is_cancel   = true;"
    "      width       = 10;"
    "      fixed_width = true;"
    "    }"
    "    : button {"
    "      key         = \"b_undo_append\";"
    "      label       = \"撤销上次追加\";"
    "      width       = 16;"
    "      fixed_width = true;"
    "    }"
    "  }"
    "  : text {"
    "    key         = \"t_status\";"
    "    label       = \"\";"
    "    width       = 50;"
    "    alignment   = centered;"
    "  }"
    "}"
  )
      (write-line s fp)
    )
    (close fp)
  )
  )
  fn
)

;;; ─────────────────────────────────────────────────────────
;;; 自动计算纸张高度
;;; 根据宽度、标签尺寸、间距和数据量计算最小所需高度
;;; ─────────────────────────────────────────────────────────
(defun dbq:auto-calc-height (/ pw ow oh hg vg nc ntotal nr ph-min)
  (setq pw (atoi (get_tile "e_pw"))
        ow (atoi (get_tile "e_ow"))
        oh (atoi (get_tile "e_oh"))
        hg (atoi (get_tile "e_hg"))
        vg (atoi (get_tile "e_vg"))
  )
  ;; 计算列数
  (setq nc (max 1 (fix (/ (+ (- pw 14) hg) (+ ow hg)))))
  
  ;; 获取标签总数
  (setq ntotal (if (and (boundp '*dbq-data*) *dbq-data*)
                 (length *dbq-data*)
                 0)
  )
  
  ;; 如果有数据，计算所需行数
  (if (> ntotal 0)
    (progn
      ;; 所需行数 = 向上取整(总数 / 列数)
      (setq nr (fix (+ (/ (float ntotal) nc) 0.999999)))
      ;; 最小高度 = 上下边距 + 行数×标签高 + (行数-1)×垂直间距
      (setq ph-min (+ 14 (* nr oh) (* (max 0 (1- nr)) vg)))
      ;; 填入高度
      (set_tile "e_ph" (itoa ph-min))
      (dbq:update-preview)
    )
    ;; 没有数据时，使用默认高度210
    (progn
      (set_tile "e_ph" "210")
      (dbq:update-preview)
    )
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 更新排版预览摘要
;;; 根据当前对话框参数计算并显示：X列×X行=X个/页，共X页
;;; ─────────────────────────────────────────────────────────
(defun dbq:update-preview (/ pw ph ow oh hg vg nc nr pg npg ntotal preview-str)
  (setq pw (atoi (get_tile "e_pw"))
        ph (atoi (get_tile "e_ph"))
        ow (atoi (get_tile "e_ow"))
        oh (atoi (get_tile "e_oh"))
        hg (atoi (get_tile "e_hg"))
        vg (atoi (get_tile "e_vg"))
  )
  ;; 计算列数、行数、每页标签数
  (setq nc (max 1 (fix (/ (+ (- pw 14) hg) (+ ow hg))))
        nr (max 1 (fix (/ (+ (- ph 14) vg) (+ oh vg))))
        pg (* nc nr)
  )
  ;; 计算总页数（如果已加载数据）
  (setq ntotal (if (and (boundp '*dbq-data*) *dbq-data*)
                 (length *dbq-data*)
                 0)
        npg (if (> ntotal 0)
              (fix (+ (/ (float ntotal) pg) 0.999999))  ; 向上取整
              0)
  )
  ;; 构建预览字符串
  (setq preview-str
    (if (> ntotal 0)
      (strcat (itoa nc) "列×" (itoa nr) "行=" (itoa pg) "个/页，共" (itoa ntotal) "个标签，" (itoa npg) "页")
      (strcat (itoa nc) "列×" (itoa nr) "行=" (itoa pg) "个/页")
    )
  )
  (set_tile "t_preview" preview-str)
)

;;; 更新文件行数标签（对话框实时显示用）
(defun dbq:update-file-lines-label (/ n)
  (if (/= (get_tile "cb_append") "1")
    (set_tile "t_file_lines" "")
    (progn
      (setq n (if (and (boundp '*dbq-data*) *dbq-data*) (length *dbq-data*) 0))
      (set_tile "t_file_lines" (itoa n))
    )
  )
)

;;; 开启追加写回时：清空TXT已有内容和内存统计数据，确保全新开始
(defun dbq:clear-for-append ()
  (if (and (boundp '*dbq-path*) *dbq-path* (/= *dbq-path* "") (findfile *dbq-path*))
    (dbq:write-txt *dbq-path* nil 0)
  )
  (setq *dbq-data* nil
        *dbq-backup-data* nil
        *dbq-sel-ents* nil
        *dbq-sel-backup* nil)
  (princ)
)

;;; 毫秒延时（不阻塞对话框刷新）
(defun dbq:delay-ms (ms / start)
  (setq start (getvar "date"))
  (while (< (* (- (getvar "date") start) 86400000.0) ms))
)

;;; 行数标签闪烁2次（隐藏/显示交替，模拟红绿闪烁）
(defun dbq:flash-lines-label (/ i label)
  (setq label (get_tile "t_file_lines"))
  (setq i 0)
  (while (< i 4)
    (set_tile "t_file_lines" "")
    (dbq:delay-ms 150)
    (set_tile "t_file_lines" label)
    (dbq:delay-ms 150)
    (setq i (1+ i))
  )
)

;;; 撤销上一次追加写回
(defun dbq:undo-append (/ n)
  (if (not *dbq-backup-data*)
    (alert "没有可撤销的追加操作")
    (progn
      (setq *dbq-sel-ents* *dbq-sel-backup*
            *dbq-data* (mapcar '(lambda (x) x) *dbq-backup-data*)
            *dbq-backup-data* nil)
      ;; 内存数据已还原；仅当指定了TXT路径时才同步写回文件（无需再读回）
      (if (or (null *dbq-path*) (= *dbq-path* "")
              (dbq:write-txt *dbq-path* *dbq-data* 0))
        (progn
          (setq n (length *dbq-data*))
          (set_tile "t_file_lines" (itoa n))
          (dbq:flash-lines-label)
        )
        (alert "撤销失败：无法写入文件")
      )
    )
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 主命令入口：DBQ
;;; ─────────────────────────────────────────────────────────
;;; 连续选择：撤销提示处直接点击/框选，作为下一批选择的起点
;;; ─────────────────────────────────────────────────────────
(setq *dbq-pre-ss* nil)

;;; 以已点取的第一点开始选择：先按点选，选不到则要求第二角点做窗选/窗交
(defun dbq:pre-select (p / ss p2 fl)
  (setq fl '((0 . "TEXT,MTEXT")))
  (setq ss (ssget p fl))
  (if (null ss)
    (progn
      (setq p2 (getcorner p "\n指定对角点: "))
      (if p2
        (setq ss (ssget (if (< (car p2) (car p)) "_C" "_W") p p2 fl))
      )
    )
  )
  ss
)

;;; 选择集 -> 图元名列表
(defun dbq:ss->list (ss / i out)
  (setq i 0 out nil)
  (if ss
    (while (< i (sslength ss))
      (setq out (cons (ssname ss i) out)
            i   (1+ i))
    )
  )
  (reverse out)
)

;;; 选择入口（包装）：调用原选择函数，并把本次选中的图元记录到 *dbq-batch-ents*
;;; 供“查看选择”按钮使用
(defun dbq:ssget-batch (filter / ss base out en i)
  (setq ss   (dbq:_ssget-batch0 filter)
        base *dbq-dedup-base*
        *dbq-dedup-base* nil
        *dbq-dup-skipped* 0)
  ;; 去重：本次选中的图元若已在已统计的图元中，则排除，避免重复统计
  (if (and ss base)
    (progn
      (setq i 0 out (ssadd))
      (while (< i (sslength ss))
        (setq en (ssname ss i))
        (if (member en base)
          (setq *dbq-dup-skipped* (1+ *dbq-dup-skipped*))
          (ssadd en out)
        )
        (setq i (1+ i))
      )
      (if (> *dbq-dup-skipped* 0)
        (prompt (strcat "\n[DBQ] 已排除 " (itoa *dbq-dup-skipped*)
                        " 个重复选择的文字（之前已统计过）。")))
      (setq ss (if (> (sslength out) 0) out nil))
    )
  )
  (setq *dbq-batch-ents* (dbq:ss->list ss))
  ss
)

;;; 选择入口：若有预选集，先高亮，允许继续追加选择，回车结束；否则普通选择
(defun dbq:_ssget-batch0 (filter / pre ss i n)
  (setq pre *dbq-pre-ss*
        *dbq-pre-ss* nil)
  (if pre
    (progn
      (setq i 0 n (sslength pre))
      (while (< i n) (redraw (ssname pre i) 3) (setq i (1+ i)))
      (prompt (strcat "\n已选 " (itoa n) " 个，可继续追加选择，回车结束本批："))
      (setq ss (ssget filter))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (ssadd (ssname ss i) pre)
            (setq i (1+ i))
          )
        )
      )
      (setq i 0 n (sslength pre))
      (while (< i n) (redraw (ssname pre i) 4) (setq i (1+ i)))
      pre
    )
    (ssget filter)
  )
)

;;; ─────────────────────────────────────────────────────────
;;; dbq:report-stats ― 命令行汇报当前累计的统计分类数量
;;; ─────────────────────────────────────────────────────────
(defun dbq:report-stats (data / stats n maxn)
  (setq stats (dbq:classify-labels data)
        n 0
        maxn 40)
  (foreach pr stats
    (setq n (1+ n))
    (if (<= n maxn)
      (prompt (strcat "\n    " (car pr) "  x " (itoa (cdr pr))))
    )
  )
  (if (> n maxn)
    (prompt (strcat "\n    ...... 其余 " (itoa (- n maxn)) " 个分类未列出"))
  )
  ;; 汇总行放在最后一行显示
  (prompt (strcat "\n[DBQ] 当前累计：共 " (itoa (length data)) " 个标签，"
                  (itoa (length stats)) " 个分类。"))
  (princ)
)

;;; ─────────────────────────────────────────────────────────
;;; ─────────────────────────────────────────────────────────
;;; dbq:run-output ― 执行输出（原主界面“确定”按钮的排版/汇总流程）
;;; popup-only 为 T 且勾选了“弹窗显示结果”时：只弹窗显示，不写入CAD
;;; 否则：直接按当前选项执行写入CAD（排版/汇总），并按需弹窗
;;; ─────────────────────────────────────────────────────────
(defun dbq:run-output (popup-only / old-echo sp stats ngrp)
  (setq old-echo (getvar "CMDECHO"))
  (if (and popup-only (= *dbq-popup-summary* 1) (/= *dbq-no-summary* 1))
    (progn
      (dbq:init)
      (setq stats (dbq:classify-labels *dbq-data*))
      (dbq:show-summary-dialog stats)
      (princ (strcat "\n[OK] 分类汇总完成（弹窗显示）！共 " (itoa (length *dbq-data*)) " 个标签。"))
    )
    (progn
          (dbq:init)
          (setvar "CMDECHO" 0)
          (initget 1)
          (if (= *dbq-summary-only* 1)
            (if (= *dbq-popup-summary* 1)
              (progn
                (setq stats (dbq:classify-labels *dbq-data*))
                (dbq:show-summary-dialog stats)
                (princ (strcat "\n[OK] 分类汇总完成（弹窗显示）！共 " (itoa (length *dbq-data*)) " 个标签。"))
              )
            (progn
              (setq sp (getpoint "\n请在CAD中点击分类汇总左上角起点："))
              (if sp
                (progn
                  (setq sp (trans sp 1 0))
                  (setq stats (dbq:classify-labels *dbq-data*))
                  (dbq:draw-summary (car sp) (cadr sp) stats (= *dbq-match-height* 1))
                  (princ (strcat "\n[OK] 分类汇总完成！共 " (itoa (length *dbq-data*)) " 个标签。"))
                )
              )
            ))
            (progn
              (setq sp (getpoint "\n请在CAD中点击标签阵列左上角起点："))
              (if sp
                (progn
                  (setq sp (trans sp 1 0))
                  (setq ngrp (dbq:layout sp (= *dbq-match-height* 1)))
                  (if (and *dbq-title* (/= *dbq-title* ""))
                    (progn
                      (setq dbq:ts (strcat *dbq-title* " 共" (itoa (length *dbq-data*)) "个")
                            dbq:th 12
                            dbq:twf 1.0)
                      (setq dbq:tb (textbox (list (cons 40 dbq:th) (cons 41 dbq:twf) (cons 1 dbq:ts)))
                            dbq:tw (- (caadr dbq:tb) (caar dbq:tb)))
                      (if (> dbq:tw 297)
                        (progn
                          (setq dbq:me (entmakex (list (cons 0 "MTEXT") (cons 100 "AcDbEntity") (cons 62 1)
                                                       (cons 100 "AcDbMText")
                                                       (cons 10 (list (car sp) (+ (cadr sp) 10) 0.0))
                                                       (cons 40 dbq:th) (cons 1 dbq:ts) (cons 41 297.0)
                                                       (cons 71 1) (cons 72 1))))
                          (setq dbq:vo (vlax-ename->vla-object dbq:me))
                          (vla-getboundingbox dbq:vo 'dbq:pn 'dbq:px)
                          (setq dbq:pn (vlax-safearray->list dbq:pn)
                                dbq:px (vlax-safearray->list dbq:px)
                                dbq:mh (- (cadr dbq:px) (cadr dbq:pn)))
                          (vla-move dbq:vo
                            (vlax-3d-point 0 0 0)
                            (vlax-3d-point 0 dbq:mh 0))
                          (vlax-release-object dbq:vo)
                        )
                        (entmakex (list (cons 0 "TEXT") (cons 100 "AcDbEntity") (cons 62 1)
                                       (cons 100 "AcDbText")
                                       (cons 10 (list (car sp) (+ (cadr sp) 10) 0.0))
                                       (cons 40 dbq:th) (cons 1 dbq:ts) (cons 41 dbq:twf)
                                       (cons 72 0) (cons 73 0)))
                      )
                    )
                  )
                  (princ (strcat "\n[OK] 排版完成！共 "
                                 (itoa (length *dbq-data*))
                                 " 个标签，"
                                 (itoa ngrp)
                                 " 组（A4页）。"))
                  (if (and (= *dbq-popup-summary* 1) (/= *dbq-no-summary* 1))
                    (dbq:show-summary-dialog (dbq:classify-labels *dbq-data*))
                  )
                )
              )
            )
          )
          (setvar "CMDECHO" old-echo)
    )
  )
  (princ)
)

(defun c:DBQ (/ dcl-fn dcl-id ret sp ngrp old-echo stats _target _lines _batch-n _more _hist _k _last *error*)
  ;; 初始化
  (dbq:init)
  (setq old-echo (getvar "CMDECHO"))
  ;; 本地错误处理
  (defun *error* (msg)
    (if old-echo (setvar "CMDECHO" old-echo))
    (if dcl-id (unload_dialog dcl-id))
    (if (and msg (/= msg "Function cancelled") (/= msg "quit / exit abort"))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )
  ;; ── 对话框循环（ret=2 时重新打开对话框，代替递归） ──
  (setq ret 1)
  (while (>= ret 1)
    ;; 重新初始化 DCL
    (setq dcl-fn (dbq:write-dcl)
          dcl-id (load_dialog dcl-fn))
    (if (or (null dcl-id) (minusp dcl-id))
      (progn (alert "DCL 加载失败！请检查 TEMP 目录权限。") (setq dcl-id nil))
    )
    (if (and dcl-id (not (new_dialog "dbq_dlg" dcl-id)))
      (progn
        (alert "对话框初始化失败！")
        (unload_dialog dcl-id)
        (setq dcl-id nil)
      )
    )

    (if dcl-id
      (progn
        ;; 显示上次选择的路径
        (if (and *dbq-path* (/= *dbq-path* ""))
          (set_tile "epath" *dbq-path*)
        )
        ;; 设置标题说明
        (set_tile "e_title" (if (and (boundp '*dbq-title*) *dbq-title*) *dbq-title* ""))
        ;; 设置文字矩形宽高初始值
        (set_tile "e_iw" (itoa (if (and (boundp '*dbq-iw*) *dbq-iw*) *dbq-iw* 79)))
        (set_tile "e_ih" (itoa (if (and (boundp '*dbq-ih*) *dbq-ih*) *dbq-ih* 20)))
        (set_tile "e_ow" (itoa (if (and (boundp '*dbq-ow*) *dbq-ow*) *dbq-ow* 81)))
        (set_tile "e_oh" (itoa (if (and (boundp '*dbq-oh*) *dbq-oh*) *dbq-oh* 22)))
        ;; 设置文字压缩参数初始值
        (set_tile "e_ns" (itoa (if (and (boundp '*dbq-ns*) *dbq-ns*) *dbq-ns* 5)))
        (set_tile "e_cb" (rtos  (if (and (boundp '*dbq-cb*) *dbq-cb*) *dbq-cb* 5.0) 2 1))
        (set_tile "e_th" (itoa (if (and (boundp '*dbq-th*) *dbq-th*) *dbq-th* 10)))
        (set_tile "e_hg" (itoa (if (and (boundp '*dbq-hg*) *dbq-hg*) *dbq-hg* 7)))
        (set_tile "e_vg" (itoa (if (and (boundp '*dbq-vg*) *dbq-vg*) *dbq-vg* 7)))
        ;; 设置纸张选择
        (set_tile (nth *dbq-paper* '("rb_a4" "rb_a3" "rb_custom")) "1")
        (set_tile "e_pw" (itoa *dbq-pw*))
        (set_tile "e_ph" (itoa *dbq-ph*))
        ;; 根据纸张类型设置输入框启用/禁用状态
        (if (= *dbq-paper* 2)
          (progn (mode_tile "e_pw" 0) (mode_tile "e_ph" 0))
          (progn (mode_tile "e_pw" 1) (mode_tile "e_ph" 1))
        )
        ;; 填充配置下拉框，恢复上次选中的配置
        (dbq:populate-cfglist)
        (if *dbq-configs*
          (progn
            (if (or (null *dbq-cfg-index*)
                    (< *dbq-cfg-index* 0)
                    (>= *dbq-cfg-index* (length *dbq-configs*)))
              (setq *dbq-cfg-index* 0))
            (dbq:apply-config *dbq-cfg-index*)
            (set_tile "e_cfglist" (itoa *dbq-cfg-index*))
          )
        )
        (set_tile "cb_summary_only" (itoa (if (and (boundp '*dbq-summary-only*) *dbq-summary-only*) *dbq-summary-only* 0)))
        (set_tile "cb_no_summary" (itoa (if (and (boundp '*dbq-no-summary*) *dbq-no-summary*) *dbq-no-summary* 0)))
        (set_tile "cb_popup_summary" (itoa (if (and (boundp '*dbq-popup-summary*) *dbq-popup-summary*) *dbq-popup-summary* 0)))
        (set_tile "cb_match_height" (itoa (if (and (boundp '*dbq-match-height*) *dbq-match-height*) *dbq-match-height* 0)))
        (set_tile "cb_smart_merge" (itoa (if (and (boundp '*dbq-smart-merge*) *dbq-smart-merge*) *dbq-smart-merge* 0)))
        (set_tile "cb_smart_merge_row" (itoa (if (and (boundp '*dbq-smart-merge-row*) *dbq-smart-merge-row*) *dbq-smart-merge-row* 0)))
        (set_tile "e_merge_rows" (itoa (if (and (boundp '*dbq-merge-rows*) *dbq-merge-rows*) *dbq-merge-rows* 3)))
        (set_tile "cb_append" (itoa (if (and (boundp '*dbq-append*) *dbq-append*) *dbq-append* 0)))
        (set_tile "e_rowtol" (rtos (if (and (boundp '*dbq-rowtol*) *dbq-rowtol* (= (type *dbq-rowtol*) 'REAL)) *dbq-rowtol* 0.5) 2 2))
        ;; 更新提示文本
        (set_tile "t_rowtol_hint" (if (and (boundp '*dbq-rowtol*) *dbq-rowtol* (= (type *dbq-rowtol*) 'REAL))
                                       (strcat "k=" (rtos *dbq-rowtol* 2 2) " (height ratio)")
                                       "k=0.5 (height ratio, default)"))
        (dbq:update-file-lines-label)
        (if (= (get_tile "cb_append") "1")
          (mode_tile "b_undo_append" 0)
          (mode_tile "b_undo_append" 1)
        )
        (if (= (get_tile "cb_summary_only") "1")
          (progn
            (mode_tile "e_title" 1) (mode_tile "e_iw" 1) (mode_tile "e_ih" 1)
            (mode_tile "e_ow" 1) (mode_tile "e_oh" 1) (mode_tile "e_ns" 1)
            (mode_tile "e_cb" 1) (mode_tile "e_th" 1) (mode_tile "e_hg" 1) (mode_tile "e_vg" 1)
          )
        )
        ;; 互锁初始状态
        (if (= (get_tile "cb_smart_merge_row") "1")
          (mode_tile "e_merge_rows" 0)
          (mode_tile "e_merge_rows" 1)
        )
        ;; 初始化预览摘要
        (dbq:update-preview)
        ;; ── action_tiles ──────────────────────────
        (action_tile "bsel"
          (vl-prin1-to-string
            '(progn
               (setq *dbq-title* (get_tile "e_title"))
               (setq *dbq-iw* (atoi (get_tile "e_iw"))
                     *dbq-ih* (atoi (get_tile "e_ih"))
                     *dbq-ow* (atoi (get_tile "e_ow"))
                     *dbq-oh* (atoi (get_tile "e_oh")))
               (setq *dbq-ns* (atoi (get_tile "e_ns"))
                     *dbq-cb* (atof (get_tile "e_cb"))
                     *dbq-th* (atoi (get_tile "e_th"))
                     *dbq-hg* (atoi (get_tile "e_hg"))
                     *dbq-vg* (atoi (get_tile "e_vg")))
               (setq *dbq-paper* (cond ((= (get_tile "rb_a4") "1") 0)
                                       ((= (get_tile "rb_a3") "1") 1)
                                       (t 2))
                     *dbq-pw* (atoi (get_tile "e_pw"))
                     *dbq-ph* (atoi (get_tile "e_ph")))
               ;; 判断当前是否已有选择的文件地址，如有则先清除已有的
               (setq _old *dbq-path*)
               (if (and _old (/= _old ""))
                 (progn
                   (setq *dbq-path* ""
                         *dbq-data* nil)
                   (set_tile "epath" "")
                   (dbq:update-file-lines-label)
                 )
               )
               (setq _fn (getfiled "请选择标签TXT文件" _old "txt" 0))
               (if _fn
                 (progn
                   (setq *dbq-path* _fn)
                   (setq *dbq-sel-ents* nil)
                   (setq *dbq-data* (dbq:read-txt _fn))
                    (set_tile "epath" _fn)
                    (if (= (get_tile "rb_custom") "1")
                      (dbq:auto-calc-height)
                      (dbq:update-preview)
                    )
                    (dbq:update-file-lines-label)
                  )
                )
              )
           )
        )
        (action_tile "rb_a4" "(mode_tile \"e_pw\" 1)(mode_tile \"e_ph\" 1)(set_tile \"e_pw\" \"297\")(set_tile \"e_ph\" \"210\")(dbq:update-preview)")
        (action_tile "rb_a3" "(mode_tile \"e_pw\" 1)(mode_tile \"e_ph\" 1)(set_tile \"e_pw\" \"420\")(set_tile \"e_ph\" \"297\")(dbq:update-preview)")
        (action_tile "rb_custom" "(mode_tile \"e_pw\" 0)(mode_tile \"e_ph\" 0)")
        (action_tile "e_pw" "(if (and (= (get_tile \"rb_custom\") \"1\") (boundp '*dbq-data*) *dbq-data*) (dbq:auto-calc-height) (dbq:update-preview))")
        (action_tile "e_ph" "(dbq:update-preview)")
        (action_tile "e_ow" "(if (and (= (get_tile \"rb_custom\") \"1\") (boundp '*dbq-data*) *dbq-data*) (dbq:auto-calc-height) (dbq:update-preview))")
        (action_tile "e_oh" "(if (and (= (get_tile \"rb_custom\") \"1\") (boundp '*dbq-data*) *dbq-data*) (dbq:auto-calc-height) (dbq:update-preview))")
        (action_tile "e_hg" "(if (and (= (get_tile \"rb_custom\") \"1\") (boundp '*dbq-data*) *dbq-data*) (dbq:auto-calc-height) (dbq:update-preview))")
        (action_tile "e_vg" "(if (and (= (get_tile \"rb_custom\") \"1\") (boundp '*dbq-data*) *dbq-data*) (dbq:auto-calc-height) (dbq:update-preview))")
(action_tile "cb_summary_only"
"(if (= (get_tile \"cb_summary_only\") \"1\") (progn (set_tile \"cb_no_summary\" \"0\")(mode_tile \"e_title\" 1)(mode_tile \"e_iw\" 1)(mode_tile \"e_ih\" 1)(mode_tile \"e_ow\" 1)(mode_tile \"e_oh\" 1)(mode_tile \"e_ns\" 1)(mode_tile \"e_cb\" 1)(mode_tile \"e_th\" 1)(mode_tile \"e_hg\" 1)(mode_tile \"e_vg\" 1)) (progn (mode_tile \"e_title\" 0)(mode_tile \"e_iw\" 0)(mode_tile \"e_ih\" 0)(mode_tile \"e_ow\" 0)(mode_tile \"e_oh\" 0)(mode_tile \"e_ns\" 0)(mode_tile \"e_cb\" 0)(mode_tile \"e_th\" 0)(mode_tile \"e_hg\" 0)(mode_tile \"e_vg\" 0)))"
)
(action_tile "cb_no_summary"
"(if (= (get_tile \"cb_no_summary\") \"1\") (progn (set_tile \"cb_summary_only\" \"0\")(set_tile \"cb_popup_summary\" \"0\")(mode_tile \"e_title\" 0)(mode_tile \"e_iw\" 0)(mode_tile \"e_ih\" 0)(mode_tile \"e_ow\" 0)(mode_tile \"e_oh\" 0)(mode_tile \"e_ns\" 0)(mode_tile \"e_cb\" 0)(mode_tile \"e_th\" 0)(mode_tile \"e_hg\" 0)(mode_tile \"e_vg\" 0)))"
)
(action_tile "cb_popup_summary"
"(if (= (get_tile \"cb_popup_summary\") \"1\") (set_tile \"cb_no_summary\" \"0\"))"
)
        (action_tile "cb_smart_merge"
          "(if (= (get_tile \"cb_smart_merge\") \"1\") (set_tile \"cb_smart_merge_row\" \"0\"))"
        )
        (action_tile "cb_smart_merge_row"
          "(if (= (get_tile \"cb_smart_merge_row\") \"1\") (progn (set_tile \"cb_smart_merge\" \"0\") (mode_tile \"e_merge_rows\" 0)) (mode_tile \"e_merge_rows\" 1))"
        )
        (action_tile "cb_append"
          "(if (= (get_tile \"cb_append\") \"1\") (dbq:clear-for-append))(dbq:update-file-lines-label)(if (= (get_tile \"cb_append\") \"1\") (mode_tile \"b_undo_append\" 0) (mode_tile \"b_undo_append\" 1))"
        )
        (action_tile "b_undo_append"
          "(dbq:undo-append)"
        )
        (action_tile "bwrite"
          (vl-prin1-to-string
            '(progn
               (setq *dbq-title* (get_tile "e_title"))
               (setq *dbq-summary-only* (atoi (get_tile "cb_summary_only")))
               (setq *dbq-no-summary* (atoi (get_tile "cb_no_summary")))
               (setq *dbq-popup-summary* (atoi (get_tile "cb_popup_summary")))
               (setq *dbq-match-height* (atoi (get_tile "cb_match_height")))
               (setq *dbq-smart-merge* (atoi (get_tile "cb_smart_merge")))
               (setq *dbq-smart-merge-row* (atoi (get_tile "cb_smart_merge_row")))
               (setq *dbq-merge-rows* (max 2 (atoi (get_tile "e_merge_rows"))))
               (setq *dbq-append* (atoi (get_tile "cb_append")))
                (setq *dbq-rowtol* (atof (get_tile "e_rowtol")))
                (if (<= *dbq-rowtol* 0.0) (setq *dbq-rowtol* 0.5))
                (setq *dbq-cfg-index* (atoi (get_tile "e_cfglist")))
                (dbq:save-state)
                (setq *dbq-iw* (atoi (get_tile "e_iw"))
                     *dbq-ih* (atoi (get_tile "e_ih"))
                     *dbq-ow* (atoi (get_tile "e_ow"))
                     *dbq-oh* (atoi (get_tile "e_oh"))
                     *dbq-ns* (atoi (get_tile "e_ns"))
                     *dbq-cb* (atof (get_tile "e_cb"))
                     *dbq-th* (atoi (get_tile "e_th"))
                     *dbq-hg* (atoi (get_tile "e_hg"))
                     *dbq-vg* (atoi (get_tile "e_vg")))
                (setq *dbq-paper* (cond ((= (get_tile "rb_a4") "1") 0)
                                        ((= (get_tile "rb_a3") "1") 1)
                                        (t 2))
                      *dbq-pw* (atoi (get_tile "e_pw"))
                      *dbq-ph* (atoi (get_tile "e_ph")))
                (done_dialog 2)
             )
          )
        )
        (action_tile "accept"
          (vl-prin1-to-string
            '(progn
               (setq *dbq-title* (get_tile "e_title"))
               (setq *dbq-iw* (atoi (get_tile "e_iw"))
                     *dbq-ih* (atoi (get_tile "e_ih"))
                     *dbq-ow* (atoi (get_tile "e_ow"))
                     *dbq-oh* (atoi (get_tile "e_oh")))
               (setq *dbq-ns* (atoi (get_tile "e_ns"))
                     *dbq-cb* (atof (get_tile "e_cb"))
                     *dbq-th* (atoi (get_tile "e_th"))
                     *dbq-hg* (atoi (get_tile "e_hg"))
                     *dbq-vg* (atoi (get_tile "e_vg")))
               (setq *dbq-paper* (cond ((= (get_tile "rb_a4") "1") 0)
                                       ((= (get_tile "rb_a3") "1") 1)
                                       (t 2))
                     *dbq-pw* (atoi (get_tile "e_pw"))
                     *dbq-ph* (atoi (get_tile "e_ph")))
               (setq *dbq-summary-only* (atoi (get_tile "cb_summary_only")))
               (setq *dbq-no-summary* (atoi (get_tile "cb_no_summary")))
               (setq *dbq-popup-summary* (atoi (get_tile "cb_popup_summary")))
               (setq *dbq-match-height* (atoi (get_tile "cb_match_height")))
               (setq *dbq-smart-merge* (atoi (get_tile "cb_smart_merge")))
               (setq *dbq-smart-merge-row* (atoi (get_tile "cb_smart_merge_row")))
               (setq *dbq-merge-rows* (max 2 (atoi (get_tile "e_merge_rows"))))
               (setq *dbq-append* (atoi (get_tile "cb_append")))
                (setq *dbq-rowtol* (atof (get_tile "e_rowtol")))
                (if (<= *dbq-rowtol* 0.0) (setq *dbq-rowtol* 0.5))
                (setq *dbq-cfg-index* (atoi (get_tile "e_cfglist")))
                (dbq:save-state)
                (if (or (null *dbq-data*) (zerop (length *dbq-data*)))
                  (alert "请先选择TXT文件，且文件中至少有一行内容！")
                  (done_dialog 1)
                )
             )
          )
        )
        (action_tile "e_cfglist"
          (vl-prin1-to-string
            '(progn (dbq:apply-config (atoi (get_tile "e_cfglist"))))
          )
        )
        (action_tile "b_cfgsave"
          (vl-prin1-to-string
            '(progn
               (setq _cfgname (get_tile "e_cfgname"))
               (if (/= _cfgname "")
                 (progn
                   (setq _cfg (list _cfgname
                                    (atoi (get_tile "e_iw"))
                                    (atoi (get_tile "e_ih"))
                                    (atoi (get_tile "e_ow"))
                                    (atoi (get_tile "e_oh"))
                                    (atoi (get_tile "e_ns"))
                                    (atof (get_tile "e_cb"))
                                    (atoi (get_tile "e_th"))
                                    (atoi (get_tile "e_hg"))
                                    (atoi (get_tile "e_vg"))
                                    (get_tile "e_title")))
                   (setq *dbq-configs* (dbq:update-config *dbq-configs* _cfg))
                   (dbq:save-configs *dbq-configs*)
                   (dbq:populate-cfglist)
                   (setq *dbq-cfg-index* (dbq:find-config *dbq-configs* _cfgname))
                   (set_tile "e_cfglist" (itoa *dbq-cfg-index*))
                 )
                 (alert "请先输入配置名称！")
               )
             )
          )
        )
        (action_tile "b_cfgdel"
          (vl-prin1-to-string
            '(progn
               (setq _idx (atoi (get_tile "e_cfglist")))
               (if (and *dbq-configs* (>= _idx 0) (< _idx (length *dbq-configs*)))
                 (progn
                   (setq *dbq-configs* (dbq:remove-config *dbq-configs* _idx))
                   (dbq:save-configs *dbq-configs*)
                   (dbq:populate-cfglist)
                   (setq *dbq-cfg-index* 0)
                   (if *dbq-configs*
                     (dbq:apply-config 0)
                     (set_tile "e_cfgname" "")
                   )
                 )
               )
             )
          )
        )
        (action_tile "cancel" "(dbq:save-state)(done_dialog 0)")

        (setq ret (dbq:start-dialog))
        (unload_dialog dcl-id)
      )
      (setq ret 0)
    )

    ;; ── 处理对话框结果 ──────────────────────────────
    (cond
      ((= ret 1)
        ;; 排版模式
        (dbq:run-output nil)
        (setq ret 0)  ;; 退出循环
      )
      ((= ret 2)
        ;; 写回TXT模式
        (if (eq (dbq:write-back-flow) 'done)
          (setq ret 0)  ;; 已输出结果（追加模式/弹窗模式），退出循环，不再返回界面
        )
        ;; 其它情况 ret 保持 2，继续循环打开对话框
      )
    )
  )

  (princ)
)

;;; ─────────────────────────────────────────────────────────
;;; dbq:write-back-flow ― 写回TXT流程（DBQ界面“写回TXT”按钮与 DBV 命令共用）
;;; 继承DBQ界面复选框状态：追加写回、弹窗显示结果、智能合并等
;;; 返回值：
;;;   'done    已完成输出（追加模式连续选择后输出；或非追加+弹窗模式直接弹窗），调用者不应再输出
;;;   'written 已写回至少一批，但尚未输出（非追加且未开启弹窗），由调用者决定后续动作
;;;   nil      未写入任何内容
;;; ─────────────────────────────────────────────────────────
(defun dbq:write-back-flow (/ _target _lines _batch-n _more _hist _k _last res)
  (setq res nil)
        ;; 数据以内存 *dbq-data* 为准；仅当用户在主界面指定了TXT路径时才同步落盘，
        ;; 未指定路径时 _target=nil，纯内存处理，不再生成临时TXT文件
        (setq _target
          (if (and *dbq-path* (/= *dbq-path* ""))
            *dbq-path*
            nil))
        (progn
          (progn
            (setq _batch-n 0
                  _hist nil
                  *dbq-pre-ss* nil
                  *dbq-sel-hist* nil
                  _more t)
            (if (= *dbq-append* 1)
              (prompt "\n[DBQ] 追加写回已开启：连续选择模式，选完一批后可按V撤销，空回车结束。")
              (prompt "\n[DBQ] 追加写回未开启：只选一批。"))
            ;; 追加模式：连续选择多批，不返回界面；空选择(直接回车)结束
            ;; 非追加模式：只选一批，写完回到界面
            (while _more
              ;; 已写入至少一批：先给出撤销入口，输入 V 撤销上一批，回车继续选择
              (if (and (= *dbq-append* 1) (> _batch-n 0))
                (progn
                  (prompt (strcat "\n[DBQ] 第 " (itoa _batch-n) " 批：本批选择了 "
                                  (itoa (length _last)) " 个标签，"
                                  (itoa (length (dbq:classify-labels _last))) " 个分类；"
                                  "累计共 " (itoa (length *dbq-data*)) " 个标签。"))
                  (initget "V")
                  ;; 直接点击/框选=开始下一批；V=撤销上一批；回车=结束并输出
                  (setq _k (getpoint "\n直接点击/框选开始下一批，V=撤销上一批，回车=结束并输出 [撤销(V)]: "))
                  (cond
                    ((= _k "V")
                     (setq *dbq-data* (car _hist)
                           _hist      (cdr _hist)
                           *dbq-sel-ents* (car *dbq-sel-hist*)
                           *dbq-sel-hist* (cdr *dbq-sel-hist*)
                           _batch-n   (1- _batch-n))
                     (if _target (dbq:write-txt _target *dbq-data* 0))
                     (princ "\n[OK] 已撤销上一批，请重新选择。")
                     (if *dbq-data*
                       (dbq:report-stats *dbq-data*)
                       (princ "\n[DBQ] 当前累计：0 个标签。")))
                    ((null _k)
                     (setq _more nil))
                    ((listp _k)
                     (setq *dbq-pre-ss* (dbq:pre-select _k)))
                  )
                )
              )
              (if _more
                (progn
              (setq *dbq-dedup-base* (if (= *dbq-append* 1) *dbq-sel-ents* nil))
              (cond
                ((= *dbq-smart-merge* 1)
                 (setq _lines (dbq:get-selected-text-lines-smart-merge)))
                ((= *dbq-smart-merge-row* 1)
                 (setq _lines (dbq:get-selected-text-lines-smart-merge-row)))
                (t
                 (setq _lines (dbq:get-selected-text-lines)))
              )
              (if (and _lines (> (length _lines) 0))
                (if (or (null _target) (dbq:write-txt _target _lines *dbq-append*))
                  (progn
                    (if (= *dbq-append* 1)
                      (progn
                        (setq *dbq-backup-data* (mapcar '(lambda (x) x) *dbq-data*))
                        (setq *dbq-sel-backup* *dbq-sel-ents*))
                    )
                    (setq _hist (cons *dbq-data* _hist))
                    (setq *dbq-sel-hist* (cons *dbq-sel-ents* *dbq-sel-hist*))  ;; 记录写入前快照，供V撤销
                    (setq _last _lines)                   ;; 记录本批内容，供撤销提示显示
                    (setq *dbq-data* (if (= *dbq-append* 1)
                                       (append *dbq-data* _lines)
                                       _lines))
                    (setq *dbq-sel-ents* (if (= *dbq-append* 1)
                                           (append *dbq-sel-ents* *dbq-batch-ents*)
                                           *dbq-batch-ents*))
                    (setq _batch-n (1+ _batch-n))
                    (princ (if _target
                             (strcat "\n[OK] 已写回TXT：" _target "，共 " (itoa (length _lines)) " 行。")
                             (strcat "\n[OK] 已读取文字（仅内存，未写TXT），共 " (itoa (length _lines)) " 行。")))
                    (dbq:report-stats *dbq-data*)
                  )
                  (progn
                    (setq _more nil)  ;; 写入失败，停止
                    (prompt "\n[DBQ] 写入TXT失败，已停止连续选择。"))
                )
                (if (> *dbq-dup-skipped* 0)
                  (prompt "\n[DBQ] 本批文字均已统计过，未新增内容。")
                  (progn
                    (setq _more nil)  ;; 空选择：结束连续选择
                    (if (= _batch-n 0)
                      (alert "未选择任何可写回的文字对象（TEXT/MTEXT）。")
                    )
                  )
                )
              )
              (if (/= *dbq-append* 1) (setq _more nil))
                )
              )
            )
            ;; 追加模式且已写入至少一批：不返回界面，直接弹窗/写入CAD
            (if (and (= *dbq-append* 1) (> _batch-n 0))
              (progn
                (dbq:run-output t)
                ;; 流程结束：清空统计数据（指定了TXT时同时清空其内容），下次选择重新开始，不累加本次数据
                (if _target (dbq:write-txt _target nil 0))
                (setq *dbq-data* nil
                      *dbq-backup-data* nil)
                (setq *dbq-sel-ents* nil *dbq-sel-backup* nil)
                (princ (if _target
                         "\n[DBQ] 本轮统计已结束，TXT内容已清空。"
                         "\n[DBQ] 本轮统计已结束，统计数据已清空。"))
                (setq res 'done)  ;; 退出循环
              )
            )
            ;; 未开启追加写回、但开启了“弹窗显示结果”：写回成功后不返回界面，直接弹窗显示
            ;; （非追加模式下TXT内容即为本次数据，保留不清空）
            (if (and (/= *dbq-append* 1) (> _batch-n 0)
                     (= *dbq-popup-summary* 1) (/= *dbq-no-summary* 1))
              (progn
                (dbq:run-output t)
                (setq res 'done)  ;; 退出循环，不再返回界面
              )
            )
          )
        )
  ;; 已写回至少一批、但没有走到输出
  (if (and (null res) _batch-n (> _batch-n 0))
    (setq res 'written)
  )
  res
)

;;; ─────────────────────────────────────────────────────────
;;; DBV ― 快捷写回TXT（不显示主界面）
;;; 完全继承DBQ界面复选框的当前状态：
;;;   · 追加写回：开启=连续多批选择，空回车结束后输出并清空TXT；未开启=只选一批
;;;   · 弹窗显示结果：开启=只弹窗显示汇总，不写入CAD
;;;   · 智能合并/按行合并、不汇总、仅汇总 等同样按界面状态执行
;;; 未开启追加写回、也未开启弹窗时，写回后立即排版/汇总（等同主界面“确定”）
;;; ─────────────────────────────────────────────────────────
(defun c:DBV (/ old-echo res *error*)
  (dbq:init)   ;; 同时读取DBQ界面上次保存的复选框状态
  (setq old-echo (getvar "CMDECHO"))
  (defun *error* (msg)
    (if old-echo (setvar "CMDECHO" old-echo))
    (if (and msg (/= msg "Function cancelled") (/= msg "quit / exit abort"))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )
  (setq res (dbq:write-back-flow))
  (if (eq res 'written)
    (dbq:run-output nil)
  )
  (if old-echo (setvar "CMDECHO" old-echo))
  (princ)
)

;;; ─────────────────────────────────────────────────────────
;;; 配置管理 ― 辅助函数
;;; ─────────────────────────────────────────────────────────

(defun dbq:cfg-file ()
  (strcat (getenv "TEMP") "\\dbq_configs.dat")
)

;; 加载配置列表
(defun dbq:load-configs (/ fn fp line lst parts)
  (setq lst nil)
  (if (setq fp (open (dbq:cfg-file) "r"))
    (progn
      (while (setq line (read-line fp))
        ;; 按 | 拆分
        (setq parts nil)
        (while (vl-string-search "|" line)
          (setq parts (append parts (list (substr line 1 (vl-string-search "|" line))))
                line (substr line (+ (vl-string-search "|" line) 2))
          )
        )
        (setq parts (append parts (list line)))
        ;; parts = (name iw ih ns cb th hg vg)
        (cond
          ;; 最新版：11字段 (name iw ih ow oh ns cb th hg vg title)
          ((>= (length parts) 11)
           (setq lst (append lst (list (list (nth 0 parts)
                                             (atoi (nth 1 parts))
                                             (atoi (nth 2 parts))
                                             (atoi (nth 3 parts))
                                             (atoi (nth 4 parts))
                                             (atoi (nth 5 parts))
                                             (atof (nth 6 parts))
                                             (atoi (nth 7 parts))
                                             (atoi (nth 8 parts))
                                             (atoi (nth 9 parts))
                                             (nth 10 parts)
                                       )))
           )
          )
          ;; 10字段版 (name iw ih ow oh ns cb th hg vg)，补title=""
          ((>= (length parts) 10)
           (setq lst (append lst (list (list (nth 0 parts)
                                             (atoi (nth 1 parts))
                                             (atoi (nth 2 parts))
                                             (atoi (nth 3 parts))
                                             (atoi (nth 4 parts))
                                             (atoi (nth 5 parts))
                                             (atof (nth 6 parts))
                                             (atoi (nth 7 parts))
                                             (atoi (nth 8 parts))
                                             (atoi (nth 9 parts))
                                             ""
                                       )))
           )
          )
          ;; 中版：8字段 (name iw ih ns cb th hg vg)，补ow/oh=iw+2, ih+2
          ((>= (length parts) 8)
           (setq lst (append lst (list (list (nth 0 parts)
                                             (atoi (nth 1 parts))
                                             (atoi (nth 2 parts))
                                             (+ (atoi (nth 1 parts)) 2)  ; ow
                                             (+ (atoi (nth 2 parts)) 2)  ; oh
                                             (atoi (nth 3 parts))
                                             (atof (nth 4 parts))
                                             (atoi (nth 5 parts))
                                             (atoi (nth 6 parts))
                                             (atoi (nth 7 parts))
                                             ""
                                       )))
           )
          )
          ;; 旧版：6字段，补ow/oh、间距7、title=""
          ((>= (length parts) 6)
           (setq lst (append lst (list (list (nth 0 parts)
                                             (atoi (nth 1 parts))
                                             (atoi (nth 2 parts))
                                             (+ (atoi (nth 1 parts)) 2)  ; ow
                                             (+ (atoi (nth 2 parts)) 2)  ; oh
                                             (atoi (nth 3 parts))
                                             (atof (nth 4 parts))
                                             (atoi (nth 5 parts))
                                             7  ; hg
                                             7  ; vg
                                             ""
                                       )))
           )
          )
        )
      )
      (close fp)
    )
  )
  lst
)

;; 保存配置列表
(defun dbq:save-configs (cfgs / fn fp)
  (setq fp (open (dbq:cfg-file) "w"))
  (foreach c cfgs
    (write-line
      (strcat (car c) "|"
              (itoa (cadr c)) "|"   ; iw
              (itoa (caddr c)) "|"  ; ih
              (itoa (cadddr c)) "|" ; ow
              (itoa (nth 4 c)) "|"  ; oh
              (itoa (nth 5 c)) "|"  ; ns
              (rtos (nth 6 c) 2 1) "|"  ; cb
              (itoa (nth 7 c)) "|"  ; th
              (itoa (nth 8 c)) "|"  ; hg
              (itoa (nth 9 c)) "|"  ; vg
              (nth 10 c)            ; title
      )
      fp
    )
  )
  (close fp)
)

;; 更新（同名覆盖）或添加配置
(defun dbq:update-config (cfgs cfg / name found rest)
  (setq name (car cfg) found nil rest nil)
  (foreach c cfgs
    (if (= (car c) name)
      (setq found t rest (append rest (list cfg)))
      (setq rest (append rest (list c)))
    )
  )
  (if (not found)
    (setq rest (append rest (list cfg)))
  )
  rest
)

;; 按索引删除配置
(defun dbq:remove-config (cfgs idx / i rest)
  (setq i 0 rest nil)
  (foreach c cfgs
    (if (/= i idx)
      (setq rest (append rest (list c)))
    )
    (setq i (1+ i))
  )
  rest
)

;; 查找配置名对应的索引
(defun dbq:find-config (cfgs name / i result)
  (setq i 0 result -1)
  (foreach c cfgs
    (if (= (car c) name) (setq result i))
    (setq i (1+ i))
  )
  result
)

;; 刷新下拉框
(defun dbq:populate-cfglist (/)
  (start_list "e_cfglist")
  (if *dbq-configs*
    (foreach c *dbq-configs* (add_list (car c)))
    (add_list "")
  )
  (end_list)
)

;; 将下拉框选中配置的数值填入各文本框
(defun dbq:apply-config (idx / cfg)
  (if (and *dbq-configs* (>= idx 0) (< idx (length *dbq-configs*)))
    (progn
      (setq cfg (nth idx *dbq-configs*))
      (set_tile "e_cfgname" (car cfg))
      (set_tile "e_iw" (itoa (nth 1 cfg)))
      (set_tile "e_ih" (itoa (nth 2 cfg)))
      (set_tile "e_ow" (itoa (nth 3 cfg)))
      (set_tile "e_oh" (itoa (nth 4 cfg)))
      (set_tile "e_ns" (itoa (nth 5 cfg)))
      (set_tile "e_cb" (rtos (nth 6 cfg) 2 1))
      (set_tile "e_th" (itoa (nth 7 cfg)))
      (set_tile "e_hg" (itoa (nth 8 cfg)))
      (set_tile "e_vg" (itoa (nth 9 cfg)))
      (set_tile "e_title" (nth 10 cfg))
      (dbq:update-preview)
    )
  )
)

;;; ─────────────────────────────────────────────────────────
;;; 复选框状态长久保存
;;; ─────────────────────────────────────────────────────────
(defun dbq:state-file ()
  (strcat (getenv "TEMP") "\\dbq_state.dat")
)

(defun dbq:load-state (/ fn fp line p key val)
  (if (not (boundp '*dbq-summary-only*)) (setq *dbq-summary-only* 0))
  (if (not (boundp '*dbq-no-summary*)) (setq *dbq-no-summary* 0))
  (if (not (boundp '*dbq-popup-summary*)) (setq *dbq-popup-summary* 0))
  (if (not (boundp '*dbq-cfg-index*)) (setq *dbq-cfg-index* 0))
  (if (not (boundp '*dbq-match-height*)) (setq *dbq-match-height* 0))
  (if (not (boundp '*dbq-smart-merge*)) (setq *dbq-smart-merge* 0))
  (if (not (boundp '*dbq-smart-merge-row*)) (setq *dbq-smart-merge-row* 0))
  (if (not (boundp '*dbq-append*)) (setq *dbq-append* 0))
  (if (not (boundp '*dbq-merge-rows*)) (setq *dbq-merge-rows* 3))
  (if (not (and (boundp '*dbq-rowtol*) *dbq-rowtol* (= (type *dbq-rowtol*) 'REAL))) (setq *dbq-rowtol* 0.5))
  (setq fp (open (dbq:state-file) "r"))
  (if fp
    (progn
      (while (setq line (read-line fp))
        (setq p (vl-string-search "=" line))
        (if p
          (progn
            (setq key (substr line 1 p)
                  val (substr line (+ p 2))
            )
            (cond
              ((= key "summary_only") (setq *dbq-summary-only* (atoi val)))
              ((= key "no_summary") (setq *dbq-no-summary* (atoi val)))
              ((= key "popup_summary") (setq *dbq-popup-summary* (atoi val)))
              ((= key "cfg_index") (setq *dbq-cfg-index* (atoi val)))
              ((= key "match_height") (setq *dbq-match-height* (atoi val)))
              ((= key "smart_merge") (setq *dbq-smart-merge* (atoi val)))
              ((= key "smart_merge_row") (setq *dbq-smart-merge-row* (atoi val)))
              ((= key "append") (setq *dbq-append* (atoi val)))
              ((= key "merge_rows") (setq *dbq-merge-rows* (max 2 (atoi val))))
              ((= key "rowtol") (setq *dbq-rowtol* (max 0.1 (min 2.0 (atof val)))))
            )
          )
        )
      )
      (close fp)
    )
  )
)

(defun dbq:save-state (/ fp)
  (setq fp (open (dbq:state-file) "w"))
  (if fp
    (progn
      (write-line (strcat "summary_only=" (itoa (if (boundp '*dbq-summary-only*) *dbq-summary-only* 0))) fp)
      (write-line (strcat "no_summary=" (itoa (if (boundp '*dbq-no-summary*) *dbq-no-summary* 0))) fp)
      (write-line (strcat "popup_summary=" (itoa (if (boundp '*dbq-popup-summary*) *dbq-popup-summary* 0))) fp)
      (write-line (strcat "cfg_index=" (itoa (if (boundp '*dbq-cfg-index*) *dbq-cfg-index* 0))) fp)
      (write-line (strcat "match_height=" (itoa (if (boundp '*dbq-match-height*) *dbq-match-height* 0))) fp)
      (write-line (strcat "smart_merge=" (itoa (if (boundp '*dbq-smart-merge*) *dbq-smart-merge* 0))) fp)
      (write-line (strcat "smart_merge_row=" (itoa (if (boundp '*dbq-smart-merge-row*) *dbq-smart-merge-row* 0))) fp)
      (write-line (strcat "append=" (itoa (if (boundp '*dbq-append*) *dbq-append* 0))) fp)
      (write-line (strcat "merge_rows=" (itoa (if (boundp '*dbq-merge-rows*) *dbq-merge-rows* 3))) fp)
      (write-line (strcat "rowtol=" (rtos (if (and (boundp '*dbq-rowtol*) *dbq-rowtol* (= (type *dbq-rowtol*) 'REAL)) *dbq-rowtol* 0.5) 2 2)) fp)
      (close fp)
    )
  )
)

;;; ─────────────────────────────────────────────────────────
(princ "\n[ DBQ ] 标签排版系统已加载。输入 DBQ 启动程序。\n")
(princ)
;;; ─────────────────────────────────────────────────────────
;;; END OF DBQ.LSP
;;; ─────────────────────────────────────────────────────────
