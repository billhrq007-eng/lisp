; SCASE_SentenceCase.lsp
; 功能：TEXT / MTEXT 英文转换为句首大写格式
; 命令：SCASE
(vl-load-com)

(defun sc:alpha-p (ch / n)
  (and ch
       (= (strlen ch) 1)
       (setq n (ascii ch))
       (or (and (>= n 65) (<= n 90))
           (and (>= n 97) (<= n 122)))))

(defun sc:end-p (ch)
  (member ch '("." "!" "?" "。" "！" "？")))

(defun sc:lower (ch) (strcase ch T))
(defun sc:upper (ch) (strcase ch))

(defun sc:text-case (s / i n ch out cap)
  (setq i 1 n (strlen s) out "" cap T)
  (while (<= i n)
    (setq ch (substr s i 1))
    (cond
      ((sc:alpha-p ch)
       (setq out (strcat out (if cap (sc:upper ch) (sc:lower ch))))
       (setq cap nil))
      ((sc:end-p ch)
       (setq out (strcat out ch))
       (setq cap T))
      (T
       (setq out (strcat out ch))))
    (setq i (1+ i)))
  out)

(defun sc:semi-code-p (ch)
  (member (strcase ch) '("A" "C" "F" "H" "Q" "S" "T" "W")))

(defun sc:mtext-case (s / i n ch nx out cap j ctrl)
  (setq i 1 n (strlen s) out "" cap T)
  (while (<= i n)
    (setq ch (substr s i 1))
    (cond
      ((= ch "\\")
       (if (< i n)
         (progn
           (setq nx (substr s (1+ i) 1))
           (cond
             ((= (strcase nx) "P")
              (setq out (strcat out "\\" nx)
                    cap T
                    i (+ i 2)))
             ((sc:semi-code-p nx)
              (setq ctrl (strcat "\\" nx)
                    j (+ i 2))
              (while (and (<= j n) (/= (substr s j 1) ";"))
                (setq ctrl (strcat ctrl (substr s j 1))
                      j (1+ j)))
              (if (and (<= j n) (= (substr s j 1) ";"))
                (setq ctrl (strcat ctrl ";")
                      j (1+ j)))
              (setq out (strcat out ctrl)
                    i j))
             (T
              (setq out (strcat out "\\" nx)
                    i (+ i 2)))))
         (progn
           (setq out (strcat out ch))
           (setq i (1+ i)))))
      ((sc:alpha-p ch)
       (setq out (strcat out (if cap (sc:upper ch) (sc:lower ch))))
       (setq cap nil
             i (1+ i)))
      ((sc:end-p ch)
       (setq out (strcat out ch)
             cap T
             i (1+ i)))
      (T
       (setq out (strcat out ch)
             i (1+ i)))))
  out)

(defun sc:process (e / o typ old new)
  (setq o   (vlax-ename->vla-object e)
        typ (cdr (assoc 0 (entget e)))
        old (vla-get-TextString o))
  (cond
    ((= typ "TEXT")  (setq new (sc:text-case old)))
    ((= typ "MTEXT") (setq new (sc:mtext-case old))))
  (if new
    (progn
      (vla-put-TextString o new)
      (vla-Update o)
      T)
    nil))

(defun c:SCASE (/ *error* acad doc ss i cnt undo)
  (setq acad (vlax-get-acad-object)
        doc  (vla-get-ActiveDocument acad)
        undo nil)

  (defun *error* (msg)
    (if undo
      (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (if (and msg
             (not (member msg '("Function cancelled" "quit / exit abort" "console break"))))
      (princ (strcat "\nSCASE 错误: " msg)))
    (princ))

  (setq ss (ssget "_I" '((0 . "TEXT,MTEXT"))))
  (if (null ss)
    (setq ss (ssget "\n请选择需要转换的 TEXT/MTEXT: " '((0 . "TEXT,MTEXT")))))

  (if ss
    (progn
      (vla-StartUndoMark doc)
      (setq undo T i 0 cnt 0)
      (repeat (sslength ss)
        (if (sc:process (ssname ss i))
          (setq cnt (1+ cnt)))
        (setq i (1+ i)))
      (vla-EndUndoMark doc)
      (setq undo nil)
      (princ (strcat "\n转换完成，共处理 " (itoa cnt) " 个文字对象。")))
    (princ "\n未选择文字对象。"))
  (princ))

(princ "\nSCASE 已加载：输入 SCASE 进行句首大写转换。")
(princ)
