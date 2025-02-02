(defun solve (a b)
  (if (evenp (* a b))
      "Even"
      "Odd"))

(defun main () 
  (let ((a (read)) 
        (b (read))) 
    (format t "~a~%" (solve a b))))

(main)