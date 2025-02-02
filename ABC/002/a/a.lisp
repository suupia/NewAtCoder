(defun solve (a b) 
    (let ((ab (* a b))) 
        (if (evenp (mod ab 2)) 
            "Even" 
            "Odd"))) 

(defun main () 
    (let ((x (read)) 
          (y (read))) 
        (format t "~a~%" (solve a b))))

(main)