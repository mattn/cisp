; Tail-call env reuse with closure capture, >4 params, and 1+/1- fast path
(setq fns nil)
(defun make-fns (n)
  (if (<= n 0)
      nil
      (progn
        (setq fns (cons (lambda () n) fns))
        (make-fns (1- n)))))
(make-fns 5)
(println (list (funcall (car fns))
               (funcall (car (cdr fns)))
               (funcall (car (cdr (cdr fns))))
               (funcall (car (cdr (cdr (cdr fns)))))
               (funcall (car (cdr (cdr (cdr (cdr fns))))))))

(defun pass-closure (n f)
  (if (<= n 0)
      (funcall f)
      (pass-closure (1- n) (if (= n 3) (lambda () n) f))))
(println (pass-closure 5 nil))

(defun mut-arg (x y)
  (if (<= x 0)
      y
      (mut-arg (progn (setq x (1- x)) x) (+ y x))))
(println (mut-arg 5 0))

(defun six (a b c d e f)
  (if (<= a 0)
      (+ b (+ c (+ d (+ e f))))
      (six (1- a) (1+ b) (1+ c) (1+ d) (1+ e) (1+ f))))
(println (six 100 1 2 3 4 5))

(defun finish (x) (+ x 100))
(defun nested-let (n)
  (let ((a (* n 2)))
    (let ((b (+ a 1)))
      (if (<= n 0)
          (finish b)
          (nested-let (1- n))))))
(println (nested-let 20))

(println (flet ((1- (x) (+ x 10)) (1+ (x) (- x 10)))
           (list (1- 5) (1+ 5))))
(println (list (1- 5) (1+ 5)))
(println (list (1+ 1.5) (1- 1.5) (1+ 100000) (1- 100000) (1- -100000)))
(println (list (if nil 1) (if t 42) (if (<= 2 1) (1+ 10) (1- 10))))
