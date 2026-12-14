(define-library (srfi 18 test)
  (export run-tests)
  (import (chibi) (srfi 18) (srfi 39) (chibi test))
  (begin
    (define (run-tests)
      (test-begin "srfi-18: threads")

      (test "no threads" 'ok (begin 'ok))

      (test "unstarted thread" 'ok
        (let ((t (make-thread (lambda () (error "oops"))))) 'ok))

      (test "ignored thread terminates" 'ok
        (let ((t (make-thread (lambda () 'oops)))) (thread-start! t) 'ok))

      (test "ignored thread hangs" 'ok
        (let ((t (make-thread (lambda () (let lp () (lp))))))
          (thread-start! t)
          'ok))

      (test "joined thread terminates" 'ok
        (let ((t (make-thread (lambda () 'oops))))
          (thread-start! t)
          (thread-join! t)
          'ok))

      (test "joined thread hangs, timeout" 'timeout
        (let ((t (make-thread (lambda () (let lp () (lp))))))
          (thread-start! t)
          (thread-join! t 0.1 'timeout)))

      (let ((p (make-parameter 'default))
            (q (make-parameter 'default)))

        (test "thread inherits creation-time parameter" 'creation
          (let ((t (parameterize ((p 'creation))
                     (make-thread (lambda () (p))))))
            (thread-start! t)
            (thread-join! t)))

        (test "thread inherits creator rather than starter parameter" 'creation
          (let ((t (parameterize ((p 'creation))
                     (make-thread (lambda () (p))))))
            (parameterize ((p 'starter))
              (thread-start! t)
              (thread-join! t))))

        (test "thread preserves nested parameter precedence" '(inner other)
          (let ((t (parameterize ((p 'outer) (q 'other))
                     (parameterize ((p 'inner))
                       (make-thread (lambda () (list (p) (q))))))))
            (thread-start! t)
            (thread-join! t)))

        (test "thread restores inherited parameter after parameterize"
            '(creation child creation)
          (let ((t (parameterize ((p 'creation))
                     (make-thread
                      (lambda ()
                        (list (p)
                              (parameterize ((p 'child)) (p))
                              (p)))))))
            (thread-start! t)
            (thread-join! t)))

        (test "grandchild inherits parameter" 'creation
          (let ((t (parameterize ((p 'creation))
                     (make-thread
                      (lambda ()
                        (thread-join!
                         (thread-start!
                          (make-thread (lambda () (p))))))))))
            (thread-start! t)
            (thread-join! t)))

        (test "parent parameter remains unchanged" 'default (p)))

      (test "thread inherits current ports" '(#t #t #t)
        (let* ((in (open-input-string ""))
               (out (open-output-string))
               (err (open-output-string))
               (t (parameterize ((current-input-port in)
                                 (current-output-port out)
                                 (current-error-port err))
                    (make-thread
                     (lambda ()
                       (list (eq? (current-input-port) in)
                             (eq? (current-output-port) out)
                             (eq? (current-error-port) err)))))))
          (thread-start! t)
          (thread-join! t)))

      (test "thread inheritance does not rerun parameter converter" '(42 2)
        (let* ((count 0)
               (p (make-parameter 0
                    (lambda (value)
                      (set! count (+ count 1))
                      value)))
               (t (parameterize ((p 42))
                    (make-thread (lambda () (p))))))
          (thread-start! t)
          (let ((value (thread-join! t)))
            (list value count))))

      (test "thread does not inherit exception handler" #f
        (let* ((handler (lambda (e) 'unexpected))
               (t (with-exception-handler handler
                    (lambda ()
                      (make-thread
                       (lambda ()
                         (eq? (current-exception-handler) handler)))))))
          (thread-start! t)
          (thread-join! t)))

      (test "basic mutex" 'ok
        (let ((m (make-mutex)))
          (and (mutex? m) 'ok)))

      (test "mutex unlock" 'ok
        (let ((m (make-mutex)))
          (and (mutex-unlock! m) 'ok)))

      (test "mutex lock/unlock" 'ok
        (let ((m (make-mutex)))
          (and (mutex-lock! m)
               (mutex-unlock! m)
               'ok)))

      (test "mutex lock/lock" 'timeout
        (let ((m (make-mutex)))
          (and (mutex-lock! m)
               (if (mutex-lock! m 0.1) 'fail 'timeout))))

      (test "mutex lock timeout" 'timeout
        (let* ((m (make-mutex))
               (t (make-thread (lambda () (mutex-lock! m)))))
          (thread-start! t)
          (thread-yield!)
          (if (mutex-lock! m 0.1) 'fail 'timeout)))

      (test "mutex lock/unlock/lock/lock" 'timeout
        (let* ((m (make-mutex))
               (t (make-thread (lambda () (mutex-unlock! m)))))
          (mutex-lock! m)
          (thread-start! t)
          (if (mutex-lock! m 0.1)
              (if (mutex-lock! m 0.1) 'fail-second 'timeout)
              'bad-timeout)))

      (test "thread-join! end result" 5
        (let* ((th (make-thread (lambda () (+ 3 2)))))
          (thread-start! th)
          (thread-join! th)))

      (test-error "thread-join! exception"
                  (let* ((th (make-thread
                              (lambda ()
                                (parameterize ((current-error-port (open-output-string)))
                                  (+ 3 "2"))))))
                    (thread-start! th)
                    (thread-join! th)))

      (test-assert "make-condition-variable"
        (condition-variable? (make-condition-variable)))

      (test "condition-variable signal" 'ok
        (let* ((mutex (make-mutex))
               (cndvar (make-condition-variable))
               (th (make-thread
                    (lambda ()
                      (if (mutex-unlock! mutex cndvar 0.1) 'ok 'timeout1)))))
          (thread-start! th)
          (thread-yield!)
          (condition-variable-signal! cndvar)
          (thread-join! th 0.1 'timeout2)))

      (test "condition-variable broadcast" '(ok1 ok2)
        (let* ((mutex (make-mutex))
               (cndvar (make-condition-variable))
               (th1 (make-thread
                     (lambda ()
                       (mutex-lock! mutex)
                       (if (mutex-unlock! mutex cndvar 1.0) 'ok1 'timeout1))))
               (th2 (make-thread
                     (lambda ()
                       (mutex-lock! mutex)
                       (if (mutex-unlock! mutex cndvar 1.0) 'ok2 'timeout2)))))
          (thread-start! th1)
          (thread-start! th2)
          (thread-yield!)
          (mutex-lock! mutex)
          (condition-variable-broadcast! cndvar)
          (mutex-unlock! mutex)
          (list (thread-join! th1 0.1 'timeout3)
                (thread-join! th2 0.1 'timeout4))))

      (test-end))))
