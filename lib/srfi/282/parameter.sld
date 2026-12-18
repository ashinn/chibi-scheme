(define-library (srfi 282 parameter)
  (export parameter?)
  (import (scheme base)
          (only (chibi ast) opcode? opcode-class))
  (begin
    (define (parameter? obj)
      (and (opcode? obj)
           (= (opcode-class current-output-port)
              (opcode-class obj))))))
