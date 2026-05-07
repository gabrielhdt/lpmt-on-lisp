(defpackage :lambdacl-church
  (:use :cl :utilities :kernel :commands :5am))

(in-package :lambdacl-church)

;; TODO add scoped terms to some context rather than saving preterms

(setf *signature* nil)

(defsym! tru (:-> t (:-> f t)))
(defsym! fls (:-> t (:-> f f)))
(defsym! cand (:-> b (:-> c (b c fls))))

(test cand
  (is (convertible-p *signature* cand (:-> b (:-> c (b c fls)))))
  (is (convertible-p *signature* (cand tru tru) tru))
  (is (convertible-p *signature* (cand tru fls) fls))
  (is (convertible-p *signature* (cand tru fls) (cand fls tru)))
  (is (not (convertible-p *signature* tru fls))))

(defsym! c0 (:-> s (:-> z z)))
(defsym! c1 (:-> s (:-> z (s z))))
(defsym! scc (:-> n (:-> s (:-> z (s (n s z))))))
(defsym! plus (:-> m (:-> n (:-> s (:-> z (m s (n s z)))))))

(test plus
  (is (convertible-p *signature* (plus c1 c0) c1)))
