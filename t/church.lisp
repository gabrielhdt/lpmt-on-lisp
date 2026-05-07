(defpackage :lambdacl-church
  (:use :cl :kernel :commands :5am))

(in-package :lambdacl-church)

;; TODO add scoped terms to some context rather than saving preterms

(defvar tru '(:-> t (:-> f t)))
(defvar fls '(:-> t (:-> f f)))
(defvar cand `(:-> b (:-> c (b c ,fls))))

(test cand
  (is (are-convertible `(,cand ,tru ,tru) tru))
  (is (are-convertible `(,cand ,tru ,fls) fls))
  (is (are-convertible `(,cand ,tru ,fls) `(,cand ,fls ,tru)))
  (is (not (are-convertible tru fls))))

(defvar c0 '(:-> s (:-> z z)))
(defvar c1 '(:-> s (:-> z (s z))))
(defvar scc '(:-> n (:-> s (:-> z (s (n s z))))))
(defvar plus '(:-> m (:-> n (:-> s (:-> z (m s (n s z)))))))

(test plus
  (is (equalp (snf (scope `(,plus ,c1 ,c0)))
              (scope c1))))
