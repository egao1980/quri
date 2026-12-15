(in-package :cl-user)
(defpackage quri.error
  (:use :cl)
  (:export :uri-error

           :uri-malformed-string
           :uri-invalid-port
           :uri-invalid-host
           :uri-invalid-host-host
           :uri-invalid-host-codes

           :url-decoding-error

           :uri-malformed-urlencoded-string))
(in-package :quri.error)

(define-condition uri-error (error) ())

(define-condition uri-malformed-string (uri-error)
  ((data :initarg :data)
   (position :initarg :position))
  (:report (lambda (condition stream)
             (with-slots (data position) condition
               (format stream "URI ~S contains an illegal character ~S at position ~S."
                       data (aref data position) position)))))
(define-condition uri-invalid-port (uri-malformed-string)
  ()
  (:report (lambda (condition stream)
             (with-slots (data position) condition
               (format stream "URI ~S contains an illegal character ~S at position ~S."
                       data (aref data position) position)))))

(define-condition uri-invalid-host (uri-error)
  ((data :initarg :data)
   (host :initarg :host :reader uri-invalid-host-host)
   (codes :initarg :codes :initform nil :reader uri-invalid-host-codes))
  (:report (lambda (condition stream)
             (with-slots (data host codes) condition
               (format stream "URI ~S has an invalid host ~S: ~{~A~^, ~}."
                       data host codes))))
  (:documentation "The host fails WHATWG URL \"domain to ASCII\".  CODES are
UTS #46 status codes from CL-IDNA:IDNA-ERROR-CODES, or :EMPTY-HOST or
:FORBIDDEN-DOMAIN-CODE-POINT.  Restarts: CONTINUE keeps the computed host,
USE-VALUE supplies one."))

(define-condition url-decoding-error (uri-error) ())

(define-condition uri-malformed-urlencoded-string (uri-error) ())
