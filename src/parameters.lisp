(defpackage :openbookstore.parameters
  (:use :cl)
  (:export :+date-y-m-d+))

(in-package :openbookstore.parameters)

(defparameter +date-y-m-d+ '(:year "-" (:month 2) "-" (:day 2)))
