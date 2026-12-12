(in-package #:lithoclast)

(define-condition invalid-record (error) ()
  (:documentation "A malformed or mismatched feature record or model file.")
  (:report "Check the file format, depth, tokenizer and order of examples."))

(define-condition invalid-operation (error) ()
  (:documentation "The operation is empty or the prompt exceeds 128 tokens.")
  (:report "Supply a nonempty operation that fits in one prompt block."))

(define-condition invalid-request (error) ()
  (:documentation "The request is malformed or exceeds 4,096 characters.")
  (:report "Supply one operation and an optional context per line."))
