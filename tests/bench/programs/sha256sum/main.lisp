(defpackage #:miser-bench/sha256sum
  (:use #:cl)
  (:export #:main))

(in-package #:miser-bench/sha256sum)

(defun main ()
  "Print the SHA-256 digest of each file named on the command line."
  (let ((files (uiop:command-line-arguments)))
    (when (null files)
      (format *error-output* "Usage: sha256sum FILE...~%")
      (return-from main 2))
    (dolist (file files)
      (with-open-file (in file :element-type '(unsigned-byte 8))
        (format t "~A  ~A~%"
                (ironclad:byte-array-to-hex-string (ironclad:digest-stream ':sha256 in))
                file)))
    0))
