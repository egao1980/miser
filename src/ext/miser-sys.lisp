(defpackage #:miser-sys
  (:use)
  (:export
   #:*command-line*
   #:program-arguments
   #:getenv
   #:environment
   #:get-time-of-day
   #:getpid
   #:os-random-bytes
   #:fill-random-bytes
   #:make-fd-stream
   #:fd-stream-fd
   #:open-temporary-file
   #:executable-pathname
   #:current-directory
   #:native-namestring
   #:parse-native-namestring
   #:delete-directory
   #:replace-file
   #:run-program
   #:process
   #:processp
   #:process-pid
   #:process-status
   #:process-exit-code
   #:process-wait
   #:process-alive-p
   #:process-kill
   #:process-input
   #:process-output
   #:process-error
   #:process-close
   #:program-not-found
   #:host-call
   #:host-call-error
   #:host-call-error-name
   #:exit
   #:*init-hooks*
   #:*exit-hooks*
   #:interactive-interrupt
   #:control-stack-exhausted)
  (:documentation
   "Miser's interface to the operating system: the command line and the
program's arguments, environment variables, the process and its current
directory, native file names, deleting directories, running other programs,
calling the host of a VM in a web worker, cryptographic random bytes, exiting,
the hooks of starting and exiting, and the conditions of an interrupt and of
exhausting the control stack."))
