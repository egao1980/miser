(defpackage #:miser-internal/pathnames/files
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/early-macros #:parse-body)
  (:import-from #:miser-internal/streams/streams #:make-fd-stream)
  (:import-from #:miser-internal/streams/fd #:element-format)
  (:import-from #:miser-internal/streams/external-formats #:parse-external-format)
  (:import-from #:miser-internal/pathnames/pathnames
                #:parse-native-namestring #:native-namestring #:wild-component-p)
  (:import-from #:miser-internal/pathnames/wild #:component-match-p)
  (:import-from #:miser-ext #:simple-file-error #:finalize #:cancel-finalization)
  (:import-from #:miser-sys #:open-temporary-file #:delete-directory #:replace-file)
  (:export #:*supersede-in-place*)
  (:documentation
   "Files (chapter 20 of the standard) and OPEN, on the system interface.

A pathname names a file by its native namestring once it is merged with
*DEFAULT-PATHNAME-DEFAULTS*, which is the current directory when Miser starts,
and translated if it is logical. The system's errors are reported as
FILE-ERRORs with the system's description. A file stream that is not closed
is closed when it is collected, without writing its buffered output."))

(in-package #:miser-internal/pathnames/files)

(defun %file-error (pathname control &rest arguments)
  (error 'simple-file-error :pathname pathname :format-control control
                            :format-arguments arguments))

(defun %check (result pathname operation)
  "Return RESULT, unless it is the error code of a failed OPERATION on PATHNAME."
  (when (and (integerp result) (< result 0))
    (%file-error pathname "Can't ~A ~A: ~A" operation (namestring pathname)
                 (%primitive 'os-error-message result)))
  result)

(defun %physical (pathspec)
  "Return the physical pathname of PATHSPEC merged with *DEFAULT-PATHNAME-DEFAULTS*."
  (translate-logical-pathname (merge-pathnames pathspec)))

(defun %native-name (pathname)
  "Return the native namestring of the physical PATHNAME, which names a directory
without a final separator unless it is a root, or . if it is empty."
  (let ((name (native-namestring pathname :as-file t)))
    (cond ((= (length name) 0) ".")
          (t name))))

(defun %native (pathspec)
  "Return the native namestring of the file or directory PATHSPEC names, which
must not be wild, its physical pathname, and PATHSPEC merged with
*DEFAULT-PATHNAME-DEFAULTS*."
  (let* ((merged (merge-pathnames pathspec))
         (pathname (translate-logical-pathname merged)))
    (when (wild-pathname-p pathname)
      (%file-error pathname "~A is wild." (namestring pathname)))
    (values (%native-name pathname) pathname merged)))

(defun %as-directory (name)
  "Return the pathname of the directory whose native namestring is NAME."
  (parse-native-namestring name nil *default-pathname-defaults* :as-directory t))

(defun %stat (name pathname)
  "Return #(kind size write-date) for the file NAME, or NIL if there is none."
  (%check (%primitive 'os-stat name) pathname "find"))

(defun %directory-exists-p (name)
  "True if NAME can be found and names a directory."
  (let ((stat (%primitive 'os-stat name)))
    (and (vectorp stat) (= (svref stat 0) 1))))

;;;; Opening files

(defconstant +open-input+ #.(miser-internal/layout:constant-value 'miser-internal/layout::open-input))
(defconstant +open-output+ #.(miser-internal/layout:constant-value 'miser-internal/layout::open-output))
(defconstant +open-create+ #.(miser-internal/layout:constant-value 'miser-internal/layout::open-create))
(defconstant +open-truncate+ #.(miser-internal/layout:constant-value 'miser-internal/layout::open-truncate))
(defconstant +open-exclusive+ #.(miser-internal/layout:constant-value 'miser-internal/layout::open-exclusive))
(defconstant +open-nil-if-missing+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::open-nil-if-missing))
(defconstant +open-nil-if-exists+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::open-nil-if-exists))

(defun %open-flags (direction if-exists if-does-not-exist)
  "Check the arguments of OPEN, and return the OS-OPEN flags of the DIRECTION
they give."
  (unless (member if-does-not-exist '(:error :create nil))
    (error 'type-error :datum if-does-not-exist :expected-type '(member :error :create nil)))
  (unless (member if-exists '(:error :new-version :rename :rename-and-delete :overwrite :append
                              :supersede nil))
    (error 'type-error :datum if-exists
                       :expected-type '(member :error :new-version :rename :rename-and-delete
                                        :overwrite :append :supersede nil)))
  (case direction
    ((:input :probe) +open-input+)
    ((:output) +open-output+)
    ((:io) (logior +open-input+ +open-output+))
    (otherwise (error 'type-error :datum direction
                                  :expected-type '(member :input :output :io :probe)))))

(defun %finish (action name other pathname abort)
  "Finish the output to the file NAME that OPEN began as ACTION, NIL,
:CREATE, :RENAME, :RENAME-AND-DELETE, or :SUPERSEDE, when its stream is
closed, aborted if ABORT is true. OTHER is the native name of the backup of
the file for :RENAME and :RENAME-AND-DELETE, and of the new file that
replaces it for :SUPERSEDE."
  (case action
    ((:create)
     (when abort
       (%primitive 'os-delete-file name)))
    ((:rename :rename-and-delete)
     (cond (abort (%primitive 'os-rename-file other name))
           ((eq action ':rename-and-delete)
            (%check (%primitive 'os-delete-file other)
                    (parse-native-namestring other) "delete"))))
    ((:supersede)
     (let ((result (cond (abort 0)
                         (t (%primitive 'os-replace-file other name)))))
       (when (or abort (and (< result 0) (%primitive 'os-stat name)))
         (%primitive 'os-delete-file other))
       (%check result pathname "replace")))))

(defun %open-replacement (name flags)
  "Open a new file with the OS-OPEN FLAGS in the directory of the existing file
NAME, to replace that file. Return its descriptor, the native truename of
NAME, and the native name of the new file; or NIL if it cannot be made."
  (let ((target (%primitive 'os-truename name)))
    (when (stringp target)
      (dotimes (i 100)
        (let* ((other (if (zerop i)
                          (concatenate 'string target ".new")
                          (format nil "~A.new~D" target i)))
               (fd (%primitive 'os-open other (logior flags +open-create+ +open-exclusive+
                                                      +open-nil-if-exists+))))
          (cond ((null fd))
                ((< fd 0) (return nil))
                (t (return (values fd target other)))))))))

(defvar *supersede-in-place* nil
  "When true, OPEN with :IF-EXISTS :SUPERSEDE or :NEW-VERSION truncates an
existing file in place instead of staging a replacement file to rename on CLOSE.")

(defun %open-existing (name pathname flags if-exists kind)
  "Open the existing file NAME, of the OS-STAT KIND, for output with the
OS-OPEN FLAGS as IF-EXISTS says. Return the descriptor, or an error code, and
the action, the native name of the file, and the other name that %FINISH
takes."
  (case if-exists
    ((:rename :rename-and-delete)
     (let ((backup (concatenate 'string name ".bak")))
       (%check (%primitive 'os-rename-file name backup) pathname "rename")
       (let ((fd (%primitive 'os-open name (logior flags +open-create+ +open-truncate+))))
         (when (< fd 0)
           (%primitive 'os-rename-file backup name))
         (values fd if-exists name backup))))
    ((:supersede :new-version)
     (multiple-value-bind (fd target other)
         (when (and (not *supersede-in-place*) (eql kind 0))
           ;; Only a file that could be written is superseded.
           (%primitive 'os-close (%check (%primitive 'os-open name +open-output+) pathname "open"))
           (%open-replacement name flags))
       (cond (fd (values fd ':supersede target other))
             (t (values (%primitive 'os-open name (logior flags +open-truncate+)) nil name nil)))))
    (otherwise
     (let ((fd (%primitive 'os-open name flags)))
       ;; Output to an appended file starts at its end, but can move.
       (when (and (eq if-exists ':append) (>= fd 0))
         (%primitive 'os-seek fd 0 2))
       (values fd nil name nil)))))

(defun %open-stream (fd direction element-type external-format pathname finish &optional close-action)
  "Give the stream ownership of FD. Call FINISH, if any, with the abort
flag on close or with T if making the stream fails."
  (let ((stream nil))
    (unwind-protect
         (let ((new (make-fd-stream
                     fd :direction direction :element-type element-type
                        :pathname pathname :external-format external-format
                        :close-action close-action
                        :cleanup (lambda (stream abort)
                                   (cancel-finalization stream)
                                   (when finish (funcall finish abort))))))
           (finalize new (lambda () (%primitive 'os-close fd)) :dont-save t)
           (setq stream new))
      (unless stream
        (%primitive 'os-close fd)
        (when finish (funcall finish t))))))

(defun %check-open-formats (element-type external-format)
  "Check both formats before opening the file and return the element type
with :DEFAULT resolved to CHARACTER."
  (parse-external-format external-format)
  (when (eq element-type ':default)
    (setq element-type 'character))
  (element-format element-type)
  element-type)

(defun open-temporary-file (&key (element-type 'character) (external-format ':default))
  "Return a seekable file stream open for input and output, with no Lisp
pathname. ELEMENT-TYPE and EXTERNAL-FORMAT are as for OPEN, defaulting to
CHARACTER and :DEFAULT. On POSIX, use TMPDIR or /tmp; on Windows, use the
system's temporary directory search order. The system reclaims the file
when the last open handle and mapping are gone."
  (setq element-type (%check-open-formats element-type external-format))
  (let ((fd (%primitive 'os-open-temporary-file)))
    (when (< fd 0)
      (%file-error nil "Can't open a temporary file: ~A" (%primitive 'os-error-message fd)))
    (%open-stream fd ':io element-type external-format nil nil)))

(defun open (filespec &key (direction ':input) (element-type 'character)
                        (if-exists nil if-exists-p) (if-does-not-exist nil if-does-not-exist-p)
                        (external-format ':default))
  "Open the file FILESPEC names, and return a stream to it, or NIL if
IF-EXISTS or IF-DOES-NOT-EXIST is NIL and applies. The stream's pathname is
FILESPEC merged with *DEFAULT-PATHNAME-DEFAULTS*, logical if FILESPEC is. An
ELEMENT-TYPE of :DEFAULT means CHARACTER. Output that supersedes an existing
file goes to a new file, which replaces it, with its permissions, when the
stream is closed, unless the stream is aborted; for a file that is not a
regular file, or where no new file can be made beside it, the existing file
is emptied instead."
  (setq element-type (%check-open-formats element-type external-format))
  (multiple-value-bind (name pathname merged) (%native filespec)
    (let* ((output (member direction '(:output :io)))
           (if-exists (cond (if-exists-p if-exists) (t ':new-version)))
           (if-does-not-exist
             (cond (if-does-not-exist-p if-does-not-exist)
                   ((eq direction ':probe) nil)
                   ((or (eq direction ':input) (member if-exists '(:overwrite :append))) ':error)
                   (t ':create)))
           (flags (%open-flags direction if-exists if-does-not-exist))
           (stat (and output (%stat name pathname))))
      (multiple-value-bind (fd action name other)
          (cond ((not output)
                 (values (%primitive 'os-open name
                                     (logior flags (case if-does-not-exist
                                                     ((:create) +open-create+)
                                                     ((nil) +open-nil-if-missing+)
                                                     (otherwise 0))))
                         nil name nil))
                (stat
                 (case if-exists
                   ((:error) (%file-error pathname "The file ~A already exists." name))
                   ((nil) (return-from open nil))
                   (otherwise (%open-existing name pathname flags if-exists (svref stat 0)))))
                (t
                 (case if-does-not-exist
                   ((nil) (return-from open nil))
                   ((:error) (values (%primitive 'os-open name flags) nil name nil))
                   (otherwise
                    (values (%primitive 'os-open name
                                        (logior flags +open-create+
                                                (case if-exists
                                                  ((:error) +open-exclusive+)
                                                  ((nil) (logior +open-exclusive+
                                                                 +open-nil-if-exists+))
                                                  (otherwise 0))))
                            ':create name nil)))))
        (%check fd pathname "open")
        (cond ((null fd) nil)
              ((eq direction ':probe)
               (%primitive 'os-close fd)
               (let ((stream (make-fd-stream nil :pathname merged)))
                 (close stream)
                 stream))
              (t (%open-stream fd direction element-type external-format merged
                               (when action
                                 (lambda (abort) (%finish action name other pathname abort)))
                               (and (member action '(:supersede :rename-and-delete)) t))))))))

(defmacro with-open-file ((stream filespec &rest options) &body body)
  "Evaluate BODY with STREAM bound to the stream that OPEN returns for FILESPEC
and OPTIONS, and close the stream afterward, aborting it if BODY exits
abnormally."
  (multiple-value-bind (declarations forms) (parse-body body)
    (let ((abort (gensym "ABORT")))
      `(let ((,stream (open ,filespec ,@options))
             (,abort t))
         ,@declarations
         (unwind-protect
              (multiple-value-prog1 (progn ,@forms)
                (setq ,abort nil))
           (when ,stream
             (close ,stream :abort ,abort)))))))

;;;; Files

(defun probe-file (pathspec)
  "Return the truename of the file or directory PATHSPEC names, or NIL if there
is none."
  (multiple-value-bind (name pathname) (%native pathspec)
    (let ((stat (%stat name pathname)))
      (and stat
           (let ((truename (%check (%primitive 'os-truename name) pathname "find")))
             (cond ((= (svref stat 0) 1) (%as-directory truename))
                   (t (parse-native-namestring truename))))))))

(defun truename (filespec)
  "Return the truename of the file or directory FILESPEC names, which must exist."
  (or (probe-file filespec)
      (let ((pathname (%physical filespec)))
        (%file-error pathname "The file ~A does not exist." (namestring pathname)))))

(defun delete-file (filespec)
  "Delete the file FILESPEC names, and return T."
  (multiple-value-bind (name pathname) (%native filespec)
    (%check (%primitive 'os-delete-file name) pathname "delete")
    t))

(defun rename-file (filespec new-name)
  "Rename the file FILESPEC names to NEW-NAME, merged with FILESPEC, and return
the new name, the old truename, and the new truename."
  (let* ((old (truename filespec))
         (new (merge-pathnames new-name filespec)))
    (multiple-value-bind (name pathname) (%native new)
      (%check (%primitive 'os-rename-file (%native-name old) name) old "rename")
      (values new old (truename pathname)))))

(defun file-write-date (pathspec)
  "Return the universal time when the file PATHSPEC names was last written, or
NIL if it does not exist."
  (multiple-value-bind (name pathname) (%native pathspec)
    (let ((stat (%stat name pathname)))
      (and stat (svref stat 2)))))

(defun file-author (pathspec)
  "Return the author of the file PATHSPEC names, which is not known: NIL."
  (truename pathspec)
  nil)

(defun %ensure-directory (name pathname)
  "Return true if this call created the directory NAME."
  (let ((stat (%stat name pathname)))
    (when stat
      (unless (= (svref stat 0) 1)
        (%file-error pathname "~A is not a directory." name))
      (return-from %ensure-directory nil)))
  (let ((result (%primitive 'os-make-directory name)))
    (cond ((zerop result) t)
          ;; Another caller may have made it since %STAT. Keep the creation
          ;; error if we can't confirm that the directory now exists.
          ((%directory-exists-p name) nil)
          (t (%check result pathname "make the directory")))))

(defun ensure-directories-exist (pathspec &key verbose)
  "Make the directories of PATHSPEC that do not exist, and return PATHSPEC and
true if this call made any."
  (let* ((pathname (%physical pathspec))
         (directory (pathname-directory pathname))
         (created nil))
    (when (wild-pathname-p pathname ':directory)
      (%file-error pathname "~A is wild." (namestring pathname)))
    ;; A UNC directory starts with a server, which is not a directory.
    (do ((count (cond ((eq (pathname-device pathname) ':unc) 3) (t 2)) (+ count 1)))
        ((> count (length directory)))
      (let* ((prefix (make-pathname :directory (subseq directory 0 count) :name nil :type nil
                                    :version nil :defaults pathname))
             (name (%native-name prefix)))
        (when (%ensure-directory name prefix)
          (when verbose
            (format *standard-output* "~&Created directory ~A~%" name))
          (setq created t))))
    (values pathspec created)))

(defun delete-directory (pathspec &key recursive)
  "Delete the directory PATHSPEC names, which must be empty unless RECURSIVE is
true, and return T. With RECURSIVE, everything in the directory is deleted
first; a symbolic link in it, or on Windows a junction, is deleted itself,
never what it points to, and the directory itself must not be a link."
  (let* ((pathname (%physical pathspec))
         (directory (cond ((or (pathname-name pathname) (pathname-type pathname))
                           (%as-directory (native-namestring pathname)))
                          (t pathname)))
         (name (%native-name directory)))
    (%check (cond (recursive (%primitive 'os-delete-tree name))
                  (t (%primitive 'os-delete-directory name)))
            directory "delete the directory")
    t))

(defun replace-file (source target &key (if-exists ':supersede))
  "Atomically install the regular file SOURCE at TARGET and return TARGET's
truename, signaling a FILE-ERROR on failure. Never falls back to truncating
TARGET.

IF-EXISTS must be :SUPERSEDE (the default) or :ERROR:
  :SUPERSEDE -- atomically replace TARGET with SOURCE, preserving TARGET's
                mode and owner on POSIX (where permitted) and ACLs and
                attributes on Windows if TARGET exists.
  :ERROR     -- atomically install SOURCE at TARGET only if TARGET does not
                already exist; signal a FILE-ERROR without modifying TARGET or
                SOURCE if TARGET exists."
  (unless (member if-exists '(:supersede :error))
    (error 'type-error :datum if-exists :expected-type '(member :supersede :error)))
  (multiple-value-bind (src-name src-path) (%native source)
    (declare (ignore src-path))
    (multiple-value-bind (dst-name dst-path) (%native target)
      (case if-exists
        ((:supersede)
         (%check (%primitive 'os-replace-file src-name dst-name) dst-path "replace"))
        ((:error)
         (%check (%primitive 'os-install-file src-name dst-name) dst-path "install")))
      (truename dst-path))))

;;;; Listing directories

(defun %subdirectory (directory name)
  "Return the pathname of the subdirectory NAME, or :UP, of the directory
pathname DIRECTORY."
  (make-pathname :directory (append (pathname-directory directory) (list name))
                 :name nil :type nil :version nil :defaults directory))

(defun %entries (directory)
  "Return the names of the files and directories in the directory pathname
DIRECTORY, other than . and .., as a list."
  (let ((names (%primitive 'os-list-directory (%native-name directory))))
    (cond ((vectorp names) (coerce names 'list))
          (t '()))))

(defun %subdirectories (directory wild)
  "Return the pathnames of the directories in the directory pathname DIRECTORY
whose names match the component WILD."
  (let ((result '()))
    (dolist (name (%entries directory) (nreverse result))
      (when (component-match-p wild name)
        (let ((subdirectory (%subdirectory directory name)))
          (when (%directory-exists-p (%native-name subdirectory))
            (push subdirectory result)))))))

(defun %inferiors (directory)
  "Return the directory pathname DIRECTORY and those of all the directories below
it."
  (cons directory (mapcan '%inferiors (%subdirectories directory ':wild))))

(defun %matching-directories (pattern)
  "Return the pathnames of the directories that the directory of the physical
pathname PATTERN matches."
  (let ((candidates (list (make-pathname :directory (list (first (pathname-directory pattern)))
                                         :name nil :type nil :version nil :defaults pattern))))
    (dolist (component (rest (pathname-directory pattern)) candidates)
      (setq candidates
            (cond ((eq component ':wild-inferiors) (mapcan '%inferiors candidates))
                  ((or (eq component ':wild) (consp component))
                   (mapcan (lambda (directory) (%subdirectories directory component))
                           candidates))
                  (t (mapcar (lambda (directory) (%subdirectory directory component))
                             candidates)))))))

(defun %file-match-p (wild component)
  "True if the name or type COMPONENT of a file matches WILD, where a missing
WILD matches only a missing component."
  (cond ((null wild) (null component))
        (t (component-match-p wild component))))

(defun %check-walk (pattern)
  "Signal a FILE-ERROR unless every :BACK or :UP of the directory of the pattern
PATTERN goes back over a component that is not wild, and not above the root:
DIRECTORY finds directories only by walking down."
  (let ((absolute (eq (first (pathname-directory pattern)) ':absolute))
        (depth 0)
        (wild nil))
    (dolist (component (rest (pathname-directory pattern)))
      (cond ((member component '(:back :up))
             (when (or wild (and absolute (= depth 0)))
               (%file-error pattern "Can't list ~A: ~S goes back over ~A."
                            (namestring pattern) component (if wild "a wild directory" "the root")))
             (setq depth (- depth 1)))
            (t (when (wild-component-p component)
                 (setq wild t))
               (setq depth (+ depth 1)))))))

(defun %existing (pathname resolve-symlinks)
  "Return the truename of the file or directory PATHNAME if RESOLVE-SYMLINKS, or
else PATHNAME merged with *DEFAULT-PATHNAME-DEFAULTS*, in the form of a
directory if it names one; or NIL if it names neither."
  (cond (resolve-symlinks (probe-file pathname))
        (t (let* ((pathname (merge-pathnames pathname))
                  (name (%native-name pathname))
                  (stat (%primitive 'os-stat name)))
             (cond ((not (vectorp stat)) nil)
                   ((and (= (svref stat 0) 1)
                         (or (pathname-name pathname) (pathname-type pathname)))
                    (%as-directory name))
                   (t pathname))))))

(defun directory (pathspec &key (resolve-symlinks t))
  "Return a list of the files and directories that match PATHSPEC, merged with
*DEFAULT-PATHNAME-DEFAULTS*, a directory in the form of a directory: their
truenames, or if RESOLVE-SYMLINKS is NIL, their pathnames as they were found,
without resolving symbolic links."
  (let ((pattern (%physical pathspec))
        (results '()))
    (%check-walk pattern)
    (dolist (directory (%matching-directories pattern) (nreverse results))
      (cond ((and (null (pathname-name pattern)) (null (pathname-type pattern)))
             (let ((found (%existing directory resolve-symlinks)))
               (when found
                 (push found results))))
            (t (dolist (entry (%entries directory))
                 (let ((file (parse-native-namestring entry)))
                   (when (and (%file-match-p (pathname-name pattern) (pathname-name file))
                              (%file-match-p (pathname-type pattern) (pathname-type file)))
                     (let ((found (%existing (merge-pathnames file directory) resolve-symlinks)))
                       (when found
                         (push found results)))))))))))
