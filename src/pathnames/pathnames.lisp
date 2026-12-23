(defpackage #:miser-internal/pathnames/pathnames
  (:use #:cl)
  (:import-from #:miser-internal/streams/streams #:file-stream-pathname)
  (:import-from #:miser-ext #:simple-file-error)
  (:import-from #:miser-sys #:parse-native-namestring #:native-namestring)
  (:export
   #:%pathname-host
   #:%pathname-device
   #:%pathname-directory
   #:%pathname-name
   #:%pathname-type
   #:%pathname-version
   #:make-pathname-from-components
   #:logical-host-entry
   #:*logical-hosts*
   #:flip-case
   #:windows-syntax-p
   #:wild-component-p
   #:parse-native-namestring
   #:native-namestring)
  (:documentation
   "Pathnames (chapter 19 of the standard): their components, parsing and
printing namestrings, MAKE-PATHNAME, and MERGE-PATHNAMES.

A physical pathname's host is :UNSPECIFIC. Its namestrings have the syntax
of Windows if :WIN32 is on *FEATURES*, as REINITIALIZE decides when Miser
starts, and of POSIX otherwise. In both, / separates directories; on
Windows, \\ does too, a namestring may start with a drive letter and a
colon, which become the device, and a UNC name, \\\\server\\share\\, has the
device :UNC and starts its absolute directory with the server and share. A
directory is a list that starts with :ABSOLUTE or :RELATIVE, in which ..
is :UP, * is :WILD, and ** is :WILD-INFERIORS. The type is what follows the
last dot of the file name, unless that dot starts it. In a name, type, or
directory, * matches any characters and ? any one character; such a
component is a list of strings and :MULTI-CHAR-WILD and :SINGLE-CHAR-WILD,
or :WILD for * alone. On POSIX, \\ makes the character after it ordinary.
Native namestrings, which PARSE-NATIVE-NAMESTRING and NATIVE-NAMESTRING of
MISER-SYS parse and write, are the system's names for files: they have no
wildcards and no escapes, and on Windows their separator is \\.

A logical pathname's host is the name of a logical host, whose namestrings
are HOST:DIRECTORY;...;NAME.TYPE.VERSION in upper case (CLHS 19.3)."))

(in-package #:miser-internal/pathnames/pathnames)

;;;; Pathnames

;; PATHNAME-KEY-LENGTH relies on VERSION being the last slot.
(defstruct (pathname (:constructor %make-physical-pathname (host device directory name type version))
                     (:predicate pathnamep) (:copier nil) (:conc-name %pathname-)
                     (:print-object %print-pathname))
  host device directory name type version)

(defstruct (logical-pathname (:include pathname) (:predicate nil) (:copier nil)
                             (:constructor %make-logical-pathname
                                 (host device directory name type version))))

(defun %upcase (component)
  (cond ((stringp component) (string-upcase component))
        ((consp component) (mapcar '%upcase component))
        (t component)))

(defun make-pathname-from-components (host device directory name type version)
  "Return a new logical pathname if HOST is the name of a logical host, whose
string components are upper case, or else a new physical pathname."
  (cond ((stringp host)
         (%make-logical-pathname (string-upcase host) ':unspecific (%upcase directory)
                                 (%upcase name) (%upcase type) version))
        (t (%make-physical-pathname host device directory name type version))))

(defun %logical-p (pathname)
  (stringp (%pathname-host pathname)))

(defvar *default-pathname-defaults* (%make-physical-pathname ':unspecific nil nil nil nil nil)
  "The pathname whose components MERGE-PATHNAMES uses by default.")

(defvar *logical-hosts* '()
  "The logical hosts, as lists of a host's name, the translations that defined
it, and those translations parsed (logical.lisp).")

(defun logical-host-entry (host)
  "Return the entry of *LOGICAL-HOSTS* for the logical host named HOST, or NIL."
  (and (stringp host) (assoc host *logical-hosts* :test 'string-equal)))

(defun windows-syntax-p ()
  "True if physical namestrings have the syntax of Windows."
  (and (member ':win32 *features*) t))

(define-condition simple-parse-error (simple-condition parse-error) ())

(define-condition simple-file-error (simple-condition file-error) ()
  (:documentation "A FILE-ERROR described by a format control and arguments."))

(defun flip-case (component)
  "Return COMPONENT with each string in it that is all of one case changed to
the other case, which converts between the local and common cases of a
physical pathname (CLHS 19.2.2.1.2)."
  (cond ((stringp component)
         (cond ((string= component (string-upcase component)) (string-downcase component))
               ((string= component (string-downcase component)) (string-upcase component))
               (t component)))
        ((consp component) (mapcar 'flip-case component))
        (t component)))

(defun %resolve-back (directory)
  "Return DIRECTORY with each :BACK removed together with the component before
it, if that is a name or :WILD."
  (let ((result '()))
    (dolist (component directory (nreverse result))
      (cond ((and (eq component ':back)
                  (or (stringp (first result)) (consp (first result)) (eq (first result) ':wild)))
             (pop result))
            (t (push component result))))))

;;;; Parsing physical namestrings

(defun %unescape (string start end escape)
  "Return the characters of STRING from START to END, without the backslashes
that escape characters if ESCAPE is true, and the list of the indices among
them of the escaped characters."
  (cond ((not (and escape (find #\\ string :start start :end end)))
         (values (subseq string start end) '()))
        (t (let ((literal '())
                 (count 0)
                 (index start))
             (values (with-output-to-string (out)
                       (loop :while (< index end)
                             :do (let ((character (char string index)))
                                   (when (and (char= character #\\) (< (+ index 1) end))
                                     (push count literal)
                                     (setq index (+ index 1)
                                           character (char string index)))
                                   (write-char character out)
                                   (setq index (+ index 1)
                                         count (+ count 1)))))
                     literal)))))

(defun %component (pieces)
  "Return the component whose pattern is the list PIECES."
  (cond ((null pieces) "")
        ((and (stringp (first pieces)) (null (rest pieces))) (first pieces))
        ((equal pieces '(:multi-char-wild)) ':wild)
        (t pieces)))

(defun %name-component (chars start end literal native)
  "Return the component that the characters of CHARS from START to END name, in
which * and ? are wildcards unless NATIVE or their indices are in LITERAL."
  (cond (native (subseq chars start end))
        (t (let ((pieces '())
                 (run start))
             (flet ((flush (index)
                      (when (> index run)
                        (push (subseq chars run index) pieces))))
               (do ((index start (+ index 1)))
                   ((>= index end) (flush end))
                 (let ((character (char chars index)))
                   (when (and (or (char= character #\*) (char= character #\?))
                              (not (member index literal)))
                     (flush index)
                     (let ((wild (cond ((char= character #\*) ':multi-char-wild)
                                       (t ':single-char-wild))))
                       (unless (and (eq wild ':multi-char-wild)
                                    (eq (first pieces) ':multi-char-wild))
                         (push wild pieces)))
                     (setq run (+ index 1))))))
             (%component (nreverse pieces))))))

(defun %directory-component (chars start end literal native)
  (cond ((and (not native) (= (- end start) 2) (string= chars "**" :start1 start :end1 end)
              (not (member start literal)) (not (member (+ start 1) literal)))
         ':wild-inferiors)
        ((and (= (- end start) 2) (string= chars ".." :start1 start :end1 end)) ':up)
        (t (%name-component chars start end literal native))))

(defun %parse-physical (string start end native)
  "Return the physical pathname of the namestring STRING from START to END, or of
the native namestring if NATIVE."
  (let ((windows (windows-syntax-p)))
    (multiple-value-bind (chars literal) (%unescape string start end (not (or native windows)))
      (labels ((special-p (index character)
                 (and (char= (char chars index) character) (not (member index literal))))
               (separator-p (index)
                 (or (special-p index #\/) (and windows (special-p index #\\)))))
        (let ((end (length chars))
              (index 0)
              (device nil)
              (absolute nil)
              (components '()))
          (when windows
            (cond ((and (>= end 2) (separator-p 0) (separator-p 1))
                   (setq device ':unc
                         index 2
                         absolute t))
                  ((and (>= end 2) (alpha-char-p (char chars 0)) (special-p 1 #\:))
                   (setq device (subseq chars 0 1)
                         index 2))))
          (when (and (< index end) (separator-p index))
            (setq absolute t))
          (let ((file index))
            (do ((i index (+ i 1)))
                ((>= i end))
              (when (separator-p i)
                (when (> i file)
                  (push (%directory-component chars file i literal native) components))
                (setq file (+ i 1))))
            (let ((dot (do ((i (- end 1) (- i 1)))
                           ((<= i file) nil)
                         (when (special-p i #\.)
                           (return i)))))
              (%make-physical-pathname
               ':unspecific device
               (cond ((or absolute components)
                      (cons (cond (absolute ':absolute) (t ':relative)) (nreverse components)))
                     (t nil))
               (cond ((= file end) nil)
                     (t (%name-component chars file (or dot end) literal native)))
               (and dot (%name-component chars (+ dot 1) end literal native))
               nil))))))))

;;;; Parsing logical namestrings

(defun %logical-word (string start end directory)
  "Return the component of the word of a logical namestring STRING from START to
END, a directory component if DIRECTORY."
  (cond ((and directory (= (- end start) 2) (string= string "**" :start1 start :end1 end))
         ':wild-inferiors)
        (t (%name-component (string-upcase (subseq string start end)) 0 (- end start) '() nil))))

(defun %logical-version (string start end)
  (cond ((string= string "*" :start1 start :end1 end) ':wild)
        ((string-equal string "NEWEST" :start1 start :end1 end) ':newest)
        ((and (< start end) (every 'digit-char-p (subseq string start end)))
         (parse-integer string :start start :end end))
        (t ':invalid)))

(defun %logical-directory (string start end)
  "Return the directory of the logical namestring STRING whose directory part,
ending with a semicolon, is from START to END."
  (let ((relative (char= (char string start) #\;))
        (components '())
        (word (cond ((char= (char string start) #\;) (+ start 1)) (t start))))
    (do ((i word (+ i 1)))
        ((>= i end))
      (when (char= (char string i) #\;)
        (when (> i word)
          (push (%logical-word string word i t) components))
        (setq word (+ i 1))))
    (cons (cond (relative ':relative) (t ':absolute)) (nreverse components))))

(defun %parse-logical (string start end host)
  "Return the logical pathname of the logical namestring STRING from START to
END, on HOST unless it names its host, or NIL if it is not one."
  (let* ((colon (position #\: string :start start :end end))
         (entry (cond (colon (logical-host-entry (subseq string start colon)))
                      (t (logical-host-entry host)))))
    (cond ((null entry) nil)
          (t (let* ((index (cond (colon (+ colon 1)) (t start)))
                    (semicolon (position #\; string :start index :end end :from-end t))
                    (file (cond (semicolon (+ semicolon 1)) (t index)))
                    (dots (let ((dots '()))
                            (do ((i file (+ i 1)))
                                ((>= i end) (nreverse dots))
                              (when (char= (char string i) #\.)
                                (push i dots)))))
                    (version (and (second dots)
                                  (%logical-version string (+ (second dots) 1) end))))
               (cond ((or (cddr dots) (eq version ':invalid)
                          (notevery (lambda (character)
                                      (or (alphanumericp character) (find character "-*;.")))
                                    (subseq string index end)))
                      nil)
                     (t (make-pathname-from-components
                         (car entry) ':unspecific
                         (cond (semicolon (%logical-directory string index (+ semicolon 1)))
                               (t (list ':absolute)))
                         (and (> (or (first dots) end) file)
                              (%logical-word string file (or (first dots) end) nil))
                         (and (first dots)
                              (%logical-word string (+ (first dots) 1) (or (second dots) end) nil))
                         version))))))))

;;;; Namestrings

(defun %write-component (component stream escape)
  "Write the name, type, or directory component COMPONENT to STREAM, escaping
wildcard characters if ESCAPE."
  (cond ((eq component ':wild) (write-char #\* stream))
        ((eq component ':wild-inferiors) (write-string "**" stream))
        ((member component '(:up :back)) (write-string ".." stream))
        ((stringp component)
         (cond (escape
                (dotimes (i (length component))
                  (let ((character (char component i)))
                    (when (find character "*?\\")
                      (write-char #\\ stream))
                    (write-char character stream))))
               (t (write-string component stream))))
        (t (dolist (piece component)
             (case piece
               ((:multi-char-wild) (write-char #\* stream))
               ((:single-char-wild) (write-char #\? stream))
               (otherwise (%write-component piece stream escape)))))))

(defun wild-component-p (component)
  "True if COMPONENT is a wildcard or a pattern containing wildcards."
  (or (eq component ':wild) (eq component ':wild-inferiors) (consp component)))

(defun %specified (component)
  "Return COMPONENT, or NIL if it is :UNSPECIFIC."
  (cond ((eq component ':unspecific) nil)
        (t component)))

(defun %physical-namestring (pathname native)
  "Return the namestring of the physical PATHNAME, or its native namestring if
NATIVE, or NIL if it has none."
  (let* ((windows (windows-syntax-p))
         (escape (not (or native windows)))
         (separator (cond ((and native windows) #\\) (t #\/)))
         (device (%pathname-device pathname))
         (directory (%resolve-back (%pathname-directory pathname)))
         (name (%specified (%pathname-name pathname)))
         (type (%specified (%pathname-type pathname))))
    (cond ((or (and type (null name)) (equal name "")
               (and native (or (some 'wild-component-p directory) (wild-component-p name)
                               (wild-component-p type))))
           nil)
          (t (with-output-to-string (out)
               (when windows
                 (cond ((eq device ':unc)
                        (write-char separator out)
                        (write-char separator out))
                       ((stringp device)
                        (write-string device out)
                        (write-char #\: out))))
               (when (and (eq (first directory) ':absolute) (not (and windows (eq device ':unc))))
                 (write-char separator out))
               (dolist (component (rest directory))
                 (%write-component component out escape)
                 (write-char separator out))
               (when name
                 (%write-component name out escape))
               (when type
                 (write-char #\. out)
                 (%write-component type out escape)))))))

(defun %write-logical-file (pathname stream)
  (let ((name (%pathname-name pathname))
        (type (%pathname-type pathname))
        (version (%pathname-version pathname)))
    (when name
      (%write-component name stream nil))
    (when type
      (write-char #\. stream)
      (%write-component type stream nil)
      (cond ((integerp version) (format stream ".~D" version))
            ((eq version ':newest) (write-string ".NEWEST" stream))
            ((eq version ':wild) (write-string ".*" stream))))))

(defun %write-logical-directory (directory stream)
  (when (eq (first directory) ':relative)
    (write-char #\; stream))
  (dolist (component (rest directory))
    (%write-component component stream nil)
    (write-char #\; stream)))

(defun %namestring (pathname)
  "Return the namestring of PATHNAME, or NIL if it has none."
  (cond ((%logical-p pathname)
         (with-output-to-string (out)
           (write-string (%pathname-host pathname) out)
           (write-char #\: out)
           (%write-logical-directory (%pathname-directory pathname) out)
           (%write-logical-file pathname out)))
        (t (%physical-namestring pathname nil))))

(defun %no-namestring (pathname)
  (error "~S has no namestring." pathname))

(defun namestring (pathname)
  "Return the full namestring of PATHNAME."
  (let ((pathname (pathname pathname)))
    (or (%namestring pathname) (%no-namestring pathname))))

(defun file-namestring (pathname)
  "Return the namestring of the name, type, and version of PATHNAME."
  (let ((pathname (pathname pathname)))
    (cond ((%logical-p pathname)
           (with-output-to-string (out)
             (%write-logical-file pathname out)))
          (t (or (%physical-namestring (%make-physical-pathname ':unspecific nil nil
                                                                (%pathname-name pathname)
                                                                (%pathname-type pathname) nil)
                                       nil)
                 (%no-namestring pathname))))))

(defun directory-namestring (pathname)
  "Return the namestring of the directory of PATHNAME."
  (let ((pathname (pathname pathname)))
    (cond ((%logical-p pathname)
           (with-output-to-string (out)
             (%write-logical-directory (%pathname-directory pathname) out)))
          (t (%physical-namestring (%make-physical-pathname ':unspecific nil
                                                            (%pathname-directory pathname)
                                                            nil nil nil)
                                   nil)))))

(defun host-namestring (pathname)
  "Return the namestring of the host of PATHNAME: the empty string for a physical
pathname."
  (let ((pathname (pathname pathname)))
    (cond ((%logical-p pathname) (%pathname-host pathname))
          (t ""))))

(defun enough-namestring (pathname &optional (defaults *default-pathname-defaults*))
  "Return the shortest namestring that names PATHNAME when merged with DEFAULTS."
  (let* ((pathname (pathname pathname))
         (defaults (pathname defaults))
         (directory (%pathname-directory pathname))
         (default-directory (%pathname-directory defaults)))
    (cond ((and (equal (%pathname-host pathname) (%pathname-host defaults))
                (equal (%pathname-device pathname) (%pathname-device defaults))
                (eq (first directory) ':absolute)
                (eq (first default-directory) ':absolute)
                (<= (length default-directory) (length directory))
                (equal default-directory (subseq directory 0 (length default-directory))))
           (let ((rest (nthcdr (length default-directory) directory)))
             (namestring (make-pathname-from-components
                          (%pathname-host pathname) nil (and rest (cons ':relative rest))
                          (%pathname-name pathname) (%pathname-type pathname)
                          (%pathname-version pathname)))))
          (t (namestring pathname)))))

(defun %print-pathname (pathname stream)
  (let ((namestring (%namestring pathname)))
    (cond ((and namestring *print-escape*)
           (write-string "#P" stream)
           (prin1 namestring stream))
          (namestring (write-string namestring stream))
          (*print-readably* (error 'print-not-readable :object pathname))
          (t (format stream "#<~S ~S ~S ~S ~S ~S ~S>" (type-of pathname)
                     (%pathname-host pathname) (%pathname-device pathname)
                     (%pathname-directory pathname) (%pathname-name pathname)
                     (%pathname-type pathname) (%pathname-version pathname))))))

;;;; Designators

(defun %same-host-p (host pathname)
  "True if HOST names the host of PATHNAME."
  (let ((own (%pathname-host pathname)))
    (cond ((and (stringp host) (stringp own)) (string-equal host own))
          (t (eql host own)))))

(defun parse-namestring (thing &optional host (defaults *default-pathname-defaults*)
                         &key (start 0) end junk-allowed)
  "Return the pathname that THING, a namestring, pathname, or file stream,
designates, and the index where parsing stopped. A namestring is logical if
HOST is a logical host, if it starts with the name of one and a colon, or if
DEFAULTS is logical and it is a logical namestring; it is physical otherwise.
If HOST is given, the pathname must be on it."
  (cond ((or (pathnamep thing) (streamp thing))
         (let ((pathname (pathname thing)))
           (when (and host (not (%same-host-p host pathname)))
             (error "The host of ~S is not ~S." pathname host))
           (values pathname start)))
        ((stringp thing)
         (let* ((end (or end (length thing)))
                (defaults (pathname defaults))
                (logical (logical-host-entry host)))
           (values (cond (logical
                          (let ((pathname
                                  (or (%parse-logical thing start end (car logical))
                                      (cond (junk-allowed
                                             (return-from parse-namestring (values nil start)))
                                            (t (error 'simple-parse-error
                                                      :format-control
                                                      "~S is not a logical namestring of ~S."
                                                      :format-arguments
                                                      (list (subseq thing start end) host)))))))
                            (unless (%same-host-p host pathname)
                              (error "The host of ~S is not ~S." (subseq thing start end) host))
                            pathname))
                         ((and (position #\: thing :start start :end end)
                               (%parse-logical thing start end nil)))
                         ((and (%logical-p defaults)
                               (%parse-logical thing start end (%pathname-host defaults))))
                         (t (%parse-physical thing start end nil)))
                   end)))
        (t (error 'type-error :datum thing :expected-type '(or string pathname stream)))))

(defun pathname (designator)
  "Return the pathname that DESIGNATOR, a pathname, namestring, or file stream,
designates."
  (cond ((pathnamep designator) designator)
        ((stringp designator) (values (parse-namestring designator)))
        ((and (streamp designator) (file-stream-pathname designator)))
        (t (error 'type-error :datum designator
                              :expected-type '(or pathname string file-stream)))))

(defun parse-native-namestring (thing &optional host (defaults *default-pathname-defaults*)
                                &key (start 0) end junk-allowed as-directory)
  "Return the physical pathname of the native namestring THING from START to
END, the system's name for a file, in which no character is a wildcard or an
escape, and the index where parsing stopped. With AS-DIRECTORY, the whole
namestring names a directory. HOST, DEFAULTS, and JUNK-ALLOWED are accepted
for the sake of PARSE-NAMESTRING's lambda list, and ignored."
  (declare (ignore host defaults junk-allowed))
  (let* ((end (or end (length thing)))
         (pathname (%parse-physical thing start end t)))
    (values (cond ((and as-directory (or (%pathname-name pathname) (%pathname-type pathname)))
                   (%parse-physical (concatenate 'string (subseq thing start end) "/") 0
                                    (+ (- end start) 1) t))
                  (t pathname))
            end)))

(defun native-namestring (pathname &key as-file)
  "Return the system's name for the file that PATHNAME, which must not be wild,
names, without merging it with *DEFAULT-PATHNAME-DEFAULTS*: on Windows, with \\
between directories. With AS-FILE, the name of a directory has no final
separator."
  (let* ((pathname (translate-logical-pathname (pathname pathname)))
         (namestring (or (%physical-namestring pathname t)
                         (error "~S has no native namestring." pathname))))
    (cond ((and as-file (null (%specified (%pathname-name pathname)))
                (rest (%resolve-back (%pathname-directory pathname))))
           (subseq namestring 0 (- (length namestring) 1)))
          (t namestring))))

;;;; Components

(defun %case (component pathname case)
  (cond ((and (eq case ':common) (not (%logical-p pathname))) (flip-case component))
        (t component)))

(defun pathname-host (pathname &key (case ':local))
  "Return the host of PATHNAME."
  (let ((pathname (pathname pathname)))
    (%case (%pathname-host pathname) pathname case)))

(defun pathname-device (pathname &key (case ':local))
  "Return the device of PATHNAME."
  (let ((pathname (pathname pathname)))
    (%case (%pathname-device pathname) pathname case)))

(defun pathname-directory (pathname &key (case ':local))
  "Return the directory of PATHNAME."
  (let ((pathname (pathname pathname)))
    (%case (%pathname-directory pathname) pathname case)))

(defun pathname-name (pathname &key (case ':local))
  "Return the name of PATHNAME."
  (let ((pathname (pathname pathname)))
    (%case (%pathname-name pathname) pathname case)))

(defun pathname-type (pathname &key (case ':local))
  "Return the type of PATHNAME."
  (let ((pathname (pathname pathname)))
    (%case (%pathname-type pathname) pathname case)))

(defun pathname-version (pathname)
  "Return the version of PATHNAME."
  (%pathname-version (pathname pathname)))

(defun %directory (directory)
  (cond ((stringp directory) (list ':absolute directory))
        ((eq directory ':wild) '(:absolute :wild-inferiors))
        (t directory)))

(defun make-pathname (&key (host nil host-p) (device nil device-p) (directory nil directory-p)
                        (name nil name-p) (type nil type-p) (version nil version-p)
                        defaults (case ':local))
  "Return a pathname with the given components, the others taken from DEFAULTS,
or else only the host from *DEFAULT-PATHNAME-DEFAULTS*. With CASE :COMMON, the
components are given in the common case."
  (let* ((defaults (and defaults (pathname defaults)))
         (host (cond (host-p host)
                     (defaults (%pathname-host defaults))
                     (t (%pathname-host *default-pathname-defaults*))))
         (common (and (eq case ':common) (not (stringp host)))))
    (flet ((component (supplied value accessor)
             (cond (supplied (cond (common (flip-case value)) (t value)))
                   (defaults (funcall accessor defaults))
                   (t nil))))
      (make-pathname-from-components host
                                     (component device-p device '%pathname-device)
                                     (%directory (component directory-p directory
                                                            '%pathname-directory))
                                     (component name-p name '%pathname-name)
                                     (component type-p type '%pathname-type)
                                     (component version-p version '%pathname-version)))))

(defun merge-pathnames (pathname &optional (defaults *default-pathname-defaults*)
                                   (default-version ':newest))
  "Return PATHNAME with its missing components taken from DEFAULTS; a relative
directory is appended to the default directory. A namestring is parsed with
DEFAULTS."
  (let* ((defaults (pathname defaults))
         (pathname (cond ((stringp pathname) (values (parse-namestring pathname nil defaults)))
                         (t (pathname pathname))))
         (directory (%pathname-directory pathname))
         (default-directory (%pathname-directory defaults)))
    (make-pathname-from-components
     (or (%pathname-host pathname) (%pathname-host defaults))
     (or (%pathname-device pathname) (%pathname-device defaults))
     (cond ((null directory) default-directory)
           ((and (eq (first directory) ':relative) (consp default-directory))
            (%resolve-back (append default-directory (rest directory))))
           (t directory))
     (or (%pathname-name pathname) (%pathname-name defaults))
     (or (%pathname-type pathname) (%pathname-type defaults))
     (or (%pathname-version pathname)
         (and (null (%pathname-name pathname)) (%pathname-version defaults))
         default-version))))
