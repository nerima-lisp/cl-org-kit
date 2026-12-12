;;;; src/export-core.lisp
(in-package #:org-kit)

(defvar *export-requested-backend* nil)
(defvar *export-current-output-check-kind* :native-write)
(defvar *export-current-output-check-index* 0)
(defvar *export-output-check-counts* nil)

(defun export-backend-p (backend)
  (export-backend-registered-p backend))

(defun export-bounded-source (source)
  (let* ((node (and (node-p source) source))
         (document (and node (node-document node)))
         (text (cond
                 (node (and document (node-begin node) (node-end node)
                            (document-text document)))
                 ((stringp source) source)))
         (start (if node (node-begin node) 0))
         (end (if node (node-end node) (and text (length text)))))
    (when text
      (let ((stop (min end (+ start *condition-text-limit*))))
        (with-output-to-string (output)
          (loop for index from start below stop
                for character = (char text index)
                for code = (char-code character)
                do (cond
                     ((char= character #\\) (write-string "\\\\" output))
                     ((char= character #\Newline) (write-string "\\n" output))
                     ((char= character #\Return) (write-string "\\r" output))
                     ((char= character #\Tab) (write-string "\\t" output))
                     ((or (< code 32) (<= 127 code 159))
                      (format output "\\x~2,'0X" code))
                     (t (write-char character output)))
                finally (when (< stop end)
                          (write-string "..." output))))))))

(defun export-source-position (source)
  (if (and (node-p source) (node-begin source))
      (node-begin source)
      0))

(defun export-node-text-position (node text &optional (offset 0))
  (let* ((document (and (node-p node) (node-document node)))
         (source (and document (document-text document)))
         (start (and (node-p node) (node-begin node)))
         (end (and (node-p node) (node-end node)))
         (match (and source start end
                     (search text source :start2 start :end2 end))))
    (if match (+ match offset) (export-source-position node))))

(defun export-error (backend reason source message)
  (error 'org-export-error
         :message message
         :backend (or *export-requested-backend* backend)
         :reason reason
         :source (export-bounded-source source)))

(defun export-unsupported-syntax (backend source position feature message)
  (error 'org-export-unsupported-syntax
         :message message
         :backend (or *export-requested-backend* backend)
         :source (export-bounded-source source)
         :position position
         :feature feature))

(defun export-control-character-p (character)
  (let ((code (char-code character)))
    (or (<= code #x1f) (<= #x7f code #x9f))))

(defun export-whitespace-p (character)
  (find character '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun export-whitespace-character-p (character)
  (let ((code (char-code character)))
    (or (export-whitespace-p character)
        (= code #x0b)
        (member code '(#x85 #xa0 #x1680 #x2028 #x2029 #x202f #x205f #x3000))
        (<= #x2000 code #x200a))))

(defun export-ascii-alpha-p (character)
  (let ((code (char-code character)))
    (or (<= #x41 code #x5a) (<= #x61 code #x7a))))

(defun export-ascii-scheme-character-p (character)
  (or (export-ascii-alpha-p character)
      (let ((code (char-code character)))
        (or (<= #x30 code #x39)
            (find character '(#\+ #\. #\-))))))

(defun export-explicit-url-scheme-end (destination)
  (let ((colon (position #\: destination)))
    (when (and colon
               (plusp colon)
               (export-ascii-alpha-p (char destination 0))
               (loop for position from 1 below colon
                     always (export-ascii-scheme-character-p
                             (char destination position))))
      colon)))

(defun export-explicit-url-scheme (destination)
  (let ((end (export-explicit-url-scheme-end destination)))
    (and end (subseq destination 0 end))))

(defun export-allowed-url-scheme-p (destination end)
  (not (null
        (member-if (lambda (scheme)
                     (and (= (length scheme) end)
                          (string-equal destination scheme :end1 end)))
                   '("http" "https" "mailto")))))

(defun export-safe-url-p (raw-destination expanded-destination)
  "Return true when an expanded destination uses an allowed scheme or is relative."
  (and (notany #'export-control-character-p raw-destination)
       (notany #'export-control-character-p expanded-destination)
       (plusp (length expanded-destination))
       (not (export-whitespace-character-p (char expanded-destination 0)))
       (not (find #\\ expanded-destination))
       (not (and (>= (length expanded-destination) 2)
                 (string= "//" expanded-destination :end2 2)))
       (let ((scheme-end
               (export-explicit-url-scheme-end expanded-destination)))
         (or (null scheme-end)
             (export-allowed-url-scheme-p expanded-destination scheme-end)))))
(defun export-safe-relative-file-path-p (path)
  (and (stringp path)
       (plusp (length path))
       (not (char= (char path 0) #\/))
       (notany #'export-control-character-p path)
       (loop for character across path
             always (or (export-ascii-alpha-p character)
                        (find character "0123456789._/-")))
       (loop with start = 0
             for end = (position #\/ path :start start)
             for component = (subseq path start end)
             do (when (string= component "..")
                  (return nil))
                (unless end
                  (return t))
                (setf start (1+ end)))))
(defun export-image-path-p (path &optional
                                  (extensions '("png" "jpg" "jpeg" "gif"
                                                "svg" "webp")))
  (and (stringp path)
       (let ((extension (position #\. path :from-end t)))
         (and extension
              (loop for suffix in extensions
                    thereis (and (= (length suffix)
                                    (- (length path) (1+ extension)))
                                 (string-equal suffix path
                                               :start2 (1+ extension))))))))

(defun export-utf8-length (text backend)
  (loop with total = 0
        for character across text
        for code = (char-code character)
        for length = (cond ((<= code #x7f) 1)
                           ((<= code #x7ff) 2)
                           ((or (<= code #xd7ff)
                                (<= #xe000 code #xffff))
                            3)
                           ((<= #x10000 code #x10ffff) 4))
        do (unless length
             (export-error backend :encoding text
                           "Unable to measure UTF-8 export output"))
           (incf total length)
        finally (return total)))

(defun export-write-output (text limits output-type &key stream backend)
  "Apply output limits and return a string, UTF-8 octets, or the written stream."
  (let ((octet-output-p
          (case output-type
            (:string
             (when stream
               (export-error backend :invalid-output nil
                             "A stream is only valid with :STREAM output type"))
             nil)
            (:octets
             (when stream
               (export-error backend :invalid-output nil
                             "A stream is only valid with :STREAM output type"))
             t)
            (:stream
             (unless (and (streamp stream) (output-stream-p stream))
               (export-error backend :invalid-output nil
                             "Stream output requires an output stream"))
             (multiple-value-bind (character-p character-known-p)
                 (subtypep (stream-element-type stream) 'character)
               (cond
                 ((and character-known-p character-p) nil)
                 ((equal (stream-element-type stream) '(unsigned-byte 8)) t)
                 (t
                  (export-error backend :invalid-output nil
                                "Unsupported stream element type")))))
            (otherwise
             (export-error backend :invalid-output nil
                           "Unsupported export output type")))))
    (if octet-output-p
        (let ((octet-count (export-utf8-length text backend)))
          (check-limit limits :max-output-octets octet-count)
          (let ((octets (cl-codec-kit:string-to-octets text :encoding :utf-8)))
            (if (eq output-type :stream)
                (let ((*export-current-export-phase* :stream-write))
                  (write-sequence octets stream)
                  stream)
                octets)))
        (if (eq output-type :stream)
            (progn
              (export-utf8-length text backend)
              (let ((*export-current-export-phase* :stream-write))
                (write-string text stream))
              stream)
            text))))

(defun export-check-output-stage (text limits backend phase
                                  &key (base-offset 0) (kind :native-write)
                                    (actual-offset nil actual-offset-p))
  (declare (ignore backend))
  (unless (stringp text)
    (error 'type-error :datum text :expected-type 'string))
  (let* ((counts (or *export-output-check-counts* (make-hash-table)))
         (*export-output-check-counts* counts)
         (actual (if actual-offset-p actual-offset
                     (+ base-offset (length text))))
         (index (1+ (gethash kind counts 0)))
         (*export-current-export-phase* phase)
         (*export-current-output-check-kind* kind)
         (*export-current-output-check-index* index))
    (unless (and (integerp actual) (not (minusp actual)))
      (error 'type-error :datum actual :expected-type '(integer 0 *)))
    (setf (gethash kind counts) index)
    (check-limit limits :max-output-length actual))
  text)

(defun export-check-output-actual (actual limits backend phase
                                  &key (kind :native-write))
  (export-check-output-stage "" limits backend phase
                             :kind kind :actual-offset actual)
  actual)

(defun export-run-renderer-stage
    (renderer context fallback limits backend phase
     &key (base-offset 0) (kind :native-write))
  (let ((*export-current-export-phase* phase)
        (*export-current-output-offset* base-offset))
    (export-check-output-stage
     (export-check-render-string
      (if renderer (funcall renderer context) fallback))
     limits backend phase :base-offset base-offset :kind kind)))

(defun export-run-filter-stage
    (backend stage value context limits phase &key (base-offset 0))
  (let ((*export-current-export-phase* phase)
        (*export-current-output-offset* base-offset))
    (export-check-output-stage
     (export-apply-filter-stage backend stage value context)
     limits backend phase :base-offset base-offset :kind :filter-commit)))

(defun export-trim (string)
  (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) string))

(defun export-split-words (string)
  (let ((words nil)
        (start nil))
    (loop for index from 0 to (length string)
          for boundary-p = (or (= index (length string))
                               (export-whitespace-p (char string index)))
          do (cond
               ((and boundary-p start)
                (push (subseq string start index) words)
                (setf start nil))
               ((and (not boundary-p) (null start))
                (setf start index))))
    (nreverse words)))

(defun export-keyword-records (document)
  (let ((records nil))
    (map-nodes
     (lambda (node)
       (when (eq (node-type node) :keyword)
         (push (list node
                     (string-upcase (or (node-property node :key) ""))
                     (or (node-property node :value) ""))
               records)))
     (document-root document))
    (nreverse records)))

(defun export-records-for-key (records key)
  (remove-if-not (lambda (record) (string= (second record) key)) records))

(defun export-single-keyword-value (records key backend &optional mode)
  (let ((matches (export-records-for-key records key)))
    (when (and (not (member mode '(:first :last :collect)))
               (> (length matches) 1))
      (export-unsupported-syntax
       backend (first (first matches))
       (export-source-position (first (first matches)))
       :duplicate-keyword
       "Duplicate export keyword is ambiguous"))
    (values
     (cond
       ((eq mode :collect)
        (export-trim
         (format nil "~{~a~^ ~}" (mapcar #'third matches))))
       ((eq mode :last)
        (third (car (last matches))))
       (matches (third (first matches))))
     (not (null matches))
     (when matches
       (first
        (if (eq mode :last)
            (car (last matches))
            (first matches)))))))

(defun export-parse-tag-list (value source backend feature)
  (let ((tags (export-split-words value)))
    (dolist (tag tags)
      (unless (every (lambda (character)
                            (or (alphanumericp character)
                                (find character "-_@#%")))
                          tag)
        (export-unsupported-syntax backend source
                                   (export-source-position source) feature
                                   "Unsupported tag expression")))
    tags))

(defun export-invalid-option (source backend message)
  (export-unsupported-syntax backend source (export-source-position source)
                             :invalid-option message))

(defun export-option-specification (token source backend ancestry)
  (or (export-resolved-option-specification ancestry token)
      (export-unsupported-syntax backend source (export-source-position source)
                                 :unknown-option
                                 "Unknown export option")))

(defun export-option-boolean (value source backend)
  (cond ((string-equal value "t") t)
        ((string-equal value "nil") nil)
        (t (export-invalid-option source backend "Expected t or nil"))))

(defun export-option-integer (value source backend)
  (let* ((negative-p (and (plusp (length value))
                          (char= (char value 0) #\-)))
         (start (if (and (plusp (length value))
                         (find (char value 0) "+-"))
                    1
                    0))
         (limit (if negative-p (- most-negative-fixnum)
                    most-positive-fixnum)))
    (unless (and (< start (length value))
                 (loop for index from start below (length value)
                       always (digit-char-p (char value index) 10)))
      (export-invalid-option source backend "Expected an integer"))
    (let ((magnitude
            (loop with number = 0
                  for index from start below (length value)
                  for digit = (digit-char-p (char value index) 10)
                  do (when (> number (floor (- limit digit) 10))
                       (export-invalid-option
                        source backend "Option integer exceeds the supported range"))
                     (setf number (+ (* number 10) digit))
                  finally (return number))))
      (if negative-p (- magnitude) magnitude))))

(defun export-option-tokens (value source backend)
  (let ((tokens nil)
        (start nil)
        (depth 0)
        (quoted-p nil))
    (loop for index from 0 to (length value)
          for end-p = (= index (length value))
          for character = (unless end-p (char value index))
          do (cond
               (end-p
                (when (or quoted-p (/= depth 0))
                  (export-invalid-option source backend
                                         "Unclosed option value group"))
                (when start
                  (push (subseq value start index) tokens)))
               ((char= character #\")
                (unless start (setf start index))
                (setf quoted-p (not quoted-p)))
               (quoted-p nil)
               ((char= character #\()
                (unless start (setf start index))
                (incf depth))
               ((char= character #\))
                (decf depth)
                (when (minusp depth)
                  (export-invalid-option source backend
                                         "Unmatched option value group")))
               ((and (zerop depth) (export-whitespace-p character))
                (when start
                  (push (subseq value start index) tokens)
                  (setf start nil)))
               (t (unless start (setf start index)))))
    (nreverse tokens)))

(defun export-option-list (value source backend &key allow-exclusion-p)
  (unless (and (>= (length value) 2)
               (char= (char value 0) #\()
               (char= (char value (1- (length value))) #\)))
    (export-invalid-option source backend "Expected a parenthesized option list"))
  (let ((inner (subseq value 1 (1- (length value))))
        (items nil)
        (position 0)
        (first-quoted-p nil))
    (loop while (< position (length inner))
          do (if (export-whitespace-p (char inner position))
                 (incf position)
                 (let ((start position))
                   (if (char= (char inner position) #\")
                       (progn
                         (when (null items)
                           (setf first-quoted-p t))
                         (incf position)
                         (setf start position)
                         (loop while (not (char= (char inner position) #\"))
                               do (incf position))
                         (push (subseq inner start position) items)
                         (incf position)
                         (unless (or (= position (length inner))
                                     (export-whitespace-p (char inner position)))
                           (export-invalid-option source backend
                                                  "Malformed option list string")))
                       (progn
                         (when (null items)
                           (setf first-quoted-p nil))
                         (loop while (and (< position (length inner))
                                          (not (export-whitespace-p
                                                (char inner position))))
                               do (unless (or (alphanumericp (char inner position))
                                              (find (char inner position) "-_@#%+.:/"))
                                    (export-invalid-option
                                     source backend "Malformed option list item"))
                                  (incf position))
                         (push (subseq inner start position) items))))))
    (setf items (nreverse items))
    (if (and items (not first-quoted-p)
             (string-equal (first items) "not"))
        (if allow-exclusion-p
            (cons :exclude (rest items))
            (export-invalid-option source backend
                                   "Exclusion lists are unsupported here"))
        (cons :include items))))

(defun export-parse-option-value (parser value source backend)
  (let ((kind parser))
    (ecase kind
      (:boolean (export-option-boolean value source backend))
      (:integer (export-option-integer value source backend))
      (:boolean-integer
       (cond ((string-equal value "t") t)
             ((string-equal value "nil") nil)
             (t (export-option-integer value source backend))))
      (:toc (cond ((string-equal value "t") t)
                  ((string-equal value "nil") nil)
                  (t (export-option-integer value source backend))))
      (:creator-mode
       (cond ((string-equal value "t") t)
             ((string-equal value "nil") nil)
             ((string-equal value "comment") :comment)
             (t (export-invalid-option source backend
                                       "Expected t, nil, or comment"))))
      (:sub-superscript
       (cond ((string-equal value "t") t)
             ((string-equal value "nil") nil)
             ((string= value "{}") "{}")
             (t (export-invalid-option source backend
                                       "Expected t, nil, or {}"))))
      (:disabled-only
       (unless (string-equal value "nil")
         (export-invalid-option source backend
                                "This option only supports its fail-closed value"))
       nil)
      (:archive-mode
       (cond ((string-equal value "nil") nil)
             ((string-equal value "t") t)
             ((string-equal value "headline") :headline)
             (t (export-invalid-option source backend "Invalid arch option value"))))
      (:latex-mode
       (cond ((string-equal value "nil") nil)
             ((string-equal value "t") t)
             ((string-equal value "verbatim") :verbatim)
             (t (export-invalid-option source backend "Invalid tex option value"))))
      (:tag-mode
       (cond ((string-equal value "nil") nil)
             ((string-equal value "t") t)
             ((string-equal value "not-in-toc") :not-in-toc)
             (t (export-invalid-option source backend "Invalid tags option value"))))
      (:timestamp-range
       (let ((entry (assoc (string-downcase value)
                           '(("nil" . nil) ("t" . t)
                             ("active" . :active)
                             ("active-exclude-diary" . :active-exclude-diary)
                             ("inactive" . :inactive))
                           :test #'string=)))
         (if entry (cdr entry)
             (export-invalid-option source backend
                                    "Invalid timestamp range option value"))))
      ((:selection-list :drawer-list :tasks-mode)
       (cond ((string-equal value "t") t)
             ((string-equal value "nil") nil)
             ((and (eq kind :tasks-mode) (string-equal value "todo")) :todo)
             ((and (eq kind :tasks-mode) (string-equal value "done")) :done)
             (t (export-option-list value source backend
                                    :allow-exclusion-p
                                    (eq kind :drawer-list))))))))

(defun export-option-token-parts (token source backend)
  (if (and (> (length token) 2)
           (char= (char token 0) #\:)
           (char= (char token 1) #\:))
      (values ":" (subseq token 2))
      (let ((colon (position #\: token)))
        (unless (and colon (plusp colon))
          (export-invalid-option source backend "Malformed export option"))
        (values (string-downcase (subseq token 0 colon))
                (subseq token (1+ colon))))))

(defun export-parse-options (value source backend ancestry)
  (let ((options nil))
    (dolist (token (export-option-tokens value source backend))
      (multiple-value-bind (key option-value)
          (export-option-token-parts token source backend)
        (let* ((specification
                 (export-option-specification key source backend ancestry))
               (option-key (getf specification :key))
               (parser (getf specification :parser))
               (parsed-value
                 (if (functionp parser)
                     (funcall parser option-value source backend)
                     (export-parse-option-value parser option-value source backend)))
               (existing (assoc option-key options)))
          (if existing
              (setf (cdr existing) parsed-value)
              (push (cons option-key parsed-value) options)))))
    (nreverse options)))

(defun export-macro-definition (record backend)
  (destructuring-bind (node key value) record
    (declare (ignore key))
    (let* ((value (export-trim value))
           (separator (position-if (function export-whitespace-p) value))
           (name (if separator (subseq value 0 separator) value))
           (template (if separator (export-trim (subseq value separator)) ""))
           (function-p
             (and (<= 5 (length template))
                  (string= template "(eval" :end1 5)
                  (or (= (length template) 5)
                      (export-whitespace-p (char template 5))
                      (char= (char template 5) #\))))))
      (unless (and (plusp (length name))
                   (every (lambda (character)
                            (or (alphanumericp character)
                                (find character "-_()")))
                          name))
        (export-unsupported-syntax backend node (export-source-position node)
                                   :invalid-macro
                                   "Invalid macro definition"))
      (values (string-downcase (subseq name 0 (or (position #\( name) (length name))))
              template function-p node))))
(defun export-evaluate-function-macro
    (definition macro-name arguments export-context callback-registry)
  (let* ((callback-arguments
           (mapcar (lambda (argument)
                     (if (stringp argument)
                         (copy-seq argument)
                         argument))
                   arguments))
         (result
           (evaluate-elisp
            callback-registry
            (copy-seq (getf definition :template))
            (list :macro-name macro-name
                  :arguments callback-arguments
                  :export-context export-context))))
    (cond ((null result) "")
          ((stringp result) result)
          (t (format nil "~A" result)))))

(defun export-build-macro-table (records backend metadata extensions)
  (labels ((date-function-template (value)
             (let* ((document (parse-org value))
                    (timestamps nil))
               (map-nodes
                (lambda (node)
                  (when (eq (node-type node) :timestamp)
                    (push node timestamps)))
                (document-root document))
               (let ((timestamp (and (= (length timestamps) 1)
                                     (first timestamps))))
                 (when (and timestamp
                            (string= (or (node-text timestamp) "") value))
                   (format nil
                           "(eval (if (org-string-nw-p $1) (org-format-timestamp (car (org-element-parse-secondary-string ~S (org-element-restriction (quote keyword)))) $1) ~S))"
                           value value))))))
    (let ((macros (make-hash-table :test (function equal))))
      (dolist (specification (list (cons "title" :title)
                                   (cons "author" :author)))
        (setf (gethash (car specification) macros)
              (list :builtin (cdr specification)
                    :value (or (getf metadata (cdr specification)) ""))))
      (multiple-value-bind (date present-p source)
          (export-single-keyword-value records "DATE" backend :first)
        (declare (ignore source))
        (let ((template (and present-p (date-function-template date))))
          (setf (gethash "date" macros)
                (if template
                    (list :template template :function-p t)
                    (list :builtin :date :value (if present-p date ""))))))
      (dolist (specification (list (cons "input-file" :input-file)
                                   (cons "time" :time)
                                   (cons "property" :property)
                                   (cons "n" :n)))
        (setf (gethash (car specification) macros)
              (list :builtin (cdr specification))))
      (setf (gethash "modification-time" macros)
            (list :builtin :modification-time
                  :modification-time-context
                  (cdr (assoc :modification-time extensions :test (function eq)))
                  :modification-time-vc-context
                  (cdr (assoc :modification-time-vc extensions :test (function eq)))))
      (setf (gethash "email" macros)
            (list :builtin :email :records records))
      (setf (gethash "keyword" macros)
            (list :builtin :keyword :records records))
      (setf (gethash "results" macros)
            (list :template "$1"))
      (dolist (record (export-records-for-key records "MACRO"))
        (multiple-value-bind (name template function-p source)
            (export-macro-definition record backend)
          (when (getf (gethash name macros) :source)
            (export-unsupported-syntax backend source
                                       (export-source-position source) :duplicate-macro
                                       "Duplicate macro definition"))
          (setf (gethash name macros)
                (list :template template :function-p function-p :source source))))
      macros)))

(defun export-document-settings (document backend context filter-context
   &optional keyword-records)
  (let* ((records (or keyword-records (export-keyword-records document)))
         (context (or context (make-export-context)))
         (metadata nil)
         (options nil)
         (select-tags '("export"))
         (select-present-p nil)
         (exclude-tags '("noexport")))
    (unless (export-context-p context)
      (error 'type-error :datum context :expected-type 'export-context))
    (dolist (specification '(("TITLE" . :title) ("AUTHOR" . :author)
                             ("DATE" . :date) ("LANGUAGE" . :language)))
      (multiple-value-bind (value present-p source)
          (export-single-keyword-value
           records (car specification) backend
           (if (member (cdr specification) '(:title :author :date) :test #'eq)
               :collect
               :last))
        (declare (ignore source))
        (when present-p
          (setf (getf metadata (cdr specification)) value))))
    (let* ((ancestry
             (if filter-context
                 (%export-render-context-ancestry filter-context)
                 (nth-value 1 (export-registry-snapshot backend))))
           (parser-backend
             (if filter-context
                 (%export-render-context-backend filter-context)
                 backend))
           (backend-names
             (mapcar (function %export-backend-descriptor-name) ancestry))
           (keyword-option-specifications
             (cond
               ((member :html backend-names :test (function eq))
                (list (list "HTML_DOCTYPE" :html-doctype :first)
                      (list "HTML_CONTAINER" :html-container :first)
                      (list "HTML_CONTENT_CLASS" :html-content-class :first)
                      (list "DESCRIPTION" :description :newline)
                      (list "KEYWORDS" :keywords :space)
                      (list "HTML_LINK_HOME" :html-link-home :first)
                      (list "HTML_LINK_UP" :html-link-up :first)
                      (list "HTML_EQUATION_REFERENCE_FORMAT"
                            :html-equation-reference-format :last)
                      (list "HTML_HEAD" :html-head :newline)
                      (list "HTML_HEAD_EXTRA" :html-head-extra :newline)
                      (list "SUBTITLE" :subtitle :parse)
                      (list "INFOJS_OPT" :infojs-opt :first)
                      (list "CREATOR" :creator :first)
                      (list "LATEX_HEADER" :latex-header :newline)))
               ((member :latex backend-names :test (function eq))
                (list (list "LATEX_CLASS" :latex-class :last)
                      (list "LATEX_CLASS_OPTIONS" :latex-class-options :last)
                      (list "LATEX_HEADER" :latex-header :newline)
                      (list "LATEX_HEADER_EXTRA" :latex-header-extra :newline)
                      (list "LATEX_CLASS_PRE" :latex-class-pre :newline)
                      (list "DESCRIPTION" :description :parse)
                      (list "KEYWORDS" :keywords :parse)
                      (list "SUBTITLE" :subtitle :parse)
                      (list "LATEX_FOOTNOTE_COMMAND"
                            :latex-default-footnote-command :first)
                      (list "LATEX_ENGRAVED_THEME" :latex-engraved-theme :first)
                      (list "LATEX_COMPILER" :latex-compiler :first)))
               (t nil))))
      (dolist (record (export-records-for-key records "OPTIONS"))
        (dolist (option
                 (export-parse-options (third record) (first record)
                                       parser-backend ancestry))
          (let ((existing (assoc (car option) options)))
            (if existing
                (setf (cdr existing) (cdr option))
                (setf options (append options (list option)))))))
      (dolist (specification keyword-option-specifications)
        (destructuring-bind (keyword option-key aggregation) specification
          (let ((matching-records (export-records-for-key records keyword)))
            (when matching-records
              (let* ((values (mapcar (function third) matching-records))
                     (value
                       (case aggregation
                         (:last (car (last values)))
                         (:space (format nil "~{~A~^ ~}" values))
                         ((:newline :parse) (format nil "~{~A~^~%~}" values))
                         (otherwise (first values))))
                     (existing (assoc option-key options)))
                (if existing
                    (setf (cdr existing) value)
                    (setf options
                          (append options (list (cons option-key value)))))))))))
    (multiple-value-bind (value present-p source)
        (export-single-keyword-value records "SELECT_TAGS" backend)
      (when present-p
        (setf select-present-p t
              select-tags (export-parse-tag-list value source backend
                                                 :select-tag-expression))))
    (multiple-value-bind (value present-p source)
        (export-single-keyword-value records "EXCLUDE_TAGS" backend)
      (when present-p
        (setf exclude-tags (export-parse-tag-list value source backend
                                                  :exclude-tag-expression))))
    (setf (getf metadata :title)
          (or (export-context-title context) (getf metadata :title))
          (getf metadata :author)
          (or (export-context-author context) (getf metadata :author))
          (getf metadata :date)
          (or (export-context-date context) (getf metadata :date))
          (getf metadata :language)
          (or (export-context-language context) (getf metadata :language) "en")
          (getf metadata :time-context) (export-context-time-context context))
    (let* ((select-active-p
             (and select-tags
                  (or select-present-p
                      (export-document-has-tag-p document select-tags))))
           (macros (export-build-macro-table records backend metadata (export-context-extensions context))))
      (when filter-context
        (setf (%export-render-context-metadata filter-context) metadata
              (%export-render-context-options filter-context) options
              (%export-render-context-limits filter-context)
              (document-limits document)
              (%export-render-context-extensions filter-context)
              (export-context-extensions context))
        (let ((preparation
                (%export-render-context-preparation filter-context)))
          (when (export-preparation-p preparation)
            (setf (export-preparation-document preparation) document
                  (export-preparation-backend preparation) backend
                  (export-preparation-metadata preparation) metadata
                  (export-preparation-options preparation) options)))
        (progn
          (setf options
                (export-apply-filter-stage
                 (%export-render-context-backend filter-context)
                 :options options filter-context
                 :validator
                 (lambda (filtered-options)
                   (export-valid-explicit-options-alist-p
                    filtered-options
                    (%export-render-context-ancestry filter-context)))
                 :expected-type '(satisfies export-explicit-options-alist-p))))
        (setf (%export-render-context-options filter-context) options)
        (let ((preparation
                (%export-render-context-preparation filter-context)))
          (when (export-preparation-p preparation)
            (setf (export-preparation-options preparation) options))))
      (values metadata options select-active-p
              select-tags exclude-tags macros))))

(defun export-macro-parameter-index (template position argument-count)
  (let ((digit-position (1+ position)))
    (when (and (< digit-position (length template))
               (digit-char-p (char template digit-position)))
      (loop with index = 0
            with maximum-quotient = (floor argument-count 10)
            with maximum-remainder = (mod argument-count 10)
            with too-large-p = nil
            with end = digit-position
            while (and (< end (length template))
                       (digit-char-p (char template end)))
            for digit = (digit-char-p (char template end))
            do (unless too-large-p
                 (if (or (> index maximum-quotient)
                         (and (= index maximum-quotient)
                              (> digit maximum-remainder)))
                     (setf too-large-p t)
                     (setf index (+ (* index 10) digit))))
               (incf end)
            finally
               (return (values (and (not too-large-p)
                                    (if (zerop index) 1 index))
                               end))))))


(defun export-macro-expanded-length (template arguments)
  (loop with position = 0
        with total = 0
        while (< position (length template))
        do (if (char= (char template position) #\$)
               (multiple-value-bind (argument-index end)
                   (export-macro-parameter-index template position
                                                 (length arguments))
                 (if end
                     (progn
                       (incf total
                             (length (or (and argument-index
                                              (nth (1- argument-index) arguments))
                                         "")))
                       (setf position end))
                     (progn
                       (incf total)
                       (incf position))))
               (progn
                 (incf total)
                 (incf position)))
        finally (return total)))
(defun export-macro-format-time (format-string time-context backend source)
  (unless (org-time-context-p time-context)
    (export-unsupported-syntax backend source (export-source-position source)
                               :macro-context-required
                               "Time macro requires an explicit time context"))
  (unless (stringp format-string)
    (export-unsupported-syntax
     backend source (export-source-position source)
     :macro-format-required
     "Time macro requires a format argument"))
  (let* ((zone (org-time-context-zone time-context))
         (instant (org-time-context-reference-instant time-context))
         (local (cl-date-kit:local-date-time-of-instant
                 instant (org-time-zone-backend zone)))
         (date (cl-date-kit:local-date-time-date local))
         (year (cl-date-kit:local-date-time-year local))
         (month (cl-date-kit:local-date-time-month local))
         (day (cl-date-kit:local-date-time-day local))
         (hour (cl-date-kit:local-date-time-hour local))
         (minute (cl-date-kit:local-date-time-minute local))
         (second (cl-date-kit:local-date-time-second local))
         (weekday (cl-date-kit:day-of-week date))
         (iso-weekday (cl-date-kit:day-of-week-value weekday))
         (sunday-weekday (mod iso-weekday 7))
         (day-of-year (cl-date-kit:day-of-year date))
         (week-year (cl-date-kit:local-date-week-based-year date))
         (week-number (cl-date-kit:local-date-week-of-week-based-year date))
         (offset-seconds
           (cl-date-kit:zone-offset-total-seconds
            (cl-date-kit:offset-for-instant
             (org-time-zone-backend zone) instant)))
         (zone-state
           (cl-date-kit:zone-state-for-instant
            (org-time-zone-backend zone) instant))
         (weekday-names #("Sunday" "Monday" "Tuesday" "Wednesday"
                          "Thursday" "Friday" "Saturday"))
         (month-names #("January" "February" "March" "April" "May" "June"
                        "July" "August" "September" "October" "November"
                        "December")))
    (labels ((number-string (value width flag &optional (default-pad #\0))
               (let* ((digits (format nil "~D" value))
                      (pad-character
                        (cond
                          ((string= flag "-") nil)
                          ((string= flag "_") #\Space)
                          ((string= flag "0") #\0)
                          (t default-pad))))
                 (if (null pad-character)
                     digits
                     (concatenate
                      'string
                      (make-string (max 0 (- width (length digits)))
                                   :initial-element pad-character)
                      digits))))
             (offset-string ()
               (let* ((minutes (truncate (abs offset-seconds) 60))
                      (hours (floor minutes 60))
                      (remainder (mod minutes 60)))
                 (format nil "~A~2,'0D~2,'0D"
                         (if (minusp offset-seconds) "-" "+")
                         hours remainder)))
             (directive-value (directive flag)
               (case directive
                 (#\% "%")
                 (#\Y (number-string year 4 flag))
                 (#\y (number-string (mod year 100) 2 flag))
                 (#\C (number-string (floor year 100) 2 flag))
                 (#\m (number-string month 2 flag))
                 (#\d (number-string day 2 flag))
                 (#\e (number-string day 2 flag #\Space))
                 (#\H (number-string hour 2 flag))
                 (#\k (number-string hour 2 flag #\Space))
                 (#\I
                  (number-string (let ((value (mod hour 12)))
                                   (if (zerop value) 12 value))
                                 2 flag))
                 (#\l
                  (number-string (let ((value (mod hour 12)))
                                   (if (zerop value) 12 value))
                                 2 flag #\Space))
                 (#\M (number-string minute 2 flag))
                 (#\S (number-string second 2 flag))
                 (#\j (number-string day-of-year 3 flag))
                 (#\a (subseq (aref weekday-names sunday-weekday) 0 3))
                 (#\A (aref weekday-names sunday-weekday))
                 ((#\b #\h) (subseq (aref month-names (1- month)) 0 3))
                 (#\B (aref month-names (1- month)))
                 (#\p (if (< hour 12) "AM" "PM"))
                 (#\P (if (< hour 12) "am" "pm"))
                 (#\w (princ-to-string sunday-weekday))
                 (#\u (princ-to-string iso-weekday))
                 (#\V (number-string week-number 2 flag))
                 (#\G (number-string week-year 4 flag))
                 (#\g (number-string (mod week-year 100) 2 flag))
                 (#\U
                  (let* ((jan1 (cl-date-kit:make-local-date year 1 1))
                         (jan1-sunday
                           (mod (cl-date-kit:day-of-week-value
                                 (cl-date-kit:day-of-week jan1))
                                7))
                         (first-sunday (+ 1 (mod (- 7 jan1-sunday) 7))))
                    (number-string
                     (if (< day-of-year first-sunday)
                         0
                         (1+ (floor (- day-of-year first-sunday) 7)))
                     2 flag)))
                 (#\W
                  (let* ((jan1 (cl-date-kit:make-local-date year 1 1))
                         (jan1-monday
                           (cl-date-kit:day-of-week-value
                            (cl-date-kit:day-of-week jan1)))
                         (first-monday (+ 1 (mod (- 8 jan1-monday) 7))))
                    (number-string
                     (if (< day-of-year first-monday)
                         0
                         (1+ (floor (- day-of-year first-monday) 7)))
                     2 flag)))
                 ((#\Z #\z)
                  (if (char= directive #\z)
                      (offset-string)
                      (or (cl-date-kit:zone-state-abbreviation zone-state)
                          (org-time-zone-name zone))))
                 (#\s (princ-to-string
                        (cl-date-kit:instant-epoch-second instant)))
                 (#\D
                  (concatenate 'string
                               (directive-value #\m flag) "/"
                               (directive-value #\d flag) "/"
                               (directive-value #\y flag)))
                 (#\F
                  (concatenate 'string
                               (directive-value #\Y flag) "-"
                               (directive-value #\m flag) "-"
                               (directive-value #\d flag)))
                 (#\R
                  (concatenate 'string
                               (directive-value #\H flag) ":"
                               (directive-value #\M flag)))
                 (#\T
                  (concatenate 'string
                               (directive-value #\H flag) ":"
                               (directive-value #\M flag) ":"
                               (directive-value #\S flag)))
                 (#\r
                  (concatenate 'string
                               (directive-value #\I flag) ":"
                               (directive-value #\M flag) ":"
                               (directive-value #\S flag) " "
                               (directive-value #\p flag)))
                 (#\c
                  (concatenate 'string
                               (directive-value #\a flag) " "
                               (directive-value #\b flag) " "
                               (directive-value #\e flag) " "
                               (directive-value #\H flag) ":"
                               (directive-value #\M flag) ":"
                               (directive-value #\S flag) " "
                               (directive-value #\Y flag)))
                 (#\x
                  (concatenate 'string
                               (directive-value #\m flag) "/"
                               (directive-value #\d flag) "/"
                               (directive-value #\y flag)))
                 (#\X
                  (concatenate 'string
                               (directive-value #\H flag) ":"
                               (directive-value #\M flag) ":"
                               (directive-value #\S flag)))
                 (#\n (string #\Newline))
                 (#\t (string #\Tab))
                 (otherwise
                  (concatenate 'string "%" flag (string directive)))))
             (render (format-string)
               (with-output-to-string (output)
                 (loop with position = 0
                       while (< position (length format-string))
                       for character = (char format-string position)
                       do (if (char= character #\%)
                              (let ((next (1+ position))
                                    (flag ""))
                                (when (and (< next (length format-string))
                                           (find (char format-string next)
                                                 "_-0^"))
                                  (setf flag (string (char format-string next)))
                                  (incf next))
                                (when (>= next (length format-string))
                                  (write-string (concatenate 'string "%" flag) output)
                                  (setf position next))
                                (when (< next (length format-string))
                                  (let* ((directive (char format-string next))
                                         (value (directive-value directive flag)))
                                    (write-string
                                     (if (string= flag "^")
                                         (string-upcase value)
                                         value)
                                     output)
                                    (setf position (1+ next)))))
                              (progn
                                (write-char character output)
                                (incf position)))))))
      (render (or format-string "")))))
(defun export-macro-runtime-value
    (builtin arguments node source-document definition metadata counters backend)
  (labels ((source-basename (source-name)
             (if (and (stringp source-name) (plusp (length source-name)))
                 (let ((separator
                         (position-if
                          (lambda (character)
                            (find character "/\\"))
                          source-name :from-end t)))
                   (if separator
                       (subseq source-name (1+ separator))
                       source-name))
                 ""))
           (heading-property (heading property-name)
             (let* ((section
                      (find :section (node-children heading) :key #'node-type))
                    (drawer
                      (and section
                           (find :property-drawer (node-children section)
                                 :key #'node-type))))
               (when drawer
                 (let ((property
                         (find-if
                          (lambda (candidate)
                            (and (eq (node-type candidate) :node-property)
                                 (string-equal
                                  (or (node-property candidate :key) "")
                                  property-name)))
                          (node-children drawer))))
                   (and property (node-property property :value))))))
           (current-heading ()
             (loop for current = node then (node-parent current)
                   while current
                   when (eq (node-type current) :headline)
                     return current))
           (headings ()
             (let ((result nil))
               (map-nodes
                (lambda (candidate)
                  (when (eq (node-type candidate) :headline)
                    (push candidate result)))
                (document-root source-document))
               (nreverse result)))
           (property-value (property-name location)
             (let* ((location (and location (export-trim location)))
                    (custom-id-p (and location
                                      (plusp (length location))
                                      (char= (char location 0) #\#)))
                    (id (and custom-id-p (subseq location 1)))
                    (heading
                      (if (and location (plusp (length location)))
                          (find-if
                           (lambda (candidate)
                             (if custom-id-p
                                 (string-equal
                                  (or (heading-property candidate "CUSTOM_ID") "") id)
                                 (let ((raw-title
                                         (or (node-property candidate :raw-value) "")))
                                   (or (string-equal raw-title location)
                                       (and (char= (char location 0) #\*)
                                            (string-equal
                                             raw-title (subseq location 1)))))))
                           (headings))
                          (current-heading))))
               (unless (or heading (null location) (zerop (length location)))
                 (export-unsupported-syntax
                  backend node (export-source-position node)
                  :macro-property-location
                  "Property macro location does not identify a headline"))
               (or (and heading (heading-property heading property-name)) "")))
           (counter-value (name action)
             (let* ((name (export-trim (or name "")))
                    (action (and action (export-trim action)))
                    (action (and action (plusp (length action)) action))
                    (value
                      (cond
                        ((null action) (1+ (gethash name counters 0)))
                        ((string= action "-") (gethash name counters 1))
                        ((every (lambda (character)
                                  (<= 48 (char-code character) 57))
                                action)
                         (parse-integer action))
                        (t 1))))
               (setf (gethash name counters) value)
               (princ-to-string value))))
    (case builtin
      (:input-file
       (source-basename (document-source-name source-document)))
      (:modification-time
       (let* ((file-time-context (getf definition :modification-time-context))
              (vc-time-context (getf definition :modification-time-vc-context))
              (request-vc-p
                (and (second arguments)
                     (plusp (length (export-trim (second arguments))))))
              (time-context
                (or (and request-vc-p vc-time-context)
                    file-time-context)))
         (if time-context
             (export-macro-format-time (first arguments) time-context backend node)
             "")))
      (:time
       (export-macro-format-time (first arguments)
                                 (getf metadata :time-context) backend node))
      (:property
       (property-value (or (first arguments) "") (second arguments)))
      (:n
       (counter-value (first arguments) (second arguments))))))

(defun export-substitute-macro (template arguments)
  (with-output-to-string (output)
    (loop with position = 0
          while (< position (length template))
          do (if (char= (char template position) #\$)
                 (multiple-value-bind (argument-index end)
                     (export-macro-parameter-index template position
                                                   (length arguments))
                   (if end
                       (progn
                         (write-string
                          (or (and argument-index
                                   (nth (1- argument-index) arguments))
                              "")
                          output)
                         (setf position end))
                       (progn
                         (write-char (char template position) output)
                         (incf position))))
                 (progn
                   (write-char (char template position) output)
                   (incf position))))))
(defun export-include-spec (value source backend)
  (let* ((text (export-trim value))
         (length (length text))
         (quoted-p (and (plusp length) (char= (char text 0) #\")))
         (path-end (if quoted-p
                       (position #\" text :start 1)
                       (position-if (function export-whitespace-p) text)))
         (token-end (if quoted-p
                        (and path-end (1+ path-end))
                        (or path-end length))))
    (unless (and token-end
                 (> (if quoted-p (1- token-end) token-end)
                    (if quoted-p 1 0))
                 (or (not quoted-p)
                     (or (= token-end length)
                         (export-whitespace-character-p (char text token-end)))))
      (export-unsupported-syntax
       backend source (export-source-position source) :include-form
       "Malformed include path"))
    (let* ((token (subseq text (if quoted-p 1 0)
                          (if quoted-p (1- token-end) token-end)))
           (location-separator (search "::" token))
           (path (if location-separator
                     (subseq token 0 location-separator)
                     token))
           (target (and location-separator
                        (subseq token (+ location-separator 2))))
           (suffix (export-trim (subseq text token-end)))
           (tokens (export-split-words suffix))
           (remaining nil)
           (lines nil)
           (lines-seen-p nil)
           (minlevel nil)
           (minlevel-seen-p nil)
           (only-contents-p nil)
           (only-contents-seen-p nil))
      (when (or (zerop (length path))
                (some (function export-control-character-p) path)
                (and (not quoted-p) (find #\" token)))
        (export-unsupported-syntax
         backend source (export-source-position source) :include-form
         "Include path must be nonempty and contain no control characters or quotes"))
      (when (and target (zerop (length target)))
        (setf target nil))
      (loop while tokens
            for token = (pop tokens)
            do (cond
                 ((string-equal token ":lines")
                  (when lines-seen-p
                    (export-unsupported-syntax
                     backend source (export-source-position source) :include-lines
                     "Duplicate :lines include option"))
                  (unless tokens
                    (export-unsupported-syntax
                     backend source (export-source-position source) :include-lines
                     "Missing :lines range"))
                  (let* ((range-token (pop tokens))
                         (range (if (and (> (length range-token) 1)
                                         (char= (char range-token 0) #\")
                                         (char= (char range-token
                                                      (1- (length range-token))) #\"))
                                    (subseq range-token 1 (1- (length range-token)))
                                    nil))
                         (separator (and range (position #\- range))))
                    (unless (and separator
                                 (not (position #\- range :start (1+ separator)))
                                 (loop for index below (length range)
                                       for character = (char range index)
                                       always (or (= index separator)
                                                  (<= 48 (char-code character) 57)))
                                 (or (plusp separator)
                                     (< (1+ separator) (length range))))
                      (export-unsupported-syntax
                       backend source (export-source-position source) :include-lines
                       "Expected a quoted N-M line range"))
                    (setf lines
                          (cons (if (zerop separator)
                                    0
                                    (parse-integer range :end separator))
                                (if (= (1+ separator) (length range))
                                    0
                                    (parse-integer range :start (1+ separator))))
                          lines-seen-p t)))
                 ((string-equal token ":minlevel")
                  (when minlevel-seen-p
                    (export-unsupported-syntax
                     backend source (export-source-position source) :include-minlevel
                     "Duplicate :minlevel include option"))
                  (unless (and tokens
                               (every (lambda (character)
                                        (<= 48 (char-code character) 57))
                                      (first tokens)))
                    (export-unsupported-syntax
                     backend source (export-source-position source) :include-minlevel
                     "Expected a numeric :minlevel"))
                  (setf minlevel (parse-integer (pop tokens))
                        minlevel-seen-p t))
                 ((string-equal token ":only-contents")
                  (when only-contents-seen-p
                    (export-unsupported-syntax
                     backend source (export-source-position source)
                     :include-only-contents
                     "Duplicate :only-contents include option"))
                  (unless tokens
                    (export-unsupported-syntax
                     backend source (export-source-position source)
                     :include-only-contents
                     "Missing :only-contents value"))
                  (let ((value (pop tokens)))
                    (unless (or (string-equal value "t")
                                (string-equal value "nil"))
                      (export-unsupported-syntax
                       backend source (export-source-position source)
                       :include-only-contents
                       "Expected t or nil for :only-contents"))
                    (setf only-contents-p (string-equal value "t")
                          only-contents-seen-p t)))
                 (t (push token remaining))))
      (setf remaining (nreverse remaining))
      (let* ((wrapper-name (first remaining))
             (literal-wrapper-p
               (and minlevel-seen-p wrapper-name
                    (member wrapper-name
                            (list "src" "example" "export")
                            :test (function string-equal))))
             (wrapper
               (unless literal-wrapper-p
                 (cond ((and wrapper-name (string-equal wrapper-name "src"))
                        :src)
                       ((and wrapper-name (string-equal wrapper-name "example"))
                        :example)
                       ((and wrapper-name (string-equal wrapper-name "export"))
                        :export)))))
        (when (and remaining (null wrapper) (not literal-wrapper-p))
          (export-unsupported-syntax
           backend source (export-source-position source) :include-form
           "Unsupported include wrapper or option"))
        (when (and (eq wrapper :example) (rest remaining))
          (export-unsupported-syntax
           backend source (export-source-position source) :include-form
           "The example include wrapper takes no arguments"))
        (list :path path
              :target target
              :lines lines
              :minlevel minlevel
              :only-contents-p only-contents-p
              :wrapper wrapper
              :arguments (and wrapper
                              (not (eq wrapper :example))
                              (plusp (length remaining))
                              (format nil "~{~A~^ ~}" (rest remaining))))))))
(defun export-include-content (text path spec source backend limits)
  (labels
      ((normalize-search-text (value)
         (with-output-to-string (output)
           (let ((pending-space nil)
                 (written-p nil))
             (loop for character across value
                   do (if (export-whitespace-character-p character)
                          (setf pending-space t)
                          (progn
                            (when (and pending-space written-p)
                              (write-char #\Space output))
                            (setf pending-space nil
                                  written-p t)
                            (write-char (char-downcase character) output)))))))
       (first-content-line-start (value)
         (loop with start = 0
               for newline = (position #\Newline value :start start)
               for end = (or newline (length value))
               when (loop for index from start below end
                          thereis (not (export-whitespace-character-p
                                        (char value index))))
                 return start
               when (null newline) return (length value)
               do (setf start (1+ newline))))
       (line-offset (value line start)
         (loop with offset = start
               repeat (1- line)
               do (let ((newline (position #\Newline value :start offset)))
                    (if newline
                        (setf offset (1+ newline))
                        (progn
                          (setf offset (length value))
                          (return offset))))
               finally (return offset)))
       (slice-lines (value range target-p)
         (if (null range)
             value
             (let* ((first (car range))
                    (last (cdr range))
                    (origin (if target-p
                                (first-content-line-start value)
                                0))
                    (start (if (zerop first)
                               0
                               (line-offset value first origin)))
                    (end (if (zerop last)
                             (length value)
                             (line-offset value last
                                          (if target-p start origin)))))
               (subseq value start (max start end)))))
       (trim-included-text (value)
         (let* ((start (first-content-line-start value))
                (end (length value))
                (trailing-newline-p
                  (and (plusp end) (char= (char value (1- end)) #\Newline))))
           (loop while (and (> end start)
                            (export-whitespace-character-p
                             (char value (1- end))))
                 do (decf end))
           (when (and trailing-newline-p (< end (length value)))
             (incf end))
           (subseq value start end)))
       (find-target (document target)
         (let* ((custom-id-p (char= (char target 0) #\#))
                (search (normalize-search-text
                         (if custom-id-p (subseq target 1) target)))
                (headline-search
                  (normalize-search-text
                   (if (char= (char target 0) #\*)
                       (subseq target 1)
                       target)))
                (found nil))
           (map-nodes
            (lambda (node)
              (when (and (null found)
                         (if custom-id-p
                             (and (member (node-type node)
                                          '(:headline :inlinetask) :test #'eq)
                                  (multiple-value-bind (value property-source)
                                      (effective-property document node "CUSTOM_ID")
                                    (and property-source
                                         (stringp value)
                                         (string=
                                          (normalize-search-text value) search))))
                             (let ((name (node-property node :name)))
                               (and (stringp name)
                                    (string=
                                     (normalize-search-text name) search)))))
                (setf found node)))
            (document-root document))
           (unless (or found custom-id-p)
             (map-nodes
              (lambda (node)
                (when (and (null found)
                           (eq (node-type node) :headline)
                           (string=
                            (normalize-search-text
                             (or (node-property node :raw-value) ""))
                            headline-search))
                  (setf found node)))
              (document-root document)))
           found))
       (default-minlevel (include-node)
         (loop for ancestor = (node-parent include-node)
                 then (node-parent ancestor)
               while ancestor
               when (eq (node-type ancestor) :headline)
                 return (1+ (node-property ancestor :level 0))
               finally (return 1)))
       (slice-target (value target only-contents-p)
         (let* ((document (parse-org value :source-name path :limits limits))
                (node (find-target document target)))
           (unless node
             (export-error backend :include-target-not-found source
                           "Include target was not found"))
           (let* ((contents-begin
                    (and only-contents-p (node-contents-begin node)))
                  (contents-end
                    (and contents-begin (node-contents-end node)))
                  (start (or contents-begin (node-begin node)))
                  (end (or contents-end (node-end node))))
             (when (and contents-begin
                        (member (node-type node)
                                (quote (:headline :inlinetask))
                                :test (function eq)))
               (let ((section (find :section (node-children node)
                                    :key (function node-type))))
                 (when section
                   (dolist (child (node-children section))
                     (when (member (node-type child)
                                   (quote (:planning :property-drawer))
                                   :test (function eq))
                       (setf start (max start (node-end child))))))))
             (subseq value start end))))
       (adjust-minlevel (value requested-minlevel)
         (let* ((document (parse-org value :source-name path :limits limits))
                (headings nil)
                (minimum nil)
                (maximum nil)
                (odd-levels-p (org-setting-value document :odd-levels-only-p)))
           (map-nodes
            (lambda (node)
              (when (eq (node-type node) :headline)
                (let ((level (node-property node :level 0)))
                  (push node headings)
                  (setf minimum (if minimum (min minimum level) level)
                        maximum (if maximum (max maximum level) level)))))
            (document-root document))
           (if (null headings)
               value
               (let* ((desired (or requested-minlevel
                                   (default-minlevel source)))
                      (logical-offset (- desired minimum))
                      (source-offset (if odd-levels-p
                                         (* 2 logical-offset)
                                         logical-offset))
                      (maximum-level (+ maximum logical-offset))
                      (added (if (plusp source-offset)
                                 (* source-offset (length headings))
                                 0))
                      (new-length (+ (length value) added))
                      (changes nil))
                 (check-limit limits :max-heading-depth maximum-level)
                 (check-limit limits :max-input-length new-length)
                 (unless (zerop source-offset)
                   (dolist (node headings)
                     (let* ((title-range (node-property node
                                                        :reader-title-range))
                            (title-start (car title-range))
                            (line-start
                              (1+ (or (position #\Newline value
                                                :end title-start :from-end t)
                                      -1)))
                            (star-start
                              (position #\* value :start line-start
                                                  :end title-start)))
                       (when star-start
                         (push (list star-start source-offset) changes))))
                   (dolist (change (sort changes #'> :key #'first))
                     (let* ((start (first change))
                            (offset (second change))
                            (end (if (minusp offset)
                                     (min (length value) (- start offset))
                                     start))
                            (replacement (if (plusp offset)
                                             (make-string offset :initial-element #\*)
                                             "")))
                       (setf value
                             (concatenate 'string (subseq value 0 start)
                                          replacement
                                          (subseq value end))))))
                 value))))
       (escape-code (value)
         (with-output-to-string (output)
           (loop with start = 0
                 for newline = (position #\Newline value :start start)
                 for end = (or newline (length value))
                 for line = (subseq value start end)
                 for syntax-start = (position-if-not
                                     (lambda (character)
                                       (find character '(#\Space #\Tab)))
                                     line)
                 do (if (null syntax-start)
                        (write-string line output)
                        (let* ((marker-start
                                 (or (position-if-not
                                      (lambda (character)
                                        (char= character #\,))
                                      line :start syntax-start)
                                     (length line)))
                               (marker (and (< marker-start (length line))
                                            (char line marker-start)))
                               (special-p
                                 (or (eql marker #\*)
                                     (and (eql marker #\#)
                                          (< (1+ marker-start) (length line))
                                          (eql (char line (1+ marker-start))
                                               #\+)))))
                          (write-string (subseq line 0 syntax-start) output)
                          (when special-p
                            (write-char #\, output))
                          (write-string (subseq line syntax-start) output)))
                    (when newline
                      (write-char #\Newline output)
                      (setf start (1+ newline)))
                 while newline)))
       (wrap-code (value wrapper arguments)
         (let* ((name (string-upcase (symbol-name wrapper)))
                (header (if arguments
                            (format nil "#+BEGIN_~A ~A" name arguments)
                            (format nil "#+BEGIN_~A" name)))
                (escaped (escape-code value))
                (body (if (or (zerop (length escaped))
                             (char= (char escaped (1- (length escaped)))
                                    #\Newline))
                        escaped
                        (concatenate 'string escaped (string #\Newline))))
                (result (format nil "~A~%~A#+END_~A~%"
                                header body name)))
           (check-limit limits :max-input-length (length result))
           result)))
    (let* ((wrapper (getf spec :wrapper))
           (target (and (null wrapper) (getf spec :target)))
           (selected (if target
                         (slice-target text target (getf spec :only-contents-p))
                         text))
           (selected (slice-lines selected (getf spec :lines)
                                        (not (null target))))
           (selected (trim-included-text selected)))
      (if wrapper
          (wrap-code selected wrapper (getf spec :arguments))
          (adjust-minlevel selected (getf spec :minlevel))))))

(defun export-copy-source-name (source-name)
  (unless (or (null source-name) (stringp source-name))
    (error 'type-error :datum source-name :expected-type '(or null string)))
  (if source-name (copy-seq source-name) nil))

(defun export-src-export-mode (node backend)
  (let ((tokens (export-split-words (or (node-property node :switches) "")))
        (mode nil)
        (mode-seen-p nil))
    (loop while tokens
          for token = (pop tokens)
          do (cond
               ((string-equal token ":exports")
                (when mode-seen-p
                  (export-unsupported-syntax
                   backend node (export-source-position node) :src-header-argument
                   "Duplicate :exports source block argument"))
                (unless tokens
                  (export-unsupported-syntax
                   backend node (export-source-position node) :src-header-argument
                   "Missing :exports source block value"))
                (let ((value (string-downcase (pop tokens))))
                  (setf mode
                        (cond ((string= value "code") :code)
                              ((string= value "results") :results)
                              ((string= value "both") :both)
                              ((string= value "none") :none)
                              (t
                               (export-unsupported-syntax
                                backend node (export-source-position node)
                                :src-header-argument
                                "Unsupported :exports mode")))
                        mode-seen-p t)))
               ((and (> (length token) 1)
                     (char= (char token 0) #\:))
                (when (and tokens
                           (not (and (> (length (first tokens)) 1)
                                     (char= (char (first tokens) 0) #\:))))
                  (pop tokens)))))
    (if mode-seen-p mode :code)))

(defun export-results-adjacent-p (source-node results-node)
  (let* ((document (node-document source-node))
         (text (document-text document))
         (start (node-end source-node))
         (end (and results-node (node-begin results-node))))
    (and results-node
         (node-property results-node :RESULTS)
         (<= 0 start end (length text))
         (every #'export-whitespace-character-p (subseq text start end)))))

(defun export-tag-intersection-p (tags selected-tags)
  (some (lambda (tag) (member tag selected-tags :test #'string=)) tags))

(defun export-document-has-tag-p (document selected-tags)
  (let ((found-p nil))
    (map-nodes
     (lambda (node)
       (when (and (member (node-type node) '(:headline :inlinetask) :test #'eq)
                  (export-tag-intersection-p
                   (effective-heading-tags document node) selected-tags))
         (setf found-p t)))
     (document-root document))
    found-p))

(defun export-node-count (root)
  (let ((count 0))
    (map-nodes (lambda (node) (declare (ignore node)) (incf count)) root)
    count))
(defun export-setupfile-keyword-records
    (document backend include-resolver limits initial-node-count
              initial-character-count)
  (let ((expanded-node-count initial-node-count)
        (expanded-character-count initial-character-count))
    (labels ((setupfile-path (record)
               (let* ((source (first record))
                      (text (export-trim (third record)))
                      (length (length text))
                      (quoted-p (and (plusp length)
                                     (char= (char text 0) #\"))))
                 (when (plusp length)
                   (when (or (and quoted-p
                                  (or (< length 3)
                                      (not (char= (char text (1- length)) #\"))
                                      (find #\" text :start 1 :end (1- length))))
                             (and (not quoted-p) (find #\" text)))
                     (export-unsupported-syntax
                      backend source (export-source-position source)
                      :setupfile-form "Malformed setup file path"))
                   (let ((path (if quoted-p
                                   (subseq text 1 (1- length))
                                   text)))
                     (when (or (zerop (length path))
                               (some (function export-control-character-p) path))
                       (export-unsupported-syntax
                        backend source (export-source-position source)
                        :setupfile-form
                        "Setup file path must be nonempty and contain no control characters"))
                     path))))
             (selection-keyword-records (source-document)
               (remove-if
                (lambda (record)
                  (loop for ancestor = (node-parent (first record))
                        then (node-parent ancestor)
                        while ancestor
                        thereis (member (node-type ancestor)
                                        (quote (:headline :inlinetask))
                                        :test (function eq))))
                (export-keyword-records source-document)))
             (selected-keyword-records (source-document)
               (let ((records (export-keyword-records source-document)))
                 (multiple-value-bind
                       (metadata options select-active-p select-tags exclude-tags macros)
                     (export-document-settings
                      source-document backend nil nil
                      (selection-keyword-records source-document))
                   (declare (ignore metadata macros))
                   (remove-if-not
                    (lambda (record)
                      (let ((headings
                              (loop for ancestor = (node-parent (first record))
                                    then (node-parent ancestor)
                                    while ancestor
                                    when (member (node-type ancestor)
                                                 (quote (:headline :inlinetask))
                                                 :test (function eq))
                                      collect ancestor)))
                        (and
                         (every
                          (lambda (heading)
                            (and (not (export-heading-pruned-p heading options))
                                 (not (and (node-property heading :archivedp)
                                           (eq (cdr (assoc :arch options))
                                               :headline)))
                                 (not (export-tag-intersection-p
                                       (effective-heading-tags source-document heading)
                                       exclude-tags))))
                          headings)
                         (or (null headings)
                             (not select-active-p)
                             (some
                              (lambda (heading)
                                (export-tag-intersection-p
                                 (effective-heading-tags source-document heading)
                                 select-tags))
                              headings)))))
                    records))))
             (collect (source-document depth active-paths)
               (loop for record in (selected-keyword-records source-document)
                     append
                     (if (string= (second record) "SETUPFILE")
                         (let ((path (setupfile-path record)))
                           (if (null path)
                               (list record)
                               (let* ((next-depth (1+ depth))
                                      (source-name
                                        (document-source-name source-document)))
                                 (when (member path active-paths :test (function string=))
                                   (export-error
                                    backend :setupfile-cycle (first record)
                                    "Recursive setup file path"))
                                 (unless include-resolver
                                   (export-error
                                    backend :missing-setupfile-resolver
                                    (first record)
                                    "SETUPFILE requires an explicit resolver"))
                                 (check-limit limits :max-export-expansion-depth
                                              next-depth)
                                 (let ((contents
                                         (funcall include-resolver
                                                  (copy-seq path)
                                                  (and source-name
                                                       (copy-seq source-name)))))
                                   (unless (stringp contents)
                                     (export-error
                                      backend :invalid-setupfile-result
                                      (first record)
                                      "Setup file resolver must return a string"))
                                   (let ((total (+ expanded-character-count
                                                   (length contents))))
                                     (check-limit
                                      limits :max-export-expanded-characters total)
                                     (setf expanded-character-count total))
                                   (let* ((remaining-nodes
                                            (- (limit-value
                                                limits :max-export-expanded-nodes)
                                               expanded-node-count))
                                          (source-node-limit
                                            (limit-value limits :max-node-count))
                                          (export-node-limit-p
                                            (<= remaining-nodes source-node-limit))
                                          (setup-limits
                                            (export-limits-with-node-budget
                                             limits
                                             (min remaining-nodes source-node-limit)))
                                          (setup-document
                                            (handler-case
                                                (parse-org contents
                                                           :source-name (copy-seq path)
                                                           :limits setup-limits)
                                              (org-resource-limit-error (condition)
                                                (if (and export-node-limit-p
                                                         (eq (org-resource-limit-error-limit-name
                                                              condition)
                                                             :max-node-count))
                                                    (error 'org-resource-limit-error
                                                           :message "Resource limit exceeded"
                                                           :limit-name :max-export-expanded-nodes
                                                           :limit (limit-value
                                                                   limits :max-export-expanded-nodes)
                                                           :actual
                                                           (+ expanded-node-count
                                                              (org-resource-limit-error-actual
                                                               condition)))
                                                    (error condition)))))
                                          (total
                                            (+ expanded-node-count
                                               (export-node-count
                                                (document-root setup-document)))))
                                     (check-limit limits :max-export-expanded-nodes
                                                  total)
                                     (setf expanded-node-count total)
                                     (append
                                      (list record)
                                      (collect setup-document next-depth
                                               (cons path active-paths))))))))
                         (list record)))))
      (let ((source-name (document-source-name document)))
        (values (collect document 0 (if source-name (list source-name) nil))
                expanded-node-count
                expanded-character-count)))))
(defun export-explicit-options-alist-p (options)
  (and (export-proper-list-p options)
       (every (lambda (entry)
                (and (consp entry) (keywordp (car entry))))
              options)
       (= (length options)
          (length (remove-duplicates options :key #'car :test #'eq)))))

(defun export-valid-explicit-options-alist-p (options ancestry)
  (and (export-explicit-options-alist-p options)
       (let* ((specifications (export-resolved-option-specifications ancestry))
              (backend-names
                (mapcar (function %export-backend-descriptor-name) ancestry))
              (keyword-option-keys
                (cond
                  ((member :html backend-names :test (function eq))
                   (quote (:html-doctype :html-container :html-content-class
                            :description :keywords :html-link-home :html-link-up
                            :html-equation-reference-format :html-head
                            :html-head-extra :subtitle :infojs-opt :creator
                            :latex-header)))
                  ((member :latex backend-names :test (function eq))
                   (quote (:latex-class :latex-class-options :latex-header
                            :latex-header-extra :latex-class-pre :description
                            :keywords :subtitle :latex-default-footnote-command
                            :latex-engraved-theme :latex-compiler)))
                  (t nil))))
         (every (lambda (entry)
                  (or (find (car entry) specifications
                            :key (lambda (specification)
                                   (getf specification :key))
                            :test (function eq))
                      (member (car entry) keyword-option-keys
                              :test (function eq))))
                options))))

(defun export-acyclic-view-p (view)
  (and (%export-view-p view)
       (let ((active (make-hash-table :test #'eq)))
         (labels ((visit (current)
                    (and (%export-view-p current)
                         (not (gethash current active))
                         (let ((children (%export-view-children current)))
                           (and (export-proper-list-p children)
                                (progn
                                  (setf (gethash current active) t)
                                  (prog1 (every #'visit children)
                                    (remhash current active))))))))
           (visit view)))))

(deftype acyclic-export-view ()
  '(satisfies export-acyclic-view-p))

(defun export-validate-filtered-root-views (views limits)
  (unless (export-proper-list-p views)
    (error 'type-error :datum views :expected-type 'list))
  (let ((active (make-hash-table :test #'eq))
        (count 0))
    (labels ((visit (view depth)
               (unless (%export-view-p view)
                 (error 'type-error :datum view :expected-type 'export-view))
               (when (gethash view active)
                 (error 'type-error :datum view
                        :expected-type 'acyclic-export-view))
               (let ((node (%export-view-node view))
                     (children (%export-view-children view))
                     (source-document
                       (%export-view-source-document view)))
                 (unless (node-p node)
                   (error 'type-error :datum node :expected-type 'node))
                 (unless (export-proper-list-p children)
                   (error 'type-error :datum children :expected-type 'list))
                 (unless (or (null source-document)
                             (document-p source-document))
                   (error 'type-error :datum source-document
                          :expected-type '(or null document)))
                 (check-limit limits :max-element-depth depth)
                 (incf count)
                 (check-limit limits :max-export-expanded-nodes count)
                 (setf (gethash view active) t)
                 (unwind-protect
                     (dolist (child children)
                       (visit child (1+ depth)))
                   (remhash view active)))))
      (dolist (view views)
        (visit view 1)))
    t))

(defun export-limits-with-node-budget (limits node-budget)
  (let ((arguments nil))
    (dolist (slot (sb-mop:class-slots (find-class 'limits)))
      (let* ((slot-name (sb-mop:slot-definition-name slot))
             (name (intern (string-upcase (symbol-name slot-name)) :keyword))
             (accessor (find-symbol
                        (concatenate 'string "%LIMITS-"
                                     (string-upcase (symbol-name slot-name)))
                        (find-package "ORG-KIT")))
             (value (if (eq name :max-node-count)
                        node-budget
                        (funcall (symbol-function accessor) limits))))
        (push (cons name value) arguments)))
    (apply #'make-limits
           (mapcan (lambda (argument)
                     (list (car argument) (cdr argument)))
                   (nreverse arguments)))))

(defun export-global-keyword-p (key)
  (and (not (member key '("INCLUDE" "RESULTS" "NAME" "CAPTION" "HEADER"
                           "LATEX" "ATTR_LATEX")
                         :test #'string=))
       (or (member key '("SETUPFILE" "TITLE" "AUTHOR" "DATE" "LANGUAGE" "OPTIONS"
                         "SELECT_TAGS" "EXCLUDE_TAGS" "MACRO" "ATTR_HTML"
                         "ARCHIVE" "COLUMNS" "PRIORITIES" "CONSTANTS"
                         "EXPORT_FILE_NAME" "DESCRIPTION" "KEYWORDS"
                         "SUBTITLE" "EMAIL" "CREATOR" "CITE_EXPORT"
                         "BIBLIOGRAPHY" "PRINT_BIBLIOGRAPHY"
                         "LATEX_CLASS" "LATEX_CLASS_OPTIONS" "LATEX_HEADER"
                         "LATEX_HEADER_EXTRA")
                       :test #'string=)
           (reader-heading-setting-kind key))))

(defun export-validate-keywords (records backend
                                 &key fragment-p ancestry referenced-keywords)
  (let ((accepted
          (export-resolved-string-set
           (or ancestry (export-backend-ancestry backend))
           #'%export-backend-descriptor-accepted-keywords)))
    (dolist (record records)
      (let ((key (second record))
            (source (first record)))
        (cond
          ((or (member key accepted :test #'string-equal)
               (string= key "SETUPFILE")
               (reader-heading-setting-kind key)
               (and referenced-keywords
                    (gethash key referenced-keywords))
               (some (lambda (descriptor)
                       (eq (%export-backend-descriptor-name descriptor) :org))
                     (or ancestry (export-backend-ancestry backend))))
           (when (and fragment-p
                      (export-global-keyword-p key)
                      (not (string= key "STARTUP")))
             (export-unsupported-syntax
              backend source (export-source-position source)
              :fragment-keyword-scope
              "Global export keywords in fragments are unsupported")))
          (t
           (export-unsupported-syntax backend source (export-source-position source)
                                      :unknown-keyword
                                      "Unknown export keyword")))))))
(defun export-macro-keyword-reference-set (document macros cache)
  (let ((limits (document-limits document)))
    (multiple-value-bind (references present-p) (gethash document cache)
      (if present-p
          references
          (setf (gethash document cache)
                (when (eq (getf (gethash "keyword" macros) :builtin) :keyword)
                  (let ((references (make-hash-table :test #'equal))
                        (visited (make-hash-table :test #'equal))
                        (template-cache (gethash macros cache)))
                    (unless template-cache
                      (setf template-cache (make-hash-table :test #'equal)
                            (gethash macros cache) template-cache
                            (gethash :characters template-cache) 0
                            (gethash :nodes template-cache) 0))
                    (labels
                        ((template-document (name)
                           (multiple-value-bind (cached present-p)
                               (gethash name template-cache)
                             (if present-p
                                 (unless (eq cached :not-static) cached)
                                 (let ((definition (gethash name macros)))
                                   (if (and (getf definition :source)
                                            (not (getf definition :function-p)))
                                       (let* ((template (getf definition :template))
                                              (parsed-characters
                                                (+ (gethash :characters template-cache 0)
                                                   (length template)))
                                              (parsed-nodes
                                                (gethash :nodes template-cache 0)))
                                         (check-limit limits :max-input-length
                                                      parsed-characters)
                                         (let* ((node-budget
                                                  (- (limit-value
                                                      limits :max-node-count)
                                                     parsed-nodes))
                                                (parsed-document
                                                  (handler-case
                                                      (parse-org
                                                       template
                                                       :source-name
                                                       (document-source-name document)
                                                       :limits
                                                       (export-limits-with-node-budget
                                                        limits node-budget))
                                                    (org-resource-limit-error (condition)
                                                      (if (eq
                                                           (org-resource-limit-error-limit-name
                                                            condition)
                                                           :max-node-count)
                                                          (error
                                                           'org-resource-limit-error
                                                           :message
                                                           "Resource limit exceeded"
                                                           :limit-name :max-node-count
                                                           :limit
                                                           (limit-value
                                                            limits :max-node-count)
                                                           :actual
                                                           (+ parsed-nodes
                                                              (org-resource-limit-error-actual
                                                               condition)))
                                                          (error condition)))))
                                                (actual-nodes
                                                  (export-node-count
                                                   (document-root parsed-document)))
                                                (total-nodes
                                                  (+ parsed-nodes actual-nodes)))
                                           (check-limit limits :max-node-count
                                                        total-nodes)
                                           (setf (gethash :characters template-cache)
                                                 parsed-characters
                                                 (gethash :nodes template-cache)
                                                 total-nodes
                                                 (gethash name template-cache)
                                                 parsed-document)
                                           parsed-document))
                                       (progn
                                         (setf (gethash name template-cache)
                                               :not-static)
                                         nil))))))
                         (scan-template (name arguments depth active-macros)
                           (let ((visit-key
                                     (list name arguments depth active-macros)))
                               (unless (gethash visit-key visited)
                                 (setf (gethash visit-key visited) t)
                                 (let ((parsed-document
                                         (template-document name)))
                                   (when parsed-document
                                     (map-nodes
                                      (lambda (node)
                                        (scan-node node arguments t depth
                                                   (cons name active-macros)))
                                      (document-root parsed-document)))))))
                         (scan-node (node template-arguments template-p depth active-macros)
                           (when (eq (node-type node) :macro)
                             (let* ((name
                                      (string-downcase
                                       (or (node-property node :key) "")))
                                    (next-depth (1+ depth))
                                    (arguments
                                      (if template-p
                                          (mapcar
                                           (lambda (argument)
                                             (export-substitute-macro
                                              (or argument "") template-arguments))
                                           (node-property node :args))
                                          (node-property node :args))))
                               (unless (member name active-macros :test #'string=)
                                 (export-check-expansion-depth next-depth limits)
                                 (if (string= name "keyword")
                                     (let ((key (first arguments)))
                                       (when (and (stringp key)
                                                  (plusp (length key)))
                                         (setf (gethash (string-upcase key)
                                                        references)
                                               t)))
                                     (scan-template name arguments next-depth
                                                    active-macros)))))))
                      (map-nodes
                       (lambda (node)
                         (scan-node node nil nil 0 nil))
                       (document-root document))
                      references))))))))

(defun export-option-selects-name-p (value name)
  (if (eq (first value) :exclude)
      (not (member name (rest value) :test #'string-equal))
      (member name (rest value) :test #'string-equal)))

(defun export-option-pruned-p (node options)
  (let* ((type (node-type node))
         (properties (assoc :properties options))
         (drawers (assoc :drawers options)))
    (or (and (eq type :clock) (assoc :clock options)
             (not (cdr (assoc :clock options))))
        (and (eq type :planning) (assoc :planning options)
             (not (cdr (assoc :planning options))))
        (and (eq type :statistics-cookie) (assoc :statistics-cookies options)
             (not (cdr (assoc :statistics-cookies options))))
        (and (eq type :inlinetask) (assoc :inline-tasks options)
             (not (cdr (assoc :inline-tasks options))))
        (and (member type '(:latex-environment :latex-fragment) :test #'eq)
             (assoc :latex options)
             (not (cdr (assoc :latex options))))
        (and (member type '(:footnote-reference :footnote-definition) :test #'eq)
             (assoc :footnotes options)
             (not (cdr (assoc :footnotes options))))
        (and (eq type :drawer) drawers
             (not (let ((value (cdr drawers)))
                    (or (eq value t)
                        (and (consp value)
                             (export-option-selects-name-p
                              value (node-property node :drawer-name)))))))
        (and (eq type :property-drawer) properties
             (not (let ((value (cdr properties)))
                    (or (eq value t)
                        (and (consp value)
                             (some (lambda (child)
                                     (member (node-property child :key)
                                             (rest value)
                                             :test #'string-equal))
                                   (node-children node))))))))))

(defun export-heading-pruned-p (node options)
  (let ((archive (assoc :arch options))
        (tasks (assoc :tasks options))
        (todo-keyword (node-property node :todo-keyword))
        (todo-type (node-property node :todo-type)))
    (or (and archive
             (node-property node :archivedp)
             (null (cdr archive)))
        (and tasks todo-keyword
             (let ((selection (cdr tasks)))
               (cond ((null selection) t)
                     ((eq selection :todo) (eq todo-type :done))
                     ((eq selection :done) (eq todo-type :todo))
                     ((consp selection)
                      (not (export-option-selects-name-p selection todo-keyword)))
                     (t nil)))))))

(defun export-prepare (document backend &key
                                include-resolver allow-raw-html allow-raw-latex
                                context filter-context callback-registry)
  "Prepare a private export view without serializing or modifying DOCUMENT."
  (unless (document-p document)
    (error 'type-error :datum document :expected-type 'document))
  (unless (export-backend-p backend)
    (export-error backend :unknown-backend nil "Unknown export backend"))
  (unless (or (null include-resolver) (functionp include-resolver))
    (error 'type-error :datum include-resolver :expected-type '(or null function)))
  (progn
    (unless (member allow-raw-html '(nil t))
      (error 'type-error :datum allow-raw-html :expected-type 'boolean))
    (unless (member allow-raw-latex '(nil t))
      (error 'type-error :datum allow-raw-latex :expected-type 'boolean))
    (unless (or (null callback-registry)
                (callback-registry-p callback-registry))
      (error 'type-error :datum callback-registry
             :expected-type '(or null callback-registry))))
  (let* ((effective-context (or context (make-export-context)))
         (effective-callback-registry
          (or callback-registry (make-callback-registry)))
         (root (document-root document))
         (ancestry (if filter-context
                       (%export-render-context-ancestry filter-context)
                     (nth-value 1 (export-registry-snapshot backend))))
         (limits (document-limits document))
         (keyword-reference-cache (make-hash-table :test #'eq))
         (macro-counters (make-hash-table :test #'equal)))
    (unless root
      (error 'type-error :datum root :expected-type 'node))
    (let ((expanded-node-count (export-node-count root))
          (expanded-character-count 0))
      (check-limit limits :max-export-expanded-nodes expanded-node-count)
      (multiple-value-bind (metadata options select-active-p select-tags exclude-tags
                                     macros)
          (let ((keyword-records nil))
            (multiple-value-setq (keyword-records expanded-node-count
                                                  expanded-character-count)
                                 (export-setupfile-keyword-records
                                  document
                                  (if filter-context
                                      (%export-render-context-backend filter-context)
                                      backend)
                                  include-resolver limits expanded-node-count
                                  expanded-character-count))
            (export-document-settings document backend effective-context
                                      filter-context keyword-records))
        (labels
            ((account-tree (tree-root)
                           (map-nodes
                            (lambda (node)
                              (declare (ignore node))
                              (let ((actual (1+ expanded-node-count)))
                                (check-limit limits :max-export-expanded-nodes actual)
                                (setf expanded-node-count actual)))
                            tree-root))
             (account-expanded-length (length)
                                      (let ((actual (+ expanded-character-count length)))
                                        (check-limit limits :max-export-expanded-characters actual)
                                        (setf expanded-character-count actual)))
             (account-expanded-text (text)
                                    (account-expanded-length (length text)))
             (parse-fragment (text source-name selected-scope depth element-depth
                                   active-includes active-macros &optional unescape-code-p)
                             (let* ((remaining-nodes
                                     (- (limit-value limits :max-export-expanded-nodes)
                                        expanded-node-count))
                                    (source-node-limit (limit-value limits :max-node-count))
                                    (export-node-limit-p (<= remaining-nodes source-node-limit))
                                    (fragment-limits
                                     (export-limits-with-node-budget
                                      limits (min remaining-nodes source-node-limit)))
                                    (fragment
                                     (handler-case
                                         (parse-org text :source-name source-name
                                                    :limits fragment-limits)
                                       (org-resource-limit-error (condition)
                                                                 (if (and export-node-limit-p
                                                                          (eq (org-resource-limit-error-limit-name condition)
                                                                              :max-node-count))
                                                                     (error 'org-resource-limit-error
                                                                            :message "Resource limit exceeded"
                                                                            :limit-name :max-export-expanded-nodes
                                                                            :limit (limit-value
                                                                                    limits :max-export-expanded-nodes)
                                                                            :actual (+ expanded-node-count
                                                                                       (org-resource-limit-error-actual
                                                                                        condition)))
                                                                   (error condition)))))
                                    (fragment-root (document-root fragment)))
                               (when unescape-code-p
                                 (map-nodes
                                  (lambda (node)
                                    (when (member (node-type node) '(:src-block :export-block)
                                                  :test #'eq)
                                      (setf (node-property node :value)
                                            (reader-blocks-example-value
                                             (or (node-property node :value) "")))))
                                  fragment-root))
                               (account-tree fragment-root)
                               (prepare-siblings (node-children fragment-root) fragment
                                                 selected-scope depth element-depth
                                                 active-includes active-macros t)))
             (prepare-include (node source-document selected-scope depth element-depth
                                    active-includes active-macros)
                              (let* ((spec (export-include-spec
                                            (node-property node :value) node backend))
                                     (path (getf spec :path))
                                     (next-depth (1+ depth)))
                                (when (member path active-includes :test #'string=)
                                  (export-error backend :include-cycle node
                                                "Recursive include path"))
                                (unless include-resolver
                                  (export-error backend :missing-include-resolver node
                                                "Include requires an explicit resolver"))
                                (export-check-expansion-depth next-depth limits)
                                (let* ((source-name (document-source-name source-document))
                                       (text (funcall include-resolver
                                                      (copy-seq path)
                                                      (export-copy-source-name source-name))))
                                  (unless (stringp text)
                                    (export-error backend :invalid-include-result node
                                                  "Include resolver must return a string"))
                                  (account-expanded-text text)
                                  (let* ((prepared-text
                                          (export-include-content text path spec node backend limits))
                                         (added-length
                                          (max 0 (- (length prepared-text) (length text)))))
                                    (account-expanded-length added-length)
                                    (parse-fragment prepared-text path selected-scope next-depth
                                                    element-depth (cons path active-includes)
                                                    active-macros
                                                    (member (getf spec :wrapper) '(:src :export)
                                                            :test #'eq))))))
             (prepare-macro (node source-document selected-scope depth
                                  element-depth active-includes active-macros)
                            (let* ((key (string-downcase (node-property node :key)))
                                   (definition (gethash key macros))
                                   (next-depth (1+ depth)))
                              (unless definition
                                (export-unsupported-syntax
                                 backend node (export-source-position node) :unknown-macro
                                 "Unknown macro"))
                              (when (member key active-macros :test (function string=))
                                (export-unsupported-syntax
                                 backend node (export-source-position node) :recursive-macro
                                 "Recursive macro expansion"))
                              (export-check-expansion-depth next-depth limits)
                              (let* ((arguments (node-property node :args))
                                     (builtin (if (getf definition :function-p)
                                                  :function-macro
                                                (getf definition :builtin)))
                                     (direct-p
                                      (member builtin
                                              (list :function-macro :keyword :time :modification-time :property :n)
                                              :test (function eq)))
                                     (template
                                      (case builtin
                                        (:keyword
                                         (let ((keyword (first arguments)))
                                           (if keyword
                                               (multiple-value-bind (value present-p source)
                                                   (export-single-keyword-value
                                                    (getf definition :records)
                                                    (string-upcase keyword) backend :collect)
                                                 (declare (ignore source))
                                                 (if present-p value ""))
                                             "")))
                                        (:email
                                         (multiple-value-bind (value present-p source)
                                             (export-single-keyword-value
                                              (getf definition :records) "EMAIL" backend :first)
                                           (declare (ignore source))
                                           (if present-p value "")))
                                        ((:title :author :date)
                                         (getf definition :value))
                                        ((:input-file :time :modification-time :property :n)
                                         (export-macro-runtime-value
                                          builtin arguments node source-document definition
                                          metadata macro-counters backend))
                                        (otherwise
                                         (if (eq builtin :function-macro)
                                             (export-evaluate-function-macro
                                              definition key arguments effective-context
                                              effective-callback-registry)
                                           (getf definition :template)))))
                                     (expanded-length
                                      (if direct-p
                                          (length template)
                                        (export-macro-expanded-length template arguments)))
                                     (text
                                      (progn
                                        (account-expanded-length expanded-length)
                                        (if direct-p
                                            template
                                          (export-substitute-macro template arguments)))))
                                (let ((fragment-views
                                       (parse-fragment
                                        text
                                        (document-source-name source-document)
                                        selected-scope next-depth (1+ element-depth)
                                        active-includes
                                        (cons key active-macros))))
                                  (values
                                   (list (%make-export-view
                                          :node node :children fragment-views
                                          :payload (list :expanded-text text)
                                          :source-document source-document))
                                   nil)))))
             (prepare-title-macros (node source-document selected-scope depth
                                         element-depth active-includes active-macros)
                                   (loop for segment in (node-property node :title)
                                         when (and (node-p segment)
                                                   (eq (node-type segment) :macro))
                                         when (eq :default (export-resolved-node-policy ancestry (node-type segment)))
                                         collect
                                         (progn
                                           (check-limit limits :max-element-depth element-depth)
                                           (multiple-value-bind (views descendant-p)
                                               (prepare-macro segment source-document selected-scope
                                                              depth element-depth active-includes
                                                              active-macros)
                                             (declare (ignore descendant-p))
                                             (cons segment views)))))
             (prepare-node (node source-document selected-scope depth element-depth
                                 active-includes active-macros fragment-p)
                           (check-limit limits :max-element-depth element-depth)
                           (let* ((type (node-type node))
                                  (policy (export-resolved-node-policy ancestry type)))
                             (cond
                              ((node-property node :unclosed-drawer)
                               (let* ((text (concatenate (quote string) "x" (node-text node)))
                                      (views (parse-fragment text (document-source-name source-document)
                                                             selected-scope depth (1+ element-depth)
                                                             active-includes active-macros))
                                      (first-text (find-if (lambda (candidate)
                                                             (and (eq (node-type candidate) :plain-text)
                                                                  (eql (node-begin candidate) 0)))
                                                           (mapcar (function export-view-node) (export-collect-views views)))))
                                 (when first-text (incf (%node-begin first-text)))
                                 (values views nil)))
                              ((export-option-pruned-p node options)
                               (values nil nil))
                              ((and (member type '(:headline :inlinetask) :test #'eq)
                                    (export-heading-pruned-p node options))
                               (values nil nil))
                              ((member type '(:headline :inlinetask) :test #'eq)
                               (let* ((tags (effective-heading-tags source-document node))
                                      (excluded-p (export-tag-intersection-p tags exclude-tags))
                                      (archive-headline-only-p
                                       (and (node-property node :archivedp)
                                            (eq (cdr (assoc :arch options)) :headline))))
                                 (if excluded-p
                                     (values nil nil)
                                   (let* ((selected-here-p
                                           (and select-active-p
                                                (export-tag-intersection-p tags select-tags)))
                                          (nested-scope (or selected-scope selected-here-p))
                                          (title-macros
                                           (unless (eq policy :prune-children)
                                             (prepare-title-macros
                                              node source-document nested-scope depth
                                              (1+ element-depth) active-includes
                                              active-macros))))
                                     (multiple-value-bind
                                         (children selected-descendant-p)
                                         (if archive-headline-only-p
                                             (values nil nil)
                                           (if (eq policy :prune-children)
                                               (values nil nil)
                                             (prepare-siblings
                                              (node-children node) source-document
                                              nested-scope depth (1+ element-depth)
                                              active-includes
                                              active-macros fragment-p)))
                                       (if (or (not select-active-p) nested-scope
                                               selected-descendant-p)
                                           (values
                                            (list (%make-export-view
                                                   :node node :children children
                                                   :payload (list :selected selected-here-p
                                                                  :title-macros title-macros)
                                                   :source-document source-document))
                                            (or selected-here-p selected-descendant-p))
                                         (values nil nil)))))))
                              ((and select-active-p (not selected-scope))
                               (values nil nil))
                              ((and (eq type :keyword)
                                    (string= (node-property node :key) "INCLUDE"))
                               (if (eq policy :default)
                                   (prepare-include node source-document selected-scope depth
                                                    element-depth
                                                    active-includes active-macros)
                                 (values
                                  (list (%make-export-view
                                         :node node :children nil
                                         :source-document source-document))
                                  nil)))
                              ((eq type :keyword)
                               (if (and (consp policy) (eq (car policy) :unsupported))
                                   (values
                                    (list (%make-export-view
                                           :node node :children nil
                                           :source-document source-document))
                                    nil)
                                 (let ((key (string-upcase
                                             (or (node-property node :key) ""))))
                                   (export-validate-keywords
                                    (list (list node key (or (node-property node :value) "")))
                                    backend :fragment-p fragment-p :ancestry ancestry
                                    :referenced-keywords
                                    (export-macro-keyword-reference-set
                                     source-document macros keyword-reference-cache))
                                   (if (or
                                        (member key
                                                (export-resolved-string-set
                                                 ancestry
                                                 #'%export-backend-descriptor-retained-keywords)
                                                :test #'string-equal)
                                        (and (some (lambda (descriptor)
                                                     (eq (%export-backend-descriptor-name descriptor) :org))
                                                   (or ancestry (export-backend-ancestry backend)))
                                             (not (member key
                                                          (export-resolved-string-set
                                                           ancestry
                                                           #'%export-backend-descriptor-accepted-keywords)
                                                          :test #'string-equal))))
                                       (values
                                        (list (%make-export-view
                                               :node node :children nil
                                               :source-document source-document))
                                        nil)
                                     (values nil nil)))))
                              ((eq type :macro)
                               (if (eq policy :default)
                                   (prepare-macro node source-document selected-scope depth
                                                  element-depth
                                                  active-includes active-macros)
                                 (values
                                  (list (%make-export-view
                                         :node node :children nil
                                         :source-document source-document))
                                  nil)))
                              (t
                               (let ((children
                                      (unless (and (eq policy :prune-children)
                                                   (not (and (eq type :property-drawer)
                                                             (cdr (assoc :properties options)))))
                                        (nth-value
                                         0 (prepare-siblings
                                            (node-children node) source-document
                                            selected-scope depth (1+ element-depth)
                                            active-includes
                                            active-macros fragment-p)))))
                                 (if (and (eq type :paragraph) (eq backend :ascii))
                                     (let ((views nil)
                                           (segment nil)
                                           (split-p nil))
                                       (dolist (child children)
                                         (let* ((macro-node
                                                  (%export-view-node child))
                                                (expanded-text
                                                  (getf (%export-view-payload child)
                                                        :expanded-text))
                                                (macro-document
                                                  (node-document macro-node))
                                                (text
                                                  (and macro-document
                                                       (document-text
                                                        macro-document)))
                                                (start (node-begin macro-node))
                                                (end (node-end macro-node))
                                                (empty-line-p
                                                  (and
                                                   (eq (node-type macro-node) :macro)
                                                   (notany
                                                    (lambda (character)
                                                      (not (export-whitespace-p
                                                            character)))
                                                    expanded-text)
                                                   text
                                                   (integerp start)
                                                   (integerp end)
                                                   (<= 0 start end (length text))
                                                   (let* ((line-start
                                                            (1+ (or
                                                                 (position
                                                                  #\Newline text
                                                                  :end start
                                                                  :from-end t)
                                                                 -1)))
                                                          (line-end
                                                            (or
                                                             (position
                                                              #\Newline text
                                                              :start end)
                                                             (length text))))
                                                     (and
                                                      (loop for position from
                                                            line-start below start
                                                            always
                                                            (export-whitespace-p
                                                             (char text position)))
                                                      (not (position-if-not
                                                            (function export-whitespace-p)
                                                            text
                                                            :start end
                                                            :end line-end)))))))
                                           (if empty-line-p
                                               (progn
                                                 (setf split-p t)
                                                 (when segment
                                                   (push
                                                    (%make-export-view
                                                     :node node
                                                     :children (nreverse segment)
                                                     :source-document source-document)
                                                    views)
                                                   (setf segment nil)))
                                               (push child segment))))
                                       (when segment
                                         (push
                                          (%make-export-view
                                           :node node
                                           :children (nreverse segment)
                                           :source-document source-document)
                                          views))
                                       (values
                                        (if split-p
                                            (nreverse views)
                                            (list
                                             (%make-export-view
                                              :node node :children children
                                              :source-document source-document)))
                                        nil))
                                     (values
                                      (list
                                       (%make-export-view
                                        :node node :children children
                                        :source-document source-document))
                                      nil)))))))
             (prepare-siblings (nodes source-document selected-scope depth
                                      element-depth active-includes active-macros
                                      fragment-p)
                               (let ((remaining nodes)
                                     (views nil)
                                     (selected-descendant-p nil))
                                 (loop while remaining
                                       for node = (pop remaining)
                                       do (cond
                                           ((eq (node-type node) :src-block)
                                            (check-limit limits :max-element-depth element-depth)
                                            (let* ((policy
                                                    (export-resolved-node-policy
                                                     ancestry (node-type node)))
                                                   (requested-mode
                                                    (unless (and (consp policy)
                                                                 (eq (car policy) :unsupported))
                                                      (export-src-export-mode node backend)))
                                                   (results-node (first remaining))
                                                   (adjacent-p
                                                    (export-results-adjacent-p
                                                     node results-node))
                                                   (result-views nil))
                                              ;; Org drops adjacent results that the
                                              ;; mode does not export, so they must not
                                              ;; contribute footnotes or selection.
                                              (when (and (not (eq policy :prune-children))
                                                         adjacent-p
                                                         (member requested-mode
                                                                 '(:results :both)
                                                                 :test #'eq))
                                                (multiple-value-bind (prepared descendant-p)
                                                    (prepare-node results-node source-document
                                                                  selected-scope depth
                                                                  element-depth
                                                                  active-includes active-macros
                                                                  fragment-p)
                                                  (setf result-views prepared
                                                        selected-descendant-p
                                                        (or selected-descendant-p
                                                            descendant-p))))
                                              (push (%make-export-view
                                                     :node node
                                                     :children result-views
                                                     :payload (and requested-mode
                                                                   (list :exports
                                                                         requested-mode
                                                                         :adjacent-results
                                                                         adjacent-p))
                                                     :source-document source-document)
                                                    views)
                                              (when adjacent-p
                                                (pop remaining))))
                                           (t
                                            (multiple-value-bind (prepared descendant-p)
                                                (prepare-node node source-document selected-scope
                                                              depth element-depth
                                                              active-includes active-macros
                                                              fragment-p)
                                              (dolist (view prepared)
                                                (push view views))
                                              (setf selected-descendant-p
                                                    (or selected-descendant-p descendant-p))))))
                                 (values (nreverse views) selected-descendant-p))))
          (let* ((source-name (document-source-name document))
                 (active-includes (if (stringp source-name)
                                      (list source-name)
                                    nil))
                 (root-views
                  (prepare-siblings (node-children root) document
                                    (not select-active-p) 0 1
                                    active-includes nil nil)))
            (when filter-context
              (setf (%export-render-context-options filter-context) options
                    (%export-render-context-root-views filter-context) root-views)
              (let ((preparation
                     (%export-render-context-preparation filter-context)))
                (when (export-preparation-p preparation)
                  (setf (export-preparation-document preparation) document
                        (export-preparation-backend preparation) backend
                        (export-preparation-metadata preparation) metadata
                        (export-preparation-options preparation) options
                        (export-preparation-root-views preparation) root-views)))
              (setf root-views
                    (export-apply-filter-stage
                     (%export-render-context-backend filter-context)
                     :parse-tree root-views filter-context
                     :validator
                     (lambda (filtered-views)
                       (export-validate-filtered-root-views filtered-views limits))
                     :expected-type 'list))
              (setf (%export-render-context-root-views filter-context) root-views))
            (let ((preparation
                   (%make-export-preparation
                    :document document :backend backend :metadata metadata :options options
                    :root-views root-views :toc (export-collect-toc root-views options)
                    :footnotes (export-collect-footnotes root-views backend)
                    :allow-raw-html allow-raw-html
                    :allow-raw-latex allow-raw-latex)))
              (when filter-context
                (setf (%export-render-context-root-views filter-context) root-views
                      (%export-render-context-toc filter-context)
                      (export-preparation-toc preparation)
                      (%export-render-context-footnotes filter-context)
                      (export-preparation-footnotes preparation)
                      (%export-render-context-preparation filter-context) preparation)
                (let ((*export-current-export-phase* :body))
                  (export-initialize-render-states filter-context)))
              preparation)))))))

(defun export-collect-views (views)
  (labels ((collect (view)
             (cons view
                   (mapcan #'collect (export-view-children view)))))
    (mapcan #'collect views)))

(defun export-collect-footnotes (views backend)
  (let ((definitions (make-hash-table :test #'equal))
        (numbers (make-hash-table :test #'equal))
        (ordered nil)
        (next-number 0)
        (flat-views (export-collect-views views)))
    (dolist (view flat-views)
      (let ((node (export-view-node view)))
        (when (eq (node-type node) :footnote-definition)
          (let ((label (node-property node :label)))
            (when label
              (when (gethash label definitions)
                (export-error backend :duplicate-footnote-definition node
                              "Duplicate footnote definition"))
              (setf (gethash label definitions) view))))))
    (dolist (view flat-views)
      (let* ((node (export-view-node view))
             (label (and (eq (node-type node) :footnote-reference)
                         (node-property node :label))))
        (when label
          (unless (gethash label definitions)
            (export-error backend :unresolved-footnote node
                          "Footnote reference has no selected definition"))
          (unless (gethash label numbers)
            (incf next-number)
            (setf (gethash label numbers) next-number)
            (push (list :label label :number next-number
                        :definition (gethash label definitions))
                  ordered)))))
    (nreverse ordered)))

(defun export-heading-depth-limit (options)
  (let* ((toc (cdr (assoc :toc options)))
         (explicit-toc-depth (and (integerp toc) toc))
         (heading-depth (or (cdr (assoc :heading-depth options)) 6)))
    (min heading-depth (or explicit-toc-depth 6))))

(defun export-collect-toc (views options)
  (let ((toc (if (assoc :toc options)
                 (cdr (assoc :toc options))
                 t))
        (depth-limit (export-heading-depth-limit options)))
    (when (or (eq toc t) (and (integerp toc) (plusp toc)))
      (loop for view in (export-collect-views views)
            for node = (export-view-node view)
            for level = (and (member (node-type node) '(:headline :inlinetask)
                                     :test #'eq)
                             (node-property node :level))
            when (and level (<= level depth-limit))
              collect (list :view view :level level
                            :title (node-property node :raw-value))))))

(defun export-check-expansion-depth (depth limits)
  (check-limit limits :max-export-expansion-depth depth))

(defmethod export-render-preparation ((preparation export-preparation) backend)
  (declare (ignore preparation))
  (export-error backend :unsupported-backend nil
                "No renderer is available for this export backend"))

(progn
  (defvar *export-file-resolver* nil)
  (defvar *export-link-href-function* nil)
  (defvar *export-heading-id-function* nil)
  (defvar *export-body-only* nil)
  (defun export-org (document backend &key
                    include-resolver allow-raw-html allow-raw-latex
                    (output-type :string) stream context callback-registry
                    file-resolver link-href-function heading-id-function body-only)
    "Export DOCUMENT with BACKEND and return its requested output representation.
FILE-RESOLVER receives a path and source name and returns a document, source
string, or NIL. LINK-HREF-FUNCTION receives a file link and its resolved target
or NIL, and returns an href string or NIL for the default. A resolved Org file
uses its HTML path by default; other file links have no default href.
HEADING-ID-FUNCTION receives a headline without CUSTOM_ID and returns an id
string or NIL for the default. It may be called multiple times for a node.
Returned ids, including empty or whitespace-containing strings, are used as
provided; duplicate ids are neither detected nor removed. BODY-ONLY emits an
HTML fragment. Unresolved HTML links signal ORG-LINK-RESOLUTION-ERROR;
CONTINUE-UNRESOLVED-LINK resumes without an href. Links in headings may signal
once for the table of contents and again for the heading."
    (let ((*export-file-resolver* file-resolver)
          (*export-link-href-function* link-href-function)
          (*export-heading-id-function* heading-id-function)
          (*export-body-only* body-only))
      (dolist (callback (list file-resolver link-href-function heading-id-function))
        (unless (or (null callback) (functionp callback))
          (error (quote type-error) :datum callback :expected-type (quote (or null function)))))
      (unless (member body-only (quote (nil t)))
        (error (quote type-error) :datum body-only :expected-type (quote boolean)))
      (let* ((*export-output-check-counts* (make-hash-table))
         (*export-current-export-phase* :input-validation)
         (registry-snapshot
          (progn
            (unless (document-p document)
              (error 'type-error :datum document :expected-type 'document))
            (unless (keywordp backend)
              (error 'type-error :datum backend :expected-type 'keyword))
            (multiple-value-bind (descriptor ancestry)
                (export-registry-snapshot backend)
              (unless descriptor
                (export-error backend :unknown-backend nil "Unknown export backend"))
              (unless (or (null include-resolver) (functionp include-resolver))
                (error 'type-error :datum include-resolver
                       :expected-type '(or null function)))
              (list descriptor ancestry))))
         (descriptor (first registry-snapshot))
         (ancestry (second registry-snapshot))
         (root-descriptor (first ancestry))
         (preparation-backend
          (if (%export-backend-descriptor-builtin-p root-descriptor)
              (%export-backend-descriptor-name root-descriptor)
            :html))
         (caller-context (or context (make-export-context)))
         (render-context
          (%make-export-render-context
                :backend backend :document document
                :metadata nil :options nil :limits nil
                :root-views nil :toc nil :footnotes nil
                :preparation
                (%make-export-preparation
                 :allow-raw-html allow-raw-html
                 :allow-raw-latex allow-raw-latex)
                :raw-output-options
                (%export-backend-descriptor-raw-output-options descriptor)
                :extensions nil :ancestry ancestry
                :owner-backend backend :state nil :states nil))
         (preparation
          (let ((*export-requested-backend* backend))
            (export-prepare document preparation-backend
                            :include-resolver include-resolver
                            :allow-raw-html allow-raw-html
                            :allow-raw-latex allow-raw-latex
                            :context caller-context
                            :callback-registry callback-registry
                            :filter-context render-context)))
         (initialized-render-context
          (progn
            (when (%export-backend-descriptor-builtin-p root-descriptor)
              (let ((*export-current-export-phase* :preparation))
                (dolist (view
                         (export-collect-views
                          (export-preparation-root-views preparation)))
                  (let* ((node (export-view-node view))
                         (policy
                          (export-resolved-node-policy ancestry
                                                       (node-type node))))
                    (when (and (consp policy)
                               (eq (car policy) :unsupported))
                      (export-unsupported-syntax
                       backend node (node-begin node)
                       (getf (cdr policy) :feature)
                       (getf (cdr policy) :message)))))))
            render-context))
         (text
          (let ((*export-requested-backend* backend))
            (let* ((renderer-and-owner
                      (multiple-value-list
                       (export-render-context-renderer
                        initialized-render-context)))
                     (preamble-and-owner
                      (multiple-value-list
                       (export-render-context-preamble-renderer
                        initialized-render-context)))
                     (trailer-and-owner
                      (multiple-value-list
                       (export-render-context-trailer-renderer
                        initialized-render-context)))
                     (preamble-context
                      (and (first preamble-and-owner)
                           (export-context-for-owner
                            initialized-render-context
                            (second preamble-and-owner))))
                     (preamble
                      (export-run-renderer-stage
                       (first preamble-and-owner) preamble-context ""
                       (document-limits document) backend
                       :preamble
                       :kind :native-write))
                     (body-context
                      (export-context-for-owner
                            initialized-render-context
                            (second renderer-and-owner)))
                     (body
                      (let ((*export-current-export-phase* :body)
                            (*export-current-output-offset*
                             (length preamble)))
                        (export-check-output-stage
                         (export-check-render-string
                          (funcall (first renderer-and-owner) body-context))
                         (document-limits document) backend :body
                         :base-offset (length preamble)
                         :kind :native-write)))
                     (body
                      (export-run-filter-stage
                       backend :body body initialized-render-context
                       (document-limits document) :body
                       :base-offset (length preamble)))
                     (trailer-context
                      (and (first trailer-and-owner)
                           (export-context-for-owner
                            initialized-render-context
                            (second trailer-and-owner))))
                     (trailer
                      (export-run-renderer-stage
                       (first trailer-and-owner) trailer-context ""
                       (document-limits document) backend
                       :trailer
                       :base-offset (+ (length preamble) (length body))
                       :kind :native-write))
                     (template-and-owner
                      (multiple-value-list
                       (export-render-context-template
                        initialized-render-context)))
                     (template-context
                      (and (first template-and-owner)
                           (export-context-for-owner
                            initialized-render-context
                            (second template-and-owner))))
                     (output
                      (export-run-renderer-stage
                       (and (first template-and-owner)
                            (lambda (ignored-context)
                              (declare (ignore ignored-context))
                              (funcall (first template-and-owner)
                                       template-context preamble body trailer)))
                       initialized-render-context
                       (concatenate 'string preamble body trailer)
                       (document-limits document) backend :template)))
                (export-run-filter-stage
                 backend :final-output output initialized-render-context
                 (document-limits document) :final-output)))))
    (export-write-output text (document-limits document) output-type
                         :stream stream :backend backend)))))
