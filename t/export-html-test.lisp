;;;; t/export-html-test.lisp
(in-package #:cl-org-kit/test)

(defun export-html-test-script-spaces (option script)
  (dolist (case (list (list "[[https://example.org][x_y z]]" (format nil ">x~A z</a>" script))
                      (list "*x_y z*" (format nil "<b>x~A z</b>" script))
                      (list "| x_y z |" (format nil ">x~A z</th>" script))
                      (list (format nil "#+BEGIN_VERSE~%x_y z~%#+END_VERSE") (format nil "x~A z" script))
                      (list (format nil "ref [fn:n]~%~%[fn:n] x_y z~%") (format nil "x~A z" script))))
    (let ((output (export-org (parse-org (format nil "#+OPTIONS: ^:~A toc:nil~%~A~%" option (first case)))
                              :html :body-only t)))
      (expect (search (second case) output) :to-be-truthy))))

(describe "HTML spaces after scripts"
  (it "preserves spaces with braced-only scripts"
    (with-soft-assertions (export-html-test-script-spaces "{}" "_y")))
  (it "preserves spaces with all scripts"
    (with-soft-assertions (export-html-test-script-spaces "t" "<sub>y</sub>"))))
(describe "description list separators"
  (it "keeps colons inside ordinary list items"
    (handler-bind ((org-link-resolution-error
                     (lambda (condition)
                       (declare (ignore condition))
                       (invoke-restart (quote continue-unresolved-link)))))
      (dolist (case (list (list "- [[../reference/checks.org::*Heading][Label]]" "<ul")
                          (list "1. [[file:../index.org::*Status][Home]]" "<ol")
                          (list "5. Cross-feature =package::symbol= references" "<ol")
                          (list "- a:: b" "<ul") (list "- a ::b" "<ul")
                          (list "- :: b" "<ul") (list "-  :: b" "<ul")
                          (list "- ::" "<ul")))
        (let* ((source (format nil "~A~%" (first case)))
               (html (export-org (parse-org source) :html :body-only t))
               (roundtrip (export-org (parse-org source) :org :body-only t))
               (again (export-org (parse-org roundtrip) :html :body-only t)))
          (expect (search (second case) html) :to-be-truthy)
          (expect (search "<ul" again) :to-be-truthy)
          (expect (search (subseq (first case) (1+ (position #\Space (first case)))) roundtrip)
                  :to-be-truthy)
          (expect (search "<dl" html) :to-be nil)
          (expect (search "<dl" again) :to-be nil)))))
  (it "recognizes whitespace delimited tags including links"
    (handler-bind ((org-link-resolution-error
                     (lambda (condition)
                       (declare (ignore condition))
                       (invoke-restart (quote continue-unresolved-link)))))
      (dolist (input (list "- a :: b" "- a ::" (format nil "- a~C::~Cb" #\Tab #\Tab)
                           "- [[file:a.org::*h][t]] :: 説明"))
        (let* ((source (format nil "~A~%" input))
               (html (export-org (parse-org source) :html :body-only t))
               (roundtrip (export-org (parse-org source) :org :body-only t))
               (again (export-org (parse-org roundtrip) :html :body-only t)))
          (expect (search "<dl" html) :to-be-truthy)
          (expect (search "<dt>" html) :to-be-truthy)
          (expect (search "<dl" again) :to-be-truthy)
          (expect (search "<dt>" again) :to-be-truthy)
          (when (search "[[" input)
            (expect (search "[[file:a.org::*h][t]] :: 説明" roundtrip)
                    :to-be-truthy)))))))

(describe "Disabled scripts containing markup"
  (it "retains formatting inside literal braces"
    (let ((output (export-org (parse-org (format nil "#+OPTIONS: ^:nil~%a_{*bold*}~%"))
                              :html :body-only t)))
      (expect (search "a_{<b>bold</b>}" output) :to-be-truthy))))

(describe "Subscript export options"
  (it "respects each mode in headings, paragraphs, and link descriptions"
    (dolist (case (list (list "^:{}" "days_from_civil a_{b} x^{2} a^b"
                              "days_from_civil a<sub>b</sub> x<sup>2</sup> a^b")
                        (list "^:nil" "days_from_civil a_{b} x^{2} a^b"
                              "days_from_civil a_{b} x^{2} a^b")
                        (list "^:t" "days_from_civil a_{b} x^{2} a^b"
                              "days<sub>from</sub><sub>civil</sub> a<sub>b</sub> x<sup>2</sup> a<sup>b</sup>")
                        (list "" "days_from_civil a_{b} x^{2} a^b"
                              "days<sub>from</sub><sub>civil</sub> a<sub>b</sub> x<sup>2</sup> a<sup>b</sup>")))
      (destructuring-bind (option input expected) case
        (let ((output (export-org
                       (parse-org (format nil "#+OPTIONS: toc:nil ~A~%* ~A~%~%~A~%~%[[https://example.org][days_from_civil]]~%~%=~A= ~~~A~~~%~%" option input input input input))
                       :html :body-only t)))
          (expect (search (format nil "~A</h2>" expected) output) :to-be-truthy)
          (expect (search (format nil "<p>~%~A~%</p>" expected) output) :to-be-truthy)
          (expect (search (format nil ">~A</a>" (subseq expected 0 (position #\Space expected))) output)
                  :to-be-truthy)
          (expect (length (loop with needle = (format nil "<code>~A</code>" input)
                                with start = 0 for found = (search needle output :start2 start)
                                while found collect found do (setf start (+ found (length needle)))))
                  :to-be 2))))))

(defstruct export-html-test-node type value attributes children)

(defun export-html-test-read-file (relative-path)
  (uiop:read-file-string
   (asdf:system-relative-pathname "cl-org-kit" relative-path)))

(defun export-html-test-normalize-newlines (text)
  (with-output-to-string (output)
    (loop with position = 0
          while (< position (length text))
          for character = (char text position)
          do (if (and (char= character #\Return)
                      (< (1+ position) (length text))
                      (char= (char text (1+ position)) #\Newline))
                 (progn
                   (write-char #\Newline output)
                   (incf position 2))
                 (progn
                   (write-char character output)
                   (incf position))))))

(defun export-html-test-space-p (character)
  (member character '(#\Space #\Tab #\Newline #\Return #\Page)
          :test #'char=))

(defun export-html-test-whitespace-only-p (text)
  (and (stringp text)
       (every #'export-html-test-space-p text)))

(defun export-html-test-find-tag-end (text start)
  (loop with quote = nil
        for position from start below (length text)
        for character = (char text position)
        do (cond
             (quote
              (when (char= character quote)
                (setf quote nil)))
             ((member character (list (code-char 34) (code-char 39)) :test #'char=)
              (setf quote character))
             ((char= character #\>) (return position)))
        finally (return nil)))

(defun export-html-test-parse-start-tag (text start end)
  (let* ((content (subseq text start end))
         (trimmed (string-right-trim
                   '(#\Space #\Tab #\Newline #\Return) content))
         (self-closing-p
           (and (plusp (length trimmed))
                (char= (char trimmed (1- (length trimmed))) #\/)))
         (content (if self-closing-p
                      (subseq trimmed 0 (1- (length trimmed)))
                      trimmed))
         (position 0)
         (length (length content)))
    (labels ((skip-space ()
               (loop while (and (< position length)
                                (export-html-test-space-p
                                 (char content position)))
                     do (incf position)))
             (scan-name ()
               (let ((start position))
                 (loop while (and (< position length)
                                  (not (export-html-test-space-p
                                        (char content position)))
                                  (not (member (char content position)
                                               '(#\= #\/)
                                               :test #'char=)))
                       do (incf position))
                 (subseq content start position)))
             (scan-attribute-value ()
               (if (and (< position length)
                        (member (char content position)
                                (list (code-char 34) (code-char 39))
                                :test #'char=))
                   (let* ((quote (char content position))
                          (start (incf position)))
                     (loop while (and (< position length)
                                      (not (char= (char content position) quote)))
                           do (incf position))
                     (when (>= position length)
                       (error "Unterminated HTML attribute value"))
                     (prog1 (subseq content start position)
                       (incf position)))
                   (let ((start position))
                     (loop while (and (< position length)
                                      (not (export-html-test-space-p
                                            (char content position))))
                           do (incf position))
                     (subseq content start position)))))
      (skip-space)
      (let ((tag (string-downcase (scan-name)))
            (attributes nil))
        (unless (plusp (length tag))
          (error "Empty HTML tag"))
        (loop
          (skip-space)
          (when (>= position length)
            (return))
          (let ((name (string-downcase (scan-name))))
            (unless (plusp (length name))
              (error "Malformed HTML attribute list in ~S at offset ~D"
                     content position))
            (skip-space)
            (push (cons name
                        (if (and (< position length)
                                 (char= (char content position) #\=))
                            (progn
                              (incf position)
                              (skip-space)
                              (scan-attribute-value))
                            ""))
                  attributes)))
        (values tag (nreverse attributes) self-closing-p)))))

(defun export-html-test-add-child (parent child)
  (push child (export-html-test-node-children parent)))

(defun export-html-test-parse-document (html)
  (let* ((text (export-html-test-normalize-newlines html))
         (root (make-export-html-test-node :type :document))
         (stack (list root))
         (position 0)
         (length (length text)))
    (labels ((add-text (start end)
               (when (< start end)
                 (export-html-test-add-child
                  (car stack)
                  (make-export-html-test-node
                   :type :text :value (subseq text start end)))))
             (add-markup (kind start end)
               (export-html-test-add-child
                (car stack)
                (make-export-html-test-node
                 :type kind :value (subseq text start end))))
             (close-tag (tag-start tag-end)
               (let* ((name (string-downcase
                             (string-trim
                              '(#\Space #\Tab #\Newline #\Return)
                              (subseq text (+ tag-start 2) tag-end))))
                      (open (car stack)))
                 (unless (and open
                              (eq (export-html-test-node-type open) :element)
                              (string= name (export-html-test-node-value open)))
                   (error "Unexpected HTML closing tag: ~A" name))
                 (pop stack)))
             (finish (node)
               (setf (export-html-test-node-children node)
                     (nreverse (export-html-test-node-children node)))
               (dolist (child (export-html-test-node-children node))
                 (when (member (export-html-test-node-type child)
                               '(:document :element) :test #'eq)
                   (finish child)))))
      (loop while (< position length)
            for open = (position #\< text :start position)
            do (if (null open)
                   (progn
                     (add-text position length)
                     (setf position length))
                   (progn
                     (add-text position open)
                     (cond
                       ((and (<= (+ open 4) length)
                             (string= "<!--" text :start2 open :end2 (+ open 4)))
                        (let ((end (search "-->" text :start2 (+ open 4))))
                          (unless end (error "Unterminated HTML comment"))
                          (add-markup :comment open (+ end 3))
                          (setf position (+ end 3))))
                       ((and (< (1+ open) length)
                             (char= (char text (1+ open)) #\?))
                        (let ((end (search "?>" text :start2 (+ open 2))))
                          (unless end (error "Unterminated HTML declaration"))
                          (add-markup :markup open (+ end 2))
                          (setf position (+ end 2))))
                       (t
                        (let ((end (export-html-test-find-tag-end text (1+ open))))
                          (unless end (error "Unterminated HTML tag"))
                          (cond
                            ((and (< (+ open 1) end)
                                  (char= (char text (1+ open)) #\/))
                             (close-tag open end))
                            ((and (< (+ open 1) end)
                                  (char= (char text (1+ open)) #\!))
                             (add-markup :markup open (1+ end)))
                            (t
                             (multiple-value-bind (tag attributes self-closing-p)
                                 (export-html-test-parse-start-tag
                                  text (1+ open) end)
                               (let ((node
                                       (make-export-html-test-node
                                        :type :element :value tag
                                        :attributes attributes)))
                                 (export-html-test-add-child (car stack) node)
                                 (unless self-closing-p
                                   (push node stack))))))
                          (setf position (1+ end))))))))
      (unless (and (= (length stack) 1) (eq (car stack) root))
        (error "Unclosed HTML element"))
      (finish root)
      root)))

(defun export-html-test-generated-reference-p (value)
  (and (stringp value)
       (= (length value) 10)
       (string-equal value "org" :end1 3 :end2 3)
       (every (lambda (character) (digit-char-p character 16))
              (subseq value 3))))

(defun export-html-test-explicit-ids (document)
  (let ((ids (make-hash-table :test #'equal)))
    (labels ((remember (value)
               (when (stringp value)
                 (setf (gethash value ids) t))))
      (map-nodes
       (lambda (node)
         (when (member (node-type node) '(:headline :inlinetask) :test #'eq)
           (multiple-value-bind (value found-p)
               (effective-property document node "CUSTOM_ID")
             (when found-p (remember value))))
         (remember (node-property node :NAME)))
       (document-root document)))
    ids))

(defun export-html-test-generated-references (tree explicit-ids)
  (let ((references (make-hash-table :test #'equal)))
    (labels ((visit (node)
               (when (eq (export-html-test-node-type node) :element)
                 (let ((id (cdr (assoc "id"
                                       (export-html-test-node-attributes node)
                                       :test #'string=))))
                   (when (and id
                              (export-html-test-generated-reference-p id)
                              (not (gethash id explicit-ids))
                              (not (gethash id references)))
                     (setf (gethash id references)
                           (format nil "generated-reference-~D"
                                   (1+ (hash-table-count references)))))))
               (dolist (child (export-html-test-node-children node))
                 (visit child))))
      (visit tree))
    references))

(defun export-html-test-reference-value (value references)
  (gethash value references))

(defun export-html-test-rewrite-id (value references)
  (or (export-html-test-reference-value value references)
      (loop for prefix in '("outline-container-" "text-")
            for suffix = (and (> (length value) (length prefix))
                              (string= prefix value :end2 (length prefix))
                              (subseq value (length prefix)))
            when suffix
              do (let ((replacement
                         (export-html-test-reference-value suffix references)))
                   (when replacement
                     (return (concatenate 'string prefix replacement)))))))

(defun export-html-test-normalize-tree (tree explicit-ids)
  (let ((references
          (export-html-test-generated-references tree explicit-ids)))
    (labels ((rewrite-attribute (name value)
               (cond
                 ((string= name "id")
                  (or (export-html-test-rewrite-id value references) value))
                 ((string= name "name")
                  (or (export-html-test-rewrite-id value references) value))
                 ((and (string= name "href")
                       (> (length value) 1)
                       (char= (char value 0) #\#))
                  (let ((replacement
                          (export-html-test-rewrite-id
                           (subseq value 1) references)))
                    (if replacement
                        (concatenate 'string "#" replacement)
                        value)))
                 (t value)))
             (normalize-children (node)
               (let* ((children (export-html-test-node-children node))
                      (parent-tag (export-html-test-node-value node))
                      (preserve-whitespace-p
                        (and (stringp parent-tag)
                             (member parent-tag '("pre" "code")
                                     :test #'string=))))
                 (loop with previous = nil
                       for remaining on children
                       for child = (car remaining)
                       for next = (cadr remaining)
                       unless (and (not preserve-whitespace-p)
                                   (eq (export-html-test-node-type child) :text)
                                   (export-html-test-whitespace-only-p
                                    (export-html-test-node-value child))
                                   previous next
                                   (eq (export-html-test-node-type previous) :element)
                                   (eq (export-html-test-node-type next) :element))
                         collect (normalize child)
                       do (setf previous child))))
             (normalize (node)
               (case (export-html-test-node-type node)
                 (:element
                  (list :element
                        (export-html-test-node-value node)
                        (stable-sort
                         (mapcar (lambda (attribute)
                                   (cons (car attribute)
                                         (rewrite-attribute
                                          (car attribute) (cdr attribute))))
                                 (copy-list
                                  (export-html-test-node-attributes node)))
                         #'string< :key #'car)
                        (normalize-children node)))
                 (:document (list :document (normalize-children node)))
                 (:text (list :text (export-html-test-node-value node)))
                 (:markup (list :markup (export-html-test-node-value node)))
                 (:comment (list :comment (export-html-test-node-value node)))
                 (otherwise (error "Unknown HTML test node type")))))
      (normalize tree))))

(defun export-html-test-normalize (document html)
  (export-html-test-normalize-tree
   (export-html-test-parse-document html)
   (export-html-test-explicit-ids document)))

(defun export-html-test-catch-error (function)
  (handler-case (progn (funcall function) nil)
    (error (condition) condition)))

(defun export-html-test-unresolved-fuzzy (path)
  (let* ((document (parse-org (format nil "[[~A][label]]" path)))
         (count 0))
    (let ((output (handler-bind ((org-link-resolution-error
                                  (lambda (condition)
                                    (declare (ignore condition))
                                    (incf count)
                                    (invoke-restart (quote continue-unresolved-link)))))
                    (export-org document :html :body-only t))))
      (expect count :to-be 1)
      (expect (search "href=" output) :to-be nil))))

(defun export-html-test-fixture-source (relative-path)
  (export-html-test-read-file relative-path))

(defun export-html-test-expect-fixture (relative-source relative-expected
                                        &key allow-raw-html)
  (let* ((source (parse-org (export-html-test-fixture-source relative-source)))
         (actual (export-org source :html :allow-raw-html allow-raw-html
                             :include-resolver
                             (lambda (path parent-source)
                               (declare (ignore parent-source))
                               (when (string= path "included/fragment.org")
                                 (export-html-test-read-file
                                  "t/fixtures/export/oracle/corpus/included/fragment.org")))))
         (expected (export-html-test-read-file relative-expected)))
    (expect (export-html-test-normalize source actual)
            :to-equal (export-html-test-normalize source expected))))

(defun export-html-test-attributed-node (document)
  (let ((result nil))
    (map-nodes
     (lambda (node)
       (when (node-property node :ATTR_HTML)
         (setf result node)))
     (document-root document))
    result))

(defun export-html-test-node-of-type (document type)
  (let ((result nil))
    (map-nodes
     (lambda (node)
       (when (eq (node-type node) type)
         (setf result node)))
     (document-root document))
    result))

(defun export-html-test-assert-attribute-condition (document condition)
  (let ((node (export-html-test-attributed-node document)))
    (with-soft-assertions
      (expect (typep condition 'org-export-unsupported-syntax) :to-be t)
      (when (typep condition 'org-export-unsupported-syntax)
        (expect (org-kit-error-message condition) :to-be-truthy)
        (expect (org-export-unsupported-syntax-backend condition) :to-be :html)
        (expect (org-export-unsupported-syntax-feature condition)
                :to-be :html-attribute)
        (expect (org-export-unsupported-syntax-position condition)
                :to-be (or (node-begin node) 0))
        (expect (org-export-unsupported-syntax-source condition)
                :to-equal (org-kit::export-bounded-source node))))))

(describe "E2 HTML export"
  (it "continues a search result without an anchor"
    (let* ((doc (parse-org (format nil "plain text~%~%[[file:::plain][label]]~%")))
           (count 0)
           (output (handler-bind ((org-link-resolution-error (lambda (condition) (declare (ignore condition)) (incf count) (invoke-restart (quote continue-unresolved-link))))) (export-org doc :html :body-only t))))
      (expect count :to-be 1)
      (expect (search "label" output) :not :to-be nil)))
  (it "resolves a forward reference to a named table"
    (let* ((doc (parse-org (format nil "[[tab][table]]~%~%#+NAME: tab~%| x |~%")))
           (output (export-org doc :html :body-only t)))
      (expect (search "href=\"#tab\"" output) :not :to-be nil)
      (expect (search "id=\"tab\"" output) :not :to-be nil)))
  (it "signals unresolved fuzzy Usage colon" (export-html-test-unresolved-fuzzy "Usage: basics"))
  (it "signals unresolved fuzzy target colon" (export-html-test-unresolved-fuzzy "tgt: x"))
  (it "signals unresolved fuzzy Note colon" (export-html-test-unresolved-fuzzy "Note:foo"))
  (it "signals unresolved fuzzy javascript" (export-html-test-unresolved-fuzzy "javascript:alert(1)"))
  (it "never emits unsafe fuzzy hrefs"
    (dolist (path (list "javascript:alert(1)" "data:text/html,x" "vbscript:alert(1)" "//host" (format nil "a~Cb" #\\)))
      (let* ((document (parse-org "[[placeholder][label]]"))
             (link (export-html-test-node-of-type document :link)))
        (setf (node-property link :path) path)
        (let ((output (handler-bind ((org-link-resolution-error
                                      (lambda (condition)
                                        (declare (ignore condition))
                                        (invoke-restart (quote continue-unresolved-link)))))
                        (export-org document :html :body-only t))))
          (expect (search "href=" output) :to-be nil)))))
  (it "renders named block anchors and described image labels"
    ;; Named blocks need anchors so links can target them.
    (let ((output (export-org (parse-org (format nil "#+NAME: sample~%#+BEGIN_SRC text~%body~%#+END_SRC~%")) :html :body-only t)))
      (expect (search "<a id=\"sample\"></a>" output) :not :to-be nil))
    ;; A description makes the file link text, rather than an inline image.
    (let ((output (export-org (parse-org "[[file:a.png][description]]") :html :body-only t)))
      (expect (search "description" output) :not :to-be nil)
      (expect (search "<img" output) :to-be nil)))
  (it "resolves colon targets and reports missing targets"
    (dolist (link (list "*Usage: basics" "Usage: basics" "tgt: x" "#api:parse"))
      (let* ((doc (parse-org (format nil "#+OPTIONS: toc:nil~%* Usage: basics~%:PROPERTIES:~%:CUSTOM_ID: api:parse~%:END:~%<<tgt: x>>~%[[~A][label]]~%" link)))
             (output (export-org doc :html :body-only t)))
        (expect (search "<a href=\"#" output) :not :to-be nil)))
    (dolist (source (list "[[Step 1: Install][label]]"
                          "[[file:missing.org][label]]"
                          (format nil "#+OPTIONS: toc:nil~%* H~%:PROPERTIES:~%:CUSTOM_ID: abc~%~%para [[#abc][label]]")))
      (let* ((doc (parse-org source))
             (count 0)
             (output (handler-bind ((org-link-resolution-error
                                      (lambda (condition)
                                        (declare (ignore condition))
                                        (incf count)
                                        (invoke-restart (quote continue-unresolved-link)))))
                       (export-org doc :html :body-only t :file-resolver
                                   (lambda (&rest args) (declare (ignore args)) nil)))))
        (expect count :to-be 1)
        (expect (search "href=" output) :to-be nil)
        (when (search "CUSTOM_ID" source)
          (expect (search "id=\"org0000001\"" output) :not :to-be nil)
          (expect (search "id=\"abc\"" output) :to-be nil)))))
  (it "suppresses unsafe resolved references"
    (let* ((doc (parse-org (format nil "#+OPTIONS: toc:nil~%* H~%:PROPERTIES:~%:CUSTOM_ID: bad~Cid~%:CUSTOM_ID: safe~%:END:~%[[#safe][go]]~%" #\\))) (output (export-org doc :html :body-only t)))
      (expect (search ">go</a>" output) :to-be nil)
      (expect (search "go" output) :not :to-be nil))
    (let* ((doc (parse-org (format nil "#+OPTIONS: toc:nil~%* H~%[[H][go]]~%"))) (output (export-org doc :html :body-only t :heading-id-function (lambda (node) (declare (ignore node)) (format nil "bad~Cid" #\\)))))
      (expect (search ">go</a>" output) :to-be nil)
      (expect (search "go" output) :not :to-be nil)))
  (it "renders the label when an internal file search exceeds its limit"
    (let* ((doc (parse-org "[[file:::/longpattern/][label]]" :limits (make-limits :max-search-regex-length 2))) (output (export-org doc :html :body-only t)))
      (expect (search "label" output) :not :to-be nil)
      (expect (search "href=" output) :to-be nil)))
  (it "reports a hidden file target and supports the restart"
    (let ((doc (parse-org "[[file:other.org::*Hide][hidden]]"))
          (resolver (lambda (&rest args) (declare (ignore args)) (format nil "* Hide :noexport:~%text~%"))))
      (expect (typep (export-html-test-catch-error (lambda () (export-org doc :html :body-only t :file-resolver resolver))) (quote org-link-resolution-error)) :to-be t)
      (let ((count 0))
        (let ((output (handler-bind ((org-link-resolution-error (lambda (condition) (declare (ignore condition)) (incf count) (invoke-restart (quote continue-unresolved-link))))) (export-org doc :html :body-only t :file-resolver resolver))))
          (expect count :to-be 1)
          (expect (search "hidden" output) :not :to-be nil)
          (expect (search "href=" output) :to-be nil)))))
  (it "renders an unresolved image as its label"
    (let* ((doc (parse-org "[[file:pic.png]]")) (link (export-html-test-node-of-type doc :link)) (count 0))
      (setf (node-property link :type) "fuzzy")
      (let ((output (handler-bind ((org-link-resolution-error (lambda (condition) (declare (ignore condition)) (incf count) (invoke-restart (quote continue-unresolved-link))))) (export-org doc :html :body-only t))))
        (expect count :to-be 1)
        (expect (search "pic.png" output) :not :to-be nil)
        (expect (search "<img" output) :to-be nil))))
  (progn
  (it "renders a body fragment without document wrappers"
      (let* ((document
              (parse-org (format nil "#+TITLE: Hidden title~%~%Body content.~%")))
             (output (export-org document :html :body-only t)))
        (expect (export-html-test-normalize document output)
                :to-equal
                (export-html-test-normalize document
                                            (format nil "<p>~%Body content.~%</p>~%")))
        (dolist
            (wrapper
              (list "<!DOCTYPE"
                    "<html"
                    "<head"
                    "<body"
                    "<style"
                    "postamble"
                    "validator.w3.org"
                    "Hidden title"))
          (expect (search wrapper output) :to-be nil))))
  (progn
    (it "validates callback arguments"
        (let ((doc (parse-org "test")))
          (dolist
              (key
                (list :file-resolver :link-href-function :heading-id-function :body-only))
            (expect
             (typep
              (export-html-test-catch-error
               (lambda ()
                 (apply (function export-org) doc :html (list key :invalid))))
              (quote type-error))
             :to-be
             t))))
    (it "rejects invalid callback values"
      (dolist (case (list (list "[[file:guide.org][guide]]" :link-href-function)
                          (list "* Heading" :heading-id-function)))
        (let ((doc (parse-org (first case))))
          (expect (typep (export-html-test-catch-error
                          (lambda ()
                            (apply (function export-org) doc :html
                                   (list (second case)
                                         (lambda (&rest args)
                                           (declare (ignore args)) 42)))))
                         (quote type-error))
                  :to-be t))))
    (it "uses a callback for missing files and rejects unsafe hrefs"
      (dolist (case (list (list "/safe" t) (list "javascript:alert(1)" nil)))
        (let* ((document (parse-org "[[file:missing.org][label]]"))
               (output (export-org document :html :body-only t
                                   :file-resolver (lambda (&rest args) (declare (ignore args)) nil)
                                   :link-href-function (lambda (&rest args) (declare (ignore args)) (first case)))))
          (expect (not (null (search "href=" output))) :to-be (second case)))))
    (progn
      (it "continues a file resolver condition"
          (let* ((doc (parse-org "[[file:missing.org::*Heading][missing]]"))
                 (count 0)
                 (output
                  (handler-bind ((org-link-resolution-error
                                  (lambda (condition)
                                    (declare (ignore condition))
                                    (incf count)
                                    (invoke-restart (quote continue-unresolved-link)))))
                    (export-org doc
                                :html
                                :body-only
                                t
                                :file-resolver
                                (lambda (&rest args)
                                  (declare (ignore args))
                                  (error (quote org-link-resolution-error)))))))
            (expect count :to-be 1)
            (expect (search "missing" output) :not :to-be nil)
            (expect (search "href=" output) :to-be nil)))
      (progn
        (it "resolves an empty fuzzy link as unresolved"
            (let* ((document (parse-org "[[missing][label]]"))
                   (link (export-html-test-node-of-type document :link)))
              (setf (node-property link :path) "")
              (expect (link-resolution-status (resolve-link link document))
                      :to-be
                      :unresolved)))
        (it "handles file searches and short file paths"
            (let* ((doc
                    (parse-org
                     (format nil
                             "* Heading~%[[file:::*Heading][same]] [[file:x][short]]~%")))
                   (seen nil)
                   (output
                    (export-org doc
                                :html
                                :body-only
                                t
                                :link-href-function
                                (lambda (link target)
                                  (push
                                   (list (node-property link :path)
                                         (and target (node-type target)))
                                   seen)
                                  (when target
                                    "/same")))))
              (expect (search "href=\"/same\"" output) :not :to-be nil)
              (expect (search "short" output) :not :to-be nil)
              (expect (member (list "::*Heading" :headline) seen :test (function equal))
                      :not
                      :to-be
                      nil))
            (let* ((doc (parse-org "[[file:other.org::tab][table]]"))
                   (count 0)
                   (output
                    (handler-bind ((org-link-resolution-error
                                    (lambda (condition)
                                      (declare (ignore condition))
                                      (incf count)
                                      (invoke-restart (quote continue-unresolved-link)))))
                      (export-org doc
                                  :html
                                  :body-only
                                  t
                                  :file-resolver
                                  (lambda (&rest args)
                                    (declare (ignore args))
                                    (format nil "#+NAME: tab~%| x |~%"))))))
              (expect count :to-be 1)
              (expect (search "table" output) :not :to-be nil)
              (expect (search "href=" output) :to-be nil)))))))
  (it "uses callback ids only for headings without CUSTOM_ID"
    (let* ((document (parse-org (format nil "#+OPTIONS: toc:nil num:nil~%* First~%* Second~%:PROPERTIES:~%:CUSTOM_ID: explicit~%:END:~%")))
           (seen nil)
           (output (export-org document :html :body-only t
                    :heading-id-function (lambda (node)
                                           (push (node-property node :raw-value) seen)
                                           "first-id"))))
      (expect seen :to-equal (list "First"))
      (expect (search "id=\"first-id\"" output) :not :to-be nil)
      (expect (search "id=\"explicit\"" output) :not :to-be nil))
    (let* ((document (parse-org (format nil "#+OPTIONS: toc:nil~%* Fallback~%")))
           (default (export-org document :html :body-only t))
           (with-callback (export-org document :html :body-only t
                                      :heading-id-function (lambda (node) (declare (ignore node)) nil))))
      (expect with-callback :to-equal default))
    (let* ((document (parse-org (format nil "#+OPTIONS: toc:nil num:nil~%* First~%Body~%")))
           (actual (export-org document :html :body-only t
                               :heading-id-function (lambda (node) (declare (ignore node)) "first-id")))
           (oracle (format nil "<div id=\"outline-container-first-id\" class=\"outline-2\">~%<h2 id=\"first-id\">First</h2>~%<div class=\"outline-text-2\" id=\"text-first-id\">~%<p>~%Body~%</p>~%</div>~%</div>~%")))
      (expect (export-html-test-normalize document actual) :to-equal
              (export-html-test-normalize document oracle))))
  (it "passes resolved file targets to the href callback; unlike Org, unresolved file paths have no href"
    (let* ((document (parse-org "[[file:other.org::*Heading][go]]" :source-name "main.org"))
           (seen nil)
           (output (export-org document :html :body-only t
                    :file-resolver (lambda (path source)
                                     (declare (ignore path source))
                                     (format nil "* Heading~%"))
                    :link-href-function (lambda (link target)
                                          (setf seen (list (node-property link :path) (node-type target)))
                                          "/other/#heading"))))
      (expect seen :to-equal (list "other.org::*Heading" :headline))
      (progn (expect (search "href=\"/other/#heading\"" output) :not :to-be nil) (let* ((target (parse-org (format nil "* Heading~%"))) (source (parse-org (format nil "* One~%* Two~%[[file:other.org::*Heading][go]]~%"))) (target-html (export-org target :html :body-only t)) (source-html (export-org source :html :body-only t :file-resolver (lambda (path parent) (declare (ignore path parent)) target)))) (expect (search "id=\"org0000001\"" target-html) :not :to-be nil) (expect (search "href=\"other.html#org0000001\"" source-html) :not :to-be nil))))
    (let* ((document (parse-org (format nil "[[file:guide.org][guide]]~%")))
           (output (export-org document :html :body-only t :file-resolver (lambda (path source) (declare (ignore path source)) "* Guide") :link-href-function (lambda (link target) (declare (ignore link target)) nil))))
      (expect (export-html-test-normalize document output)
              :to-equal
              (export-html-test-normalize document
               (format nil "<p>~%<a href=\"guide.html\">guide</a>~%</p>~%"))))
    (let* ((document (parse-org (format nil "[[file:photo.png][two]]~%")))
           (actual (export-org document :html :body-only t :file-resolver (lambda (path source) (declare (ignore path source)) nil) :link-href-function (lambda (link target) (declare (ignore link target)) "photo.png")))
           (oracle (format nil "<p>~%<a href=\"photo.png\">two</a>~%</p>~%")))
      (progn
        (expect (export-html-test-normalize document actual) :to-equal (export-html-test-normalize document oracle))
        (dolist (source (list "[[file:private.txt][private]]" "[[file:photo.png][photo]]"))
          (let* ((doc (parse-org source)) (html (export-org doc :html :body-only t :file-resolver (lambda (path parent) (declare (ignore path parent)) nil) :link-href-function (lambda (link target) (declare (ignore link target)) nil))))
            (expect (search "href=" html) :to-be nil))))))
  (it "keeps unresolved malformed scheme links as relative paths"
    (dolist (path (list "bad_scheme:payload" ":payload" "1scheme:payload"))
      (let* ((document (parse-org "[[relative/path]]"))
             (link (export-html-test-node-of-type document :link)))
        (setf (node-property link :type) "fuzzy" (node-property link :path) path)
        (let ((output (export-org document :html :body-only t)))
          (expect (search (format nil "href=\"~A\"" path) output) :not :to-be nil)))))
  (it "does not use a relative fallback for an unsafe resolved id"
    (let* ((document (parse-org (format nil "#+OPTIONS: toc:nil~%* bad_scheme:payload~%[[bad_scheme:payload][label]]~%")))
           (output (export-org document :html :body-only t
                               :heading-id-function (lambda (node) (declare (ignore node)) (format nil "bad~Cid" #\\)))))
      (expect (search "href=" output) :to-be nil)
      (expect (search "label" output) :not :to-be nil)))
  (it "reports an unresolved fuzzy link with an allowed scheme"
    (let* ((document (parse-org "[[placeholder][label]]"))
           (link (export-html-test-node-of-type document :link))
           (count 0))
      (setf (node-property link :path) "https:missing")
      (let ((output (handler-bind ((org-link-resolution-error
                                    (lambda (condition)
                                      (declare (ignore condition))
                                      (incf count)
                                      (invoke-restart (quote continue-unresolved-link)))))
                      (export-org document :html :body-only t))))
        (expect count :to-be 1)
        (expect (search "href=" output) :to-be nil))))
  (it "continues each unresolved link without an href"
    (let* ((document (parse-org "[[unknown][missing]]"))
           (condition (export-html-test-catch-error (lambda () (export-org document :html :body-only t)))))
      (expect (typep condition (quote org-link-resolution-error)) :to-be t))
    (let* ((document (parse-org "[[missing-one][one]] [[missing-two][two]]"))
           (count 0)
           (output (handler-bind ((org-link-resolution-error
                                    (lambda (condition)
                                      (declare (ignore condition))
                                      (incf count)
                                      (invoke-restart (quote continue-unresolved-link)))))
                     (export-org document :html :body-only t))))
      (expect count :to-be 2)
      (expect (search "one" output) :not :to-be nil)
      (expect (search "two" output) :not :to-be nil)
      (expect (search "href=" output) :to-be nil))
    (let* ((document (parse-org "[[file:missing.org::*No][missing]]"))
           (count 0)
           (output (handler-bind ((org-link-resolution-error
                                    (lambda (condition)
                                      (declare (ignore condition))
                                      (incf count)
                                      (invoke-restart (quote continue-unresolved-link)))))
                     (export-org document :html :body-only t
                                 :file-resolver (lambda (path source)
                                                  (declare (ignore path source)) nil)))))
      (expect count :to-be 1)
      (expect (search "missing" output) :not :to-be nil)
      (expect (search "href=" output) :to-be nil)))
  (it "preserves special block class from the Org oracle"
    (let* ((oracle (export-html-test-read-file "t/fixtures/export/oracle/html/md-elements.html"))
           (document (parse-org (format nil "#+begin_note~%Special block fallback content.~%#+end_note~%")))
           (actual (export-org document :html)))
      (expect (search "class=\"note\"" oracle) :not :to-be nil)
      (expect (search "class=\"note\"" actual) :not :to-be nil))
    (let* ((document (parse-org (format nil "#+begin_MiXeD~%content~%#+end_MiXeD~%")))
           (block (export-html-test-node-of-type document :special-block))
           (actual (export-org document :html :body-only t)))
      (expect (node-property block :type) :to-equal "mixed")
      (expect (node-property block :raw-name) :to-equal "MiXeD")
      (expect (export-html-test-normalize document actual) :to-equal
              (export-html-test-normalize document
                (format nil "<div class=\"MiXeD\" id=\"org5e97e25\">~%<p>~%content~%</p>~%~%</div>~%")))))
  (it "matches every standard Org HTML compatibility fixture"
    (dolist (name '("metadata-selection" "exclude-tags-override"
                    "footnotes-macros-links" "include" "source-blocks"
                    "markup-lists-blocks-tables-links" "html-renderer-branches"
                    "html-numbering-enabled"))
      (export-html-test-expect-fixture
       (format nil "t/fixtures/export/oracle/corpus/~A.org" name)
       (format nil "t/fixtures/export/oracle/html/~A.html" name))))

  (it "matches XSS, URL, and allowed image attribute policy fixtures"
    (handler-bind ((org-link-resolution-error
                     (lambda (condition) (declare (ignore condition))
                       (invoke-restart (quote continue-unresolved-link)))))
      (dolist (name (quote ("xss-text" "unsafe-urls" "allowed-attributes")))
        (export-html-test-expect-fixture
         (format nil "t/fixtures/export/policy/html/~A.org" name)
         (format nil "t/fixtures/export/policy/html/~A.html" name)))))

  (it "escapes raw HTML by default and allows only HTML-matched constructs"
    (export-html-test-expect-fixture
     "t/fixtures/export/policy/html/raw-html.org"
     "t/fixtures/export/policy/html/raw-html.html")
    (let* ((document
             (parse-org
              (export-html-test-fixture-source
               "t/fixtures/export/policy/html/raw-html.org")))
           (actual (export-org document :html :allow-raw-html t))
           (expected
             (export-html-test-read-file
              "t/fixtures/export/policy/html/raw-html.raw.html")))
      (expect actual :to-equal expected))
    (let* ((source
             (parse-org
              (format nil "#+BEGIN_EXPORT html~%<b>matched block</b>~%#+END_EXPORT~%~%#+BEGIN_EXPORT latex~%<script>mismatch</script>~%#+END_EXPORT~%~%@@html:<i>matched snippet</i>@@ @@latex:mismatch@@")))
           (output (export-org source :html :allow-raw-html t)))
      (with-soft-assertions
        (expect (search "<b>matched block</b>" output) :not :to-be nil)
        (expect (search "<i>matched snippet</i>" output) :not :to-be nil)
        (expect (search "<script>mismatch</script>" output) :to-be nil)
        (expect (search "@@latex:mismatch@@" output) :to-be nil))))

  (it "rejects event, style, unknown, and ambiguous image attributes with full conditions"
    (dolist (name '("disallowed-event" "disallowed-style" "disallowed-unknown"))
      (let* ((relative (format nil "t/fixtures/export/policy/html/~A.org" name))
             (document (parse-org (export-html-test-fixture-source relative)))
             (condition
               (export-html-test-catch-error
                (lambda () (export-org document :html))))
             (error-fixture
               (export-html-test-read-file
                (format nil "t/fixtures/export/policy/html/~A.error" name))))
        (with-soft-assertions
          (expect (search "feature=:html-attribute" error-fixture)
                  :not :to-be nil))
        (export-html-test-assert-attribute-condition document condition)))
    (let* ((source
             (parse-org
              (format nil "#+ATTR_HTML: :alt unsafe~%[[file:first.png]] and [[file:second.png]]")))
           (condition
             (export-html-test-catch-error
              (lambda () (export-org source :html)))))
      (export-html-test-assert-attribute-condition source condition))
    (let* ((source
             (parse-org
              (format nil "#+ATTR_HTML: :alt unsafe~%[[file:first.png]][[file:second.png]]")))
           (condition
             (export-html-test-catch-error
              (lambda () (export-org source :html)))))
      (export-html-test-assert-attribute-condition source condition)))

  (it "escapes allowed image attributes and rejects malformed values"
    (let* ((source
             (parse-org
              (format nil "#+ATTR_HTML: :title \"<tag>&\"~%[[file:image.png]]")))
           (output (export-org source :html)))
      (expect (search "title=\"&lt;tag&gt;&amp;\"" output) :not :to-be nil))
    (dolist (source-text
             (list (format nil "#+ATTR_HTML: :width 12px~%[[file:image.png]]")
                   (format nil "#+ATTR_HTML: :title \"unfinished~%[[file:image.png]]")
                   (format nil "#+ATTR_HTML: :width \"\"~%[[file:image.png]]")
                   (format nil "#+ATTR_HTML: : image~%[[file:image.png]]")
                   (format nil "#+ATTR_HTML: :class one :class two~%[[file:image.png]]")
                   (format nil "#+ATTR_HTML: class value~%[[file:image.png]]")
                   (format nil "#+ATTR_HTML: :class~%[[file:image.png]]")))
      (let* ((document (parse-org source-text))
             (condition
               (export-html-test-catch-error
                (lambda () (export-org document :html)))))
        (export-html-test-assert-attribute-condition document condition))))
    (let* ((document
             (parse-org
              (format nil "#+ATTR_HTML: :alt safe~%[[file:image.png]]")))
           (node (export-html-test-attributed-node document)))
      (setf (node-property node :ATTR_HTML) 42)
      (let ((condition
              (export-html-test-catch-error
               (lambda () (export-org document :html)))))
        (export-html-test-assert-attribute-condition document condition)))

  (it "rejects diary sexps with an unsupported syntax condition"
    (let* ((document (parse-org (format nil "%%(org-calendar-holiday)~%")))
           (condition
             (export-html-test-catch-error
              (lambda () (export-org document :html)))))
      (with-soft-assertions
        (expect (typep condition 'org-export-unsupported-syntax) :to-be t)
        (when (typep condition 'org-export-unsupported-syntax)
          (expect (org-export-unsupported-syntax-backend condition)
                  :to-be :html)
          (expect (org-export-unsupported-syntax-feature condition)
                  :to-be :diary-sexp)
          (expect (org-export-unsupported-syntax-position condition)
                  :to-be-truthy)))))

  (it "renders anonymous inline footnotes at their source position"
    (let* ((document (parse-org "Before [fn::inline <&>] after."))
           (output (export-org document :html))
           (before (search "Before " output))
           (content (search "inline &lt;&amp;&gt;" output))
           (after (search " after." output)))
      (with-soft-assertions
        (expect (and before content after
                     (< before content)
                     (< content after))
                :to-be t)
        (expect (search "[fn::" output) :to-be nil)
        (expect (search "id=\"footnotes\"" output) :to-be nil))))

  (it "signals unresolved errors for unnumbered footnote references"
    (let* ((document
             (parse-org
              (format nil "Reference [fn:note].~%~%[fn:note] Definition.")))
           (preparation (org-kit::export-prepare document :html))
           (state (org-kit::%make-export-html-state
                   :preparation preparation
                   :limits (document-limits document)))
           (reference
             (export-html-test-node-of-type document :footnote-reference))
           (condition
             (export-html-test-catch-error
              (lambda ()
                (org-kit::export-html-footnote-reference
                 state reference nil nil)))))
      (with-soft-assertions
        (expect (typep condition 'org-export-error) :to-be t)
        (when (typep condition 'org-export-error)
          (expect (org-export-error-reason condition)
                  :to-be :unresolved-footnote)))))

  (it "signals an unresolved error for a missing footnote definition"
    (let* ((document (parse-org "Text[fn:missing]."))
           (condition
             (export-html-test-catch-error
              (lambda () (export-org document :html)))))
      (with-soft-assertions
        (expect (typep condition 'org-export-error) :to-be t)
        (when (typep condition 'org-export-error)
          (expect (org-export-error-backend condition) :to-be :html)
          (expect (org-export-error-reason condition)
                  :to-be :unresolved-footnote)))))

  (it "collision-resolves generated footnote IDs against explicit IDs"
    (let* ((document
             (parse-org
              (format nil
                      "#+ATTR_HTML: :id fn.note~%[[file:image.png]]~%~%* Explicit reference~%:PROPERTIES:~%:CUSTOM_ID: fnr.note~%:END:~%A reference[fn:note].~%~%[fn:note] Definition.")))
           (output (export-org document :html)))
      (with-soft-assertions
        (expect (search "id=\"fn.note\"" output) :not :to-be nil)
        (expect (search "id=\"fn.note.1\"" output) :not :to-be nil)
        (expect (search "href=\"#fn.note.1\"" output) :not :to-be nil)
        (expect (search "id=\"fnr.note\"" output) :not :to-be nil)
        (expect (search "id=\"fnr.note.1\"" output) :not :to-be nil)
        (expect (search "href=\"#fnr.note.1\"" output) :not :to-be nil))))

  (it "escapes literal LaTeX fragments and environments"
    (let* ((document
             (parse-org
              (format nil "$x < y$~%~%\\begin{equation}~%x < y~%\\end{equation}")))
           (environment
             (export-html-test-node-of-type document :latex-environment)))
      (setf (node-property environment :value) nil)
      (let ((output (export-org document :html)))
        (with-soft-assertions
          (expect (search "x &lt; y" output) :not :to-be nil)
          (expect (search "x < y" output) :to-be nil)))))

  (it "renders timestamps as time elements with ISO dates"
    (let* ((document (parse-org "Date <2026-10-14 Wed>"))
           (output (export-org document :html)))
      (with-soft-assertions
        (expect (search
                 "<time class=\"timestamp\" datetime=\"2026-10-14\">&lt;2026-10-14 Wed&gt;</time>"
                 output)
                :not :to-be nil)
        (expect (search "timestamp-wrapper" output) :to-be nil))))

  (it "keeps explicit IDs exact while normalizing generated Org references"
    (let* ((document
             (parse-org
              (format nil "* Explicit~%:PROPERTIES:~%:CUSTOM_ID: org00000aa~%:END:~%#+NAME: org00000bb~%#+BEGIN_EXAMPLE~%named example~%#+END_EXAMPLE~%<<org00000cc>>")))
           (output (export-org document :html))
           (normalized (export-html-test-normalize document output)))
      (with-soft-assertions
        (expect (search "id=\"org00000aa\"" output) :not :to-be nil)
        (expect (search "id=\"org00000bb\"" output) :not :to-be nil)
        (expect (search "id=\"org00000cc\"" output) :to-be nil)
        (expect (search "org00000aa" (prin1-to-string normalized))
                :not :to-be nil)
        (expect (search "org00000bb" (prin1-to-string normalized))
                :not :to-be nil)
        (expect (search "generated-reference-" (prin1-to-string normalized))
                :not :to-be nil))))

  (it "reserves repeated explicit IDs using the next available suffix"
    (let ((state (org-kit::%make-export-html-state)))
      (setf (gethash "topic.1"
                     (org-kit::export-html-state-used-references state))
            t)
      (expect (loop repeat 3
                    collect (org-kit::export-html-reserve-reference state "topic"))
              :to-equal '("topic" "topic.2" "topic.3"))))

  (it "validates links through export-org after public node updates"
    (let* ((raw-control (format nil "https://example.test~C" (code-char 1)))
           (expanded-control-type (format nil "https~C" (code-char 1)))
           (leading-nbsp
             (concatenate 'string (string (code-char #xa0))
                          "https://example.test"))
           (cases
             `(("fuzzy" "relative/path" "relative/path" t)
               ("fuzzy" "x" "x" t)
               ("fuzzy" "#section" "#section" t)
               ("fuzzy" "/root/path" "/root/path" t)
               ("https" "//example.test" "https://example.test" t)
               ("HTTPS" "//example.test" "HTTPS://example.test" t)
               ("MaIlTo" "user@example.test" "MaIlTo:user@example.test" t)
               ("fuzzy" "javascript:alert(1)" "javascript:alert(1)" nil)
               ("fuzzy" "data:text/html,x" "data:text/html,x" nil)
               ("fuzzy" "file:secret" "file:secret" nil)
               ("fuzzy" "ftp://example.test" "ftp://example.test" nil)
               ("fuzzy" "proto2+test.x-y:payload"
                "proto2+test.x-y:payload" nil)
               ("fuzzy" "bad_scheme:payload" "bad_scheme:payload" t)
               ("fuzzy" ":payload" ":payload" t)
               ("fuzzy" "1scheme:payload" "1scheme:payload" t)
               ("fuzzy" ,(concatenate 'string " " "https://example.test")
                ,(concatenate 'string " " "https://example.test") nil)
               ("fuzzy" ,leading-nbsp ,leading-nbsp nil)
               ("fuzzy" "" "" nil)
               ("fuzzy" ,raw-control ,raw-control nil)
               (,expanded-control-type "example.test"
                ,(concatenate 'string expanded-control-type ":example.test") nil)
               ("fuzzy" "https:\\evil.example" "https:\\evil.example" nil)
               ("fuzzy" "//evil.example" "//evil.example" nil)
               ("fuzzy" nil "" nil)
               ("file" nil "" nil)
               (nil "relative/path" "relative/path" t))))
      (with-soft-assertions
        (dolist (case cases)
          (let* ((document (parse-org "[[relative/path]]"))
                 (link (export-html-test-node-of-type document :link)))
            (setf (node-property link :type) (first case)
                  (node-property link :path) (second case))
            (let ((href (format nil "href=\"~A\"" (third case)))
                  (output (handler-bind ((org-link-resolution-error (lambda (condition) (declare (ignore condition)) (let ((restart (find-restart (quote continue-unresolved-link)))) (when restart (invoke-restart restart)))))) (export-org document :html))))
              (expect (not (null (search href output)))
                      :to-be (and (fourth case) (or (not (equal (first case) "fuzzy")) (not (null (member (second case) (quote ("bad_scheme:payload" ":payload" "1scheme:payload")) :test (function equal)))))))))))))

  (it "rejects backslashes in external and custom-id URLs"
    (let* ((state (org-kit::%make-export-html-state))
           (unsafe-path (concatenate 'string "unsafe" (string #\\) "path"))
           (control-path
             (concatenate 'string "unsafe" (string (code-char 1)) "path"))
           (external-link
             (make-node :link :properties
                        (list :type "https" :path unsafe-path)))
           (custom-id-link
             (make-node :link :properties
                        (list :type "custom-id" :path unsafe-path)))
           (missing-custom-id-link
             (make-node :link :properties '(:type "custom-id")))
           (control-custom-id-link
             (make-node :link :properties
                        (list :type "custom-id" :path control-path)))
           (fuzzy-link
             (make-node :link :properties '(:type "fuzzy" :path "target"))))
      (setf (gethash "target"
                     (org-kit::export-html-state-reference-targets state))
            unsafe-path)
      (with-soft-assertions
        (expect (org-kit::export-html-link-destination state external-link)
                :to-be nil)
        (expect (org-kit::export-html-link-destination state custom-id-link)
                :to-be nil)
        (expect (org-kit::export-html-link-destination state missing-custom-id-link)
                :to-be nil)
        (expect (org-kit::export-html-link-destination state control-custom-id-link)
                :to-be nil)
        (expect (handler-bind ((org-link-resolution-error (lambda (condition) (declare (ignore condition)) (invoke-restart (quote continue-unresolved-link))))) (org-kit::export-html-link-destination state fuzzy-link)) :to-be nil))))

  (it "validates destinations after LINK abbreviation expansion"
    (let* ((document (parse-org (format nil "#+LINK: x javascript:%s~%~%[[x:alert(1)]]~%")))
           (link (export-html-test-node-of-type document :link))
           (output (handler-bind ((org-link-resolution-error
                                    (lambda (condition) (declare (ignore condition))
                                      (invoke-restart (quote continue-unresolved-link)))))
                     (export-org document :html))))
      (with-soft-assertions
        (expect (node-property link :path) :to-equal "javascript:alert(1)")
        (expect (search "href=\"javascript:alert(1)\"" output) :to-be nil)
        (expect (search "javascript:alert(1)" output) :not :to-be nil))))

  (it "preserves anchors across multiline link descriptions"
    (let* ((document
             (parse-org
              (format nil "[[https://a.test][two~%lines]]")))
           (output (export-org document :html)))
      (expect (search (format nil "<a href=\"https://a.test\">two~%lines</a>")
                      output)
              :not :to-be nil)))

  (it "uses the complete raw link as a label when description is absent"
    (let* ((document (parse-org "[[https://a.test]]"))
           (output (export-org document :html)))
      (with-soft-assertions
        (expect (search "<a href=\"https://a.test\">" output)
                :not :to-be nil)
        (expect (search ">https://a.test</a>" output)
                :not :to-be nil))))

  (it "fails closed for unknown backends and escaping contexts"
    (let* ((backend-error
             (export-html-test-catch-error
              (lambda () (export-org (parse-org "Body") :unknown))))
           (context-error
             (export-html-test-catch-error
              (lambda ()
                (org-kit::export-html-escape-to-output nil :url "")))))
      (with-soft-assertions
        (expect (typep backend-error 'org-export-error) :to-be t)
        (when (typep backend-error 'org-export-error)
          (expect (org-export-error-backend backend-error) :to-be :unknown)
          (expect (org-export-error-reason backend-error) :to-be :unknown-backend)
          (expect (org-export-error-source backend-error) :to-be nil)
          (expect (org-kit-error-message backend-error) :to-be-truthy))
        (expect (typep context-error 'org-export-error) :to-be t)
        (when (typep context-error 'org-export-error)
          (expect (org-export-error-backend context-error) :to-be :html)
          (expect (org-export-error-reason context-error)
                  :to-be :invalid-escape-context)
          (expect (org-export-error-source context-error) :to-be nil)
          (expect (org-kit-error-message context-error) :to-be-truthy)))))

  (it "rejects unrecognized schemes with valid RFC scheme characters"
    (let* ((document (parse-org "[[proto2+test.x-y:payload][safe label]]"))
           (output (handler-bind ((org-link-resolution-error
                                    (lambda (condition) (declare (ignore condition))
                                      (invoke-restart (quote continue-unresolved-link)))))
                     (export-org document :html))))
      (with-soft-assertions
        (expect (search "safe label" output) :not :to-be nil)
        (expect (search "href=\"proto2+test.x-y:payload\"" output) :to-be nil))))

  (it "does not serialize coderef links with JavaScript event attributes"
    (let* ((document (parse-org "[[(answer)][safe reference]]"))
           (output (export-org document :html)))
      (with-soft-assertions
        (expect (search "safe reference" output) :not :to-be nil)
        (expect (search "href=\"coderef:answer\"" output) :to-be nil)
        (expect (search "onmouseover=" output) :to-be nil)
        (expect (search "onmouseout=" output) :to-be nil))))

  (it "treats creator:comment like enabled creator output for HTML"
    (let* ((comment-output
             (export-org (parse-org
                          (format nil "#+OPTIONS: creator:comment~%Body"))
                         :html))
           (disabled-output
             (export-org (parse-org
                          (format nil "#+OPTIONS: creator:nil~%Body"))
                         :html)))
      (with-soft-assertions
        (expect (search "<meta name=\"generator\" content=\"Org Mode\" />"
                         comment-output)
                :not :to-be nil)
        (expect (search "<meta name=\"generator\"" disabled-output)
                :to-be nil))))

  (it "renders empty headings, heading options, and inline title objects"
    (let* ((empty-heading
             (export-org (parse-org (format nil "*~%")) :html))
           (raw-title (parse-org (format nil "* Raw title fallback~%")))
           (raw-heading
             (export-html-test-node-of-type raw-title :headline))
           (options
             (export-org
              (parse-org
               (format nil
                       "#+OPTIONS: todo:nil pri:t~%* TODO [#10] Numeric priority~%"))
              :html))
           (enabled-todo
             (export-org
              (parse-org (format nil "#+OPTIONS: todo:t~%* TODO Visible~%"))
              :html))
           (title-objects
             (export-org
              (parse-org
               (format nil
                       "#+MACRO: greet Hello $1~%* {{{greet(world)}}}~%* [[https://example.test][linked title]]~%* Footnote [fn::aside]~%"))
              :html)))
      (setf (node-property raw-heading :title) nil)
      (with-soft-assertions
        (expect (search "<h2" empty-heading) :not :to-be nil)
        (expect (search "Raw title fallback" (export-org raw-title :html))
                :not :to-be nil)
        (expect (search "class=\"priority\">[10]" options)
                :not :to-be nil)
        (expect (search "class=\"todo TODO\"" options) :to-be nil)
        (expect (search "class=\"todo TODO\"" enabled-todo)
                :not :to-be nil)
        (expect (search "Hello world" title-objects) :not :to-be nil)
        (expect (search "href=\"https://example.test\"" title-objects)
                :not :to-be nil)
        (expect (search "Footnote aside" title-objects) :not :to-be nil))))
  (it "suppresses the HTML document heading when title is disabled"
    (let ((output
           (export-org
            (parse-org
             (format nil
                     "#+TITLE: Hidden title~%#+OPTIONS: title:nil~%Body remains.~%"))
            :html)))
      (with-soft-assertions
        (expect (search "<h1 class=\"title\">Hidden title</h1>" output)
                :to-be nil)
        (expect (search "Body remains." output) :not :to-be nil))))

  (it "uses the public export API's default string output"
    (let ((output (export-org (parse-org "default output") :html)))
      (with-soft-assertions
        (expect (typep output 'string) :to-be t)
        (expect (search "default output" output) :not :to-be nil))))

  (it "keeps the first reference alias for duplicate Org targets"
    (let* ((document
             (parse-org
              (format nil
                      "#+OPTIONS: toc:nil num:nil~%<<repeat>> first target~%<<repeat>> second target~%[[repeat]]~%")))
           (output (export-org document :html))
           (first-anchor (search "<a id=\"" output))
           (id-start (and first-anchor (+ first-anchor (length "<a id=\""))))
           (id-end (and id-start (position #\" output :start id-start)))
           (first-id (and id-start id-end (subseq output id-start id-end))))
      (expect (and first-id (search (format nil "href=\"#~A\"" first-id) output))
              :not :to-be nil)))

  (it "resolves ID, custom-ID, fuzzy, and current-file links through the public resolver"
    (let* ((document
             (parse-org
              (format nil
                      "#+OPTIONS: toc:nil num:nil~%* Heading~%:PROPERTIES:~%:ID: stored-id~%:CUSTOM_ID: visible-id~%:END:~%[[id:stored-id]] [[#visible-id]] [[Heading]] [[file:::*Heading]]~%")))
           (output (export-org document :html))
           (href-count 0)
           (search-start 0))
      (loop for position = (search "href=\"#visible-id\"" output
                                   :start2 search-start)
            while position
            do (incf href-count)
               (setf search-start (+ position (length "href=\"#visible-id\""))))
      (expect href-count :to-be 4)))

  (it "builds a link resolution index once for an HTML export"
    (let* ((document
             (parse-org
              (format nil
                      "#+OPTIONS: toc:nil num:nil~%* Heading~%[[Heading]] [[*Heading]] [[file:::*Heading]]")))
           (symbol (find-symbol "MAKE-LINK-RESOLUTION-INDEX" "ORG-KIT"))
           (original (symbol-function symbol))
           (calls 0)
           (output nil))
      (unwind-protect
           (progn
             (setf (symbol-function symbol)
                   (lambda (documents)
                     (incf calls)
                     (funcall original documents)))
             (setf output (export-org document :html)))
        (setf (symbol-function symbol) original))
      (with-soft-assertions
        (expect (typep output 'string) :to-be t)
        (expect calls :to-be 1))))
  (it "omits an HTML reference when its ID index is invalid"
  (let* ((document (parse-org "[[id:target]]"))
         (link (export-html-test-node-of-type document :link))
         (index (org-kit::%make-link-resolution-index nil nil nil nil nil nil nil))
         (state (org-kit::%make-export-html-state
                 :limits (make-limits)
                 :resolution-index index))
         (reference (org-kit::export-html-link-resolution-reference state link)))
    (expect reference :to-be nil)))
  (it "includes the link source document in a lazy HTML resolution index"
  (let* ((document
           (parse-org
            (format nil "* Target~%:PROPERTIES:~%:ID: stored-id~%:END:~%~%[[id:stored-id]]")))
         (link (export-html-test-node-of-type document :link))
         (state (org-kit::%make-export-html-state :limits (make-limits)))
         (index (org-kit::export-html-link-resolution-index state link))
         (resolution (org-kit::resolve-link-with-index link index)))
    (with-soft-assertions
      (expect (org-kit::%link-resolution-index-documents index)
              :to-equal (list document))
      (expect (link-resolution-status resolution) :to-be :resolved)
      (expect (link-resolution-target resolution)
              :to-be (export-html-test-node-of-type document :headline)))))

  (it "exports links whose resolution is unsupported, malformed, or over budget"
    (let ((documents
            (list
             (parse-org
              (format nil "#+LINK: f %(g)~%~%[[f:x]]"))
             (parse-org "[[file:::/[/]]")
             (parse-org
              (format nil
                      "* Empty ID~%:PROPERTIES:~%:ID:~%:END:~%~%[[id:missing]]"))
             (parse-org
              (format nil
                      "#+OPTIONS: toc:nil num:nil~%* Heading~%[[file:::/./]] [[file:::/./]]")
              :limits (make-limits :max-search-work 7)))))
      (dolist (document documents)
        (let ((output nil)
              (condition nil))
          (handler-case
              (setf output (handler-bind ((org-link-resolution-error (lambda (condition) (declare (ignore condition)) (invoke-restart (quote continue-unresolved-link))))) (export-org document :html)))
            (error (caught)
              (setf condition caught)))
          (with-soft-assertions
            (expect condition :to-be nil)
            (expect (typep output 'string) :to-be t))))))

  (it "renders nested tables of contents and block footnote children"
    (let* ((toc
             (export-org
              (parse-org
               (format nil
                       "#+OPTIONS: toc:3~%* One~%*** Three~%** Two~%"))
              :html))
           (footnotes
             (export-org
              (parse-org
               (format nil
                       "Reference[fn:note].~%~%[fn:note] First paragraph.~%~%  - nested item~%"))
              :html)))
      (with-soft-assertions
        (expect (search "id=\"table-of-contents\"" toc) :not :to-be nil)
        (expect (search "Three" toc) :not :to-be nil)
        (expect (search "<ul" footnotes) :not :to-be nil)
        (expect (search "nested item" footnotes) :not :to-be nil))))

  (it "renders Org block values and timestamps through the public export API"
    (let* ((document
             (parse-org
              (format nil
                      "#+BEGIN_EXAMPLE~%example body~%#+END_EXAMPLE~%~%: fixed body~%~%#+BEGIN_SRC emacs-lisp~%(+ 1 1)~%#+END_SRC~%~%Date <2026-10-14 Wed>~%")))
           (example (export-html-test-node-of-type document :example-block))
           (fixed-width (export-html-test-node-of-type document :fixed-width))
           (source (export-html-test-node-of-type document :src-block))
           (timestamp (export-html-test-node-of-type document :timestamp)))
      (setf (node-property example :value) nil
            (node-property fixed-width :value) nil
            (node-property source :value) nil
            (node-property timestamp :day-start) 32)
      (let ((output (export-org document :html)))
        (with-soft-assertions
          (expect (search "example body" output) :not :to-be nil)
          (expect (search "fixed body" output) :not :to-be nil)
          (expect (search "(+ 1 1)" output) :not :to-be nil)
          (expect (search "&lt;2026-10-14 Wed&gt;" output)
                  :not :to-be nil)))))

  (it "omits source code and results when the HTML serializer mode is none"
    (let* ((document
             (parse-org
              (format nil "#+BEGIN_SRC text~%hidden~%#+END_SRC~%")))
           (source (export-html-test-node-of-type document :src-block))
           (view (org-kit::%make-export-view
                  :node source :payload '(:exports :none)))
           (state (org-kit::%make-export-html-state)))
      (org-kit::export-html-render-source-block state view)
      (expect (coerce (org-kit::export-html-state-output state) 'string)
              :to-equal "")))

  (it "handles empty and unterminated Org block values"
    (let* ((document
             (parse-org
              (format nil
                      "#+BEGIN_EXAMPLE~%#+END_EXAMPLE~%~%: fixed body~%~%#+BEGIN: empty~%#+END:~%~%#+BEGIN: populated~%dynamic body~%#+END:~%~%#+BEGIN_EXPORT html~%#+END_EXPORT~%")))
           (example (export-html-test-node-of-type document :example-block))
           (fixed-width (export-html-test-node-of-type document :fixed-width))
           (output nil))
      (setf (node-property example :value) "example tail"
            (node-property fixed-width :value) "fixed tail")
      (setf output (export-org document :html))
      (with-soft-assertions
        (expect (search "example tail" output) :not :to-be nil)
        (expect (search "fixed tail" output) :not :to-be nil)
        (expect (search "<pre class=\"example\">" output)
                :not :to-be nil)
        (expect (search "dynamic body" output) :not :to-be nil))))

  (it "renders descriptive terms, empty table cells, inline code, entities, and rules"
    (let* ((descriptive (parse-org (format nil "- /Term/ :: Description~%")))
           (table (parse-org (format nil "| |~%")))
           (table-cell (export-html-test-node-of-type table :table-cell))
           (inline (parse-org
                    (format nil "src_emacs-lisp{(+ 1 1)}~%~%-----~%~%\\alpha~%")))
           (entity (export-html-test-node-of-type inline :entity)))
      (setf (node-property table-cell :value) "fallback <&>"
            (node-property entity :html) "<unsafe>")
      (let ((descriptive-output (export-org descriptive :html))
            (table-output (export-org table :html))
            (inline-output (export-org inline :html)))
        (with-soft-assertions
          (expect (search "<dt><i>Term</i></dt>" descriptive-output)
                  :not :to-be nil)
          (expect (search "fallback &lt;&amp;&gt;" table-output)
                  :not :to-be nil)
          (expect (search "(+ 1 1)" inline-output) :not :to-be nil)
          (expect (search "<hr />" inline-output) :not :to-be nil)
          (expect (search "&lt;unsafe&gt;" inline-output) :not :to-be nil)))))

  (it "rejects empty attributes and ATTR_HTML on unsupported nodes"
    (let* ((empty-attributes
             (parse-org
              (format nil
                      "#+ATTR_HTML: :alt safe~%[[file:image.png]]~%")))
           (image (export-html-test-node-of-type empty-attributes :link))
           (unsupported (parse-org (format nil "* Heading~%")))
           (heading (export-html-test-node-of-type unsupported :headline)))
      (setf (node-property image :ATTR_HTML) " "
            (node-property heading :ATTR_HTML) ":id heading")
      (let ((empty-error
              (export-html-test-catch-error
               (lambda () (export-org empty-attributes :html))))
            (unsupported-error
              (export-html-test-catch-error
               (lambda () (export-org unsupported :html)))))
        (with-soft-assertions
          (expect (typep empty-error 'org-export-unsupported-syntax) :to-be t)
          (expect (typep unsupported-error 'org-export-unsupported-syntax)
                  :to-be t)))))

  (it "keeps malformed entity text escaped after a public node update"
    (let* ((document (parse-org (format nil "\\alpha")))
           (entity (export-html-test-node-of-type document :entity)))
      (setf (node-property entity :html) "&<script>x</script>;")
      (let ((output (export-org document :html)))
        (with-soft-assertions
          (expect (search "&amp;&lt;script&gt;x&lt;/script&gt;;" output)
                  :not :to-be nil)
          (expect (search "<script>" output) :to-be nil)))))

  (it "renders a non-paragraph first list child"
    (let* ((document
             (parse-org
              (format nil
                      "- ~%  - nested child~%~%  + another nested child~%")))
           (output (export-org document :html)))
      (with-soft-assertions
        (expect (search "nested child" output) :not :to-be nil)
        (expect (search "another nested child" output) :not :to-be nil))))

  (it "trims list indentation and wraps paragraphs after tables"
    (let* ((indented-list
             (export-org (parse-org (format nil "-   *bold*~%")) :html))
           (unterminated-list
             (export-org (parse-org "- final") :html))
           (table-list
             (export-org
              (parse-org (format nil "- | cell |~%  paragraph~%")) :html)))
      (with-soft-assertions
        (expect (search "<li><b>bold</b></li>" indented-list)
                :not :to-be nil)
        (expect (search "<li>final</li>" unterminated-list)
                :not :to-be nil)
        (expect (search "<table" table-list) :not :to-be nil)
        (expect (search "<p>
paragraph" table-list) :not :to-be nil))))

  (it "separates paragraph text from a nested list child"
    (let* ((document
             (parse-org (format nil "- parent~%  - nested child~%")))
           (output (export-org document :html)))
      (expect (search "<li>parent
<ul class=\"org-ul\">" output) :not :to-be nil)))

  (it "separates a hidden list comment from a nested list child"
    (let* ((document
             (parse-org
              (format nil
                      "- #+BEGIN_COMMENT~%  ignored~%  #+END_COMMENT~%  - nested child~%")))
           (output (export-org document :html)))
      (with-soft-assertions
        (expect (search "<li>
<ul class=\"org-ul\">" output) :not :to-be nil)
        (expect (search "nested child" output) :not :to-be nil))))

  (it "groups resolved include siblings under imported headings"
      (let* ((document
              (parse-org
               (format nil
                       "* Host~%#+INCLUDE: \"heading.org\"~%#+INCLUDE: \"tail.org\"~%")))
             (output
              (export-org document
                          :html
                          :include-resolver
                          (lambda (path parent-source)
                            (declare (ignore parent-source))
                            (cond
                             ((string= path "heading.org")
                              (format nil
                                      "* Imported~%:PROPERTIES:~%:ID: imported~%:END:~%~%Body~%** Nested~%Nested body~%"))
                             ((string= path "tail.org")
                              (format nil "Included tail~%"))))))
             (host-position (search "Host</h2>" output))
             (imported-position (search "Imported</h3>" output))
             (nested-position (search "Nested</h4>" output))
             (nested-section-start
              (and nested-position
                   (search "<div class=\"outline-text-4\""
                           output
                           :start2
                           nested-position)))
             (tail-position
              (and nested-section-start
                   (search "Included tail"
                           output
                           :start2
                           nested-section-start)))
             (nested-paragraph
              (and nested-section-start
                   (search (format nil "<p>~%Nested body~%Included tail~%</p>")
                           output
                           :start2
                           nested-section-start)))
             (nested-section-end
              (and nested-section-start
                   (search "</div>"
                           output
                           :start2
                           nested-section-start))))
        (with-soft-assertions
         (expect
          (and host-position
               imported-position
               nested-position
               (< host-position imported-position nested-position))
          :to-be
          t)
         (expect (search "Nested body" output) :not :to-be nil)
         (expect (and nested-section-start
                      tail-position
                      nested-section-end
                      (< nested-section-start tail-position nested-section-end))
                 :to-be
                 t)
         (expect nested-paragraph :not :to-be nil))))
  (it "preserves blank-line boundaries between included paragraphs"
      (let* ((document
              (parse-org
               (format nil
                       "* Host~%#+INCLUDE: \"body.org\"~%#+INCLUDE: \"tail.org\"~%")))
             (output
              (export-org document
                          :html
                          :include-resolver
                          (lambda (path parent-source)
                            (declare (ignore parent-source))
                            (cond
                             ((string= path "body.org")
                              (format nil "Body~%~%"))
                             ((string= path "tail.org")
                              (format nil "Tail~%"))))))
             (separate-paragraphs
              (search (format nil "<p>~%Body~%</p>~%<p>~%Tail~%</p>")
                      output)))
        (with-soft-assertions
         (expect separate-paragraphs :not :to-be nil))))

  (it "renders empty literal objects, rule-only tables, and entities"
    (let* ((literal (export-org (parse-org "==") :html))
           (table (export-org (parse-org (format nil "|---|~%")) :html))
           (entity (export-org (parse-org (format nil "\\vbar~%")) :html)))
      (with-soft-assertions
        (expect (search "<code></code>" literal) :not :to-be nil)
        (expect (search "<table" table) :not :to-be nil)
        (expect (search "<colgroup>" table) :to-be nil)
        (expect (search "|" entity) :not :to-be nil))))

  (it "respects author nil when the document has an author"
    (let ((output
            (export-org
             (parse-org (format nil "#+AUTHOR: A~%#+OPTIONS: author:nil~%Body~%"))
             :html)))
      (expect (search "<meta name=\"author\"" output) :to-be nil)))

  (it "skips empty and invalid target aliases after public node updates"
    (dolist (alias (list "" nil))
      (let* ((document (parse-org (format nil "<<target>>~%[[target]]~%")))
             (target (export-html-test-node-of-type document :target)))
        (setf (node-property target :value) alias)
        (expect (typep (handler-bind ((org-link-resolution-error (lambda (condition) (declare (ignore condition)) (let ((restart (find-restart (quote continue-unresolved-link)))) (when restart (invoke-restart restart)))))) (export-org document :html)) 'string) :to-be t))))

  (it "does not mutate documents on successful or failed HTML export"
    (let* ((valid (parse-org
                   (format nil "#+ATTR_HTML: :alt safe~%[[file:image.png]]")))
           (invalid (parse-org
                     (format nil "#+ATTR_HTML: :onclick alert(1)~%[[file:image.png]]")))
           (valid-before (export-core-test-document-snapshot valid))
           (invalid-before (export-core-test-document-snapshot invalid))
           (condition
             (export-html-test-catch-error
              (lambda () (export-org invalid :html)))))
      (export-org valid :html)
      (with-soft-assertions
        (expect (export-core-test-document-snapshot valid) :to-equal valid-before)
        (expect (typep condition 'org-export-unsupported-syntax) :to-be t)
        (expect (export-core-test-document-snapshot invalid) :to-equal invalid-before)))))

  (it-sequential "checks HTML escaping before allocating a large unescaped run"
    (let* ((small (make-string 1024 :initial-element #\x))
           (text (make-string (* 256 1024) :initial-element #\x)))
      (labels ((measure (input)
                 (measure-allocation-budget
                  (lambda ()
                    (let ((state (org-kit::%make-export-html-state
                                  :limits (make-limits :max-output-length 0))))
                      (lambda () (org-kit::export-html-escape-to-output state :text input)))))))
        (multiple-value-bind (small-bytes small-samples) (measure small)
          (multiple-value-bind (large-bytes large-samples) (measure text)
            (with-soft-assertions
              (loop for (input samples) in (list (list small small-samples) (list text large-samples))
                    do (dolist (sample samples)
                         (let ((condition (allocation-budget-sample-condition sample)))
                           (expect (typep condition (quote org-resource-limit-error)) :to-be t)
                           (when (typep condition (quote org-resource-limit-error))
                             (expect (org-resource-limit-error-limit-name condition) :to-be :max-output-length)
                             (expect (org-resource-limit-error-actual condition) :to-be (length input))))))
              (unless *coverage-run-p*
                (let ((difference (- large-bytes small-bytes))
                      (limit (floor (- (length text) (length small)) 2)))
                  (unless (< difference limit)
                    (format *error-output* "~&HTML allocation difference ~D (limit ~D), small ~S, large ~S~%"
                            difference limit
                            (mapcar (lambda (sample) (list (allocation-budget-sample-bytes sample) (allocation-budget-sample-at-signal sample))) small-samples)
                            (mapcar (lambda (sample) (list (allocation-budget-sample-bytes sample) (allocation-budget-sample-at-signal sample))) large-samples)))
                  (expect (< difference limit) :to-be t)))))))))

  (it-sequential "checks dynamic block output before allocating a source slice"
    (let ((small-size 4096) (large-size (* 256 1024)))
      (labels ((measure (size)
                 (let* ((body (make-string size :initial-element #\x))
                        (prefix (format nil "#+OPTIONS: toc:nil num:nil~%#+BEGIN: populated~%"))
                        (suffix (format nil "~%#+END:~%"))
                        (source (concatenate (quote string) prefix body suffix))
                        (document (make-document source))
                        (block (make-node :dynamic-block :begin 0 :end (length source)
                                          :contents-begin (length prefix)
                                          :contents-end (+ (length prefix) size)))
                        (root (make-node :org-data :children (list block))))
                   (expect (setf (document-root document) root) :to-be root)
                   (expect (typep block (quote node)) :to-be t)
                   (expect (node-contents-begin block) :not :to-be nil)
                   (expect (node-contents-end block) :not :to-be nil)
                   (when (and (node-contents-begin block) (node-contents-end block))
                     (expect (>= (- (node-contents-end block) (node-contents-begin block)) size) :to-be t))
                   (measure-allocation-budget
                    (lambda ()
                      (let ((state (org-kit::%make-export-html-state
                                    :limits (make-limits :max-output-length 2048))))
                        (lambda () (org-kit::export-html-render-code-block state block))))))))
        (multiple-value-bind (small-bytes small-samples) (measure small-size)
          (multiple-value-bind (large-bytes large-samples) (measure large-size)
            (with-soft-assertions
              (dolist (sample (append small-samples large-samples))
                (let ((condition (allocation-budget-sample-condition sample)))
                  (expect (typep condition (quote org-resource-limit-error)) :to-be t)
                  (when (typep condition (quote org-resource-limit-error))
                    (expect (org-resource-limit-error-limit-name condition) :to-be :max-output-length))))
              (let ((difference (- large-bytes small-bytes))
                    (limit (floor (- large-size small-size) 2)))
                (unless (< difference limit)
                  (format *error-output* "~&Dynamic block allocation difference ~D (limit ~D), small ~S, large ~S~%"
                          difference limit
                          (mapcar (lambda (sample) (list (allocation-budget-sample-bytes sample) (allocation-budget-sample-at-signal sample))) small-samples)
                          (mapcar (lambda (sample) (list (allocation-budget-sample-bytes sample) (allocation-budget-sample-at-signal sample))) large-samples)))
                (expect (< difference limit) :to-be t))))))))

  (it-sequential "checks HTML link destinations before concatenating them"
    (let* ((path (make-string (* 256 1024) :initial-element #\x))
           (source (concatenate 'string "https://budget.test/" path))
           (limits (make-limits :max-output-length 128))
           (document (make-document source :limits limits))
           (link (make-node :link :begin 0 :end (length source)
                            :properties (list :type "https" :path path)))
           (root (make-node :org-data :children (list link)))
           (attached (setf (document-root document) root)))
      (export-html-test-catch-error
       (lambda () (export-org document :html)))
      (export-html-test-catch-error
       (lambda () (export-org document :html)))
      (multiple-value-bind (allocated samples)
          (measure-allocation-budget
           (lambda ()
             (let ((state (org-kit::%make-export-html-state :limits limits)))
               (lambda ()
                 (org-kit::export-html-link-destination state link)))))
        (with-soft-assertions
          (expect attached :to-be root)
          (expect (node-type link) :to-be :link)
          (expect (node-property link :type) :to-equal "https")
          (expect (node-property link :path) :to-equal path)
          (dolist (sample samples)
            (let ((condition (allocation-budget-sample-condition sample)))
              (with-soft-assertions
                (expect (typep condition 'org-resource-limit-error) :to-be t)
                (when (typep condition 'org-resource-limit-error)
                  (expect (org-resource-limit-error-limit-name condition)
                          :to-be :max-output-length)))))
          (expect (> (length source) (* 256 1024)) :to-be t)
          (unless *coverage-run-p*
            (expect (< allocated (floor (length source) 2))
                    :to-be t))))))

  (it-sequential "checks HTML attribute values before copying them"
    (let* ((body (make-string (* 256 1024) :initial-element #\x))
           (value (concatenate 'string ":id \"" body "\""))
           (node (make-node :table :properties (list :ATTR_HTML value))))
      (multiple-value-bind (allocated samples)
          (measure-allocation-budget
           (lambda ()
             (let ((state
                     (org-kit::%make-export-html-state
                      :limits (make-limits :max-output-length 128))))
               (lambda () (org-kit::export-html-parse-attributes node state)))))
        (with-soft-assertions
          (dolist (sample samples)
            (let ((condition (allocation-budget-sample-condition sample)))
              (with-soft-assertions
                (expect (typep condition 'org-resource-limit-error) :to-be t)
                (when (typep condition 'org-resource-limit-error)
                  (expect (org-resource-limit-error-limit-name condition)
                          :to-be :max-output-length)))))
          (expect (> (length value) (* 256 1024)) :to-be t)
          (expect (< allocated (floor (length value) 2)) :to-be t)))))

  (it "handles remaining text and empty HTML escape ranges"
    (let ((state (org-kit::%make-export-html-state :limits (make-limits))))
      (with-soft-assertions
        (expect (org-kit::export-html-escaped-output-length
                 :text (string #\") 0 1)
                :to-equal 1)
        (expect (org-kit::export-html-escaped-output-length
                 :attribute (string #\") 0 1)
                :to-equal 6)
        (expect (org-kit::export-html-escape-to-output-range
                 state :text "" 0 0)
                :to-be state)
        (expect (coerce (org-kit::export-html-state-output state) 'string)
                :to-equal ""))))

  (it "checks escaped HTML parts at their exact output boundary"
    (let* ((text (string #\"))
           (parts (list (list text 0)))
           (state (org-kit::%make-export-html-state
                   :limits (make-limits :max-output-length 6)))
           (below-state (org-kit::%make-export-html-state
                         :limits (make-limits :max-output-length 5)))
           (accepted-length
             (prog1 (org-kit::export-html-check-escaped-parts
                     state :attribute parts)
               (org-kit::export-html-escape-to-output-range
                state :attribute text 0 1)))
           (output (coerce (org-kit::export-html-state-output state) 'string))
           (below
             (export-html-test-catch-error
              (lambda ()
                (org-kit::export-html-check-escaped-parts
                 below-state :attribute parts)))))
      (with-soft-assertions
        (expect accepted-length :to-equal 6)
        (expect output :to-equal "&quot;")
        (expect (typep below 'org-resource-limit-error) :to-be t)
        (when (typep below 'org-resource-limit-error)
          (expect (org-resource-limit-error-limit-name below)
                  :to-be :max-output-length)
          (expect (org-resource-limit-error-limit below) :to-be 5)
          (expect (org-resource-limit-error-actual below) :to-be 6)))))
  (it "covers legacy HTML attribute validation and compatibility document rendering"
      (let* ((paragraph-document (parse-org (format nil "Paragraph text.~%")))
             (paragraph (export-html-test-node-of-type paragraph-document :paragraph))
             (heading-document (parse-org (format nil "* Heading~%")))
             (heading (export-html-test-node-of-type heading-document :headline))
             (render-document (parse-org (format nil "#+TITLE: Prepared title~%Body text.~%")))
             (paragraph-state nil)
             (heading-state nil)
             (output nil))
        (setf (node-property paragraph :ATTR_HTML) ":class figure"
              (node-property heading :ATTR_HTML) ":id heading"
              paragraph-state
              (org-kit::%make-export-html-state
               :preparation (org-kit::export-prepare paragraph-document :html)
               :limits (document-limits paragraph-document))
              heading-state
              (org-kit::%make-export-html-state
               :preparation (org-kit::export-prepare heading-document :html)
               :limits (document-limits heading-document))
              output
              (org-kit::export-render-preparation
               (org-kit::export-prepare render-document :html) :html))
        (let ((paragraph-error
               (export-html-test-catch-error
                (lambda ()
                  (org-kit::export-html-render-paragraph
                   paragraph-state paragraph nil))))
              (heading-error
               (export-html-test-catch-error
                (lambda ()
                  (org-kit::export-html-render-node-legacy
                   heading-state heading nil nil)))))
          (with-soft-assertions
           (expect
            (typep paragraph-error
                   (find-symbol "ORG-EXPORT-UNSUPPORTED-SYNTAX" "ORG-KIT"))
            :to-be t)
           (expect
            (and paragraph-error
                 (eq (org-export-unsupported-syntax-feature paragraph-error)
                     :html-attribute))
            :to-be t)
           (expect
            (typep heading-error
                   (find-symbol "ORG-EXPORT-UNSUPPORTED-SYNTAX" "ORG-KIT"))
            :to-be t)
           (expect
            (and heading-error
                 (eq (org-export-unsupported-syntax-feature heading-error)
                     :html-attribute))
            :to-be t)
           (expect (search "Prepared title" output) :to-be-truthy)
           (expect (search "Body text." output) :to-be-truthy)
           (expect (search "</html>" output) :to-be-truthy)))))
  (it "suppresses the legacy HTML title when title is disabled"
      (let* ((document
               (parse-org
                (format nil
                        "#+TITLE: Hidden title~%#+OPTIONS: title:nil~%Body remains.~%")))
             (output
               (org-kit::export-render-preparation
                (org-kit::export-prepare document :html) :html)))
        (with-soft-assertions
          (expect (search "<h1 class=\"title\">Hidden title</h1>" output)
                  :to-be nil)
          (expect (search "Body remains." output) :to-be-truthy))))

(describe "HTML export budget regressions"
  (it "enforces exact character output limits through export-org"
    (let* ((source "Body")
           (expected (export-org (parse-org source) :html))
           (length (length expected))
           (below
             (export-html-test-catch-error
              (lambda ()
                (export-org
                 (parse-org source :limits
                            (make-limits :max-output-length (1- length)))
                 :html))))
           (at (export-org (parse-org source :limits
                                      (make-limits :max-output-length length))
                           :html)))
      (with-soft-assertions
        (expect (typep below 'org-resource-limit-error) :to-be t)
        (when (typep below 'org-resource-limit-error)
          (expect (org-resource-limit-error-limit-name below)
                  :to-be :max-output-length)
          (expect (org-resource-limit-error-limit below) :to-be (1- length))
          (expect (> (org-resource-limit-error-actual below) (1- length))
                  :to-be t))
        (expect at :to-equal expected))))
  (it "uses the filtered body length as the trailer output offset"
    (let* ((source
             (concatenate 'string "Body "
                          (make-string 16384 :initial-element (code-char 120))))
           (backend :fr106-html-filtered-body-offset)
           (registered-p nil)
           (body-filter-input-length 0)
           (expected nil)
           (limit nil)
           (at-limit nil))
      (unwind-protect
           (progn
             (register-derived-export-backend
              backend :html
              :filters
              (list
               (cons :body
                     (list (lambda (value context)
                             (declare (ignore context))
                             (setf body-filter-input-length (length value))
                             "")))))
             (setf registered-p t
                   expected (export-org (parse-org source) backend)
                   limit (- (+ (length expected) body-filter-input-length) 1))
             (setf at-limit
                   (export-org
                    (parse-org
                     source :limits
                     (make-limits
                      :max-output-length limit))
                    backend))
             (with-soft-assertions
               (expect (> body-filter-input-length 4096) :to-be t)
               (expect (plusp (length expected)) :to-be t)
               (expect (search "Body " expected) :to-be nil)
               (expect at-limit :to-equal expected)
               (expect (length at-limit) :to-equal (length expected))))
        (when registered-p
          (unregister-export-backend backend)))))

  (it "exports a programmatic inline code node without source offsets"
    (let* ((document (make-document ""))
           (code (make-node :code))
           (paragraph (make-node :paragraph :children (list code)))
           (root (make-node :org-data :children (list paragraph))))
      (setf (document-root document) root)
      (expect (search "<code></code>" (export-org document :html))
              :to-be-truthy)))

  (it "renders empty and unterminated dynamic source ranges"
    (let* ((nonempty-document (make-document "x"))
           (nonempty-node
             (make-node :dynamic-block :begin 0 :end 1
                        :contents-begin 0 :contents-end 1))
           (nonempty-root (make-node :org-data :children (list nonempty-node)))
           (empty-document (make-document ""))
           (empty-node
             (make-node :dynamic-block :begin 0 :end 0
                        :contents-begin 0 :contents-end 0))
           (empty-root (make-node :org-data :children (list empty-node)))
           (nonempty-state
             (org-kit::%make-export-html-state
              :limits (make-limits :max-output-length 100)))
           (empty-state
             (org-kit::%make-export-html-state
              :limits (make-limits :max-output-length 100)))
           (nonempty-output
             (progn
               (setf (document-root nonempty-document) nonempty-root)
               (org-kit::export-html-render-code-block
                nonempty-state nonempty-node)
               (coerce (org-kit::export-html-state-output nonempty-state)
                       'string)))
           (empty-output
             (progn
               (setf (document-root empty-document) empty-root)
               (org-kit::export-html-render-code-block empty-state empty-node)
               (coerce (org-kit::export-html-state-output empty-state)
                       'string))))
      (with-soft-assertions
        (expect nonempty-output
                :to-equal (format nil "<pre class=\"example\">~%x~%</pre>~%"))
        (expect empty-output
                :to-equal (format nil "<pre class=\"example\">~%~%</pre>~%")))))

  (it-sequential "checks HTML output before copying inline code source text"
    (let* ((body (make-string (* 256 1024) :initial-element #\x))
           (source (concatenate 'string "Before ~" body "~ after"))
           (document
             (parse-org source
                        :limits (make-limits :max-output-length 32)))
           (node (export-html-test-node-of-type document :code))
           (view (org-kit::%make-export-view :node node))
           (input-length (length source)))
      (multiple-value-bind (allocated samples)
          (measure-allocation-budget
           (lambda ()
             (let ((state
                     (org-kit::%make-export-html-state
                      :limits (make-limits :max-output-length 32))))
               (lambda () (org-kit::export-html-render-view state view)))))
        (with-soft-assertions
          (expect (typep node 'node) :to-be t)
          (when (typep node 'node)
            (expect (>= (- (node-end node) (node-begin node))
                        (length body))
                    :to-be t))
          (expect (> input-length (* 256 1024)) :to-be t)
          (dolist (sample samples)
            (let ((condition (allocation-budget-sample-condition sample)))
              (with-soft-assertions
                (expect (typep condition 'org-resource-limit-error) :to-be t)
                (when (typep condition 'org-resource-limit-error)
                  (expect (org-resource-limit-error-limit-name condition)
                          :to-be :max-output-length)
                  (expect (> (org-resource-limit-error-actual condition) 32)
                          :to-be t)))))
          (expect (< allocated (floor input-length 2)) :to-be t)))))
  (it "dispatches heading titles and descriptive terms through registered transcoders"
      (let ((document
             (parse-org
              (format nil
                      "#+OPTIONS: toc:nil~%* Title *bold*~%~%- /Term/ :: description~%")))
            (backend :fr106-html-title-term)
            (registered-p nil)
            (bold-calls 0)
            (italic-calls 0)
            (output nil))
        (unwind-protect
            (progn
              (register-derived-export-backend
               backend :html
               :transcoders
               (list
                (cons :bold
                      (lambda (node view frame context)
                        (declare (ignore node view frame context))
                        (incf bold-calls)
                        "TITLE-OVERRIDE"))
                (cons :italic
                      (lambda (node view frame context)
                        (declare (ignore node view frame context))
                        (incf italic-calls)
                        "TERM-OVERRIDE"))))
              (setf registered-p t
                    output (export-org document backend))
              (with-soft-assertions
               (expect (search "TITLE-OVERRIDE" output) :not :to-be nil)
               (expect (search "<dt>TERM-OVERRIDE</dt>" output)
                       :not :to-be nil)
               (expect bold-calls :to-be 1)
               (expect italic-calls :to-be 1)))
          (when registered-p
            (unregister-export-backend backend)))))
  (it "dispatches view-less children through registered transcoders"
      (let* ((document (parse-org "*child*"))
             (bold (export-html-test-node-of-type document :bold))
             (child (first (node-children bold)))
             (backend :fr106-html-viewless-child)
             (registered-p nil)
             (output nil))
        (unwind-protect
            (progn
              (register-derived-export-backend
               backend :html
               :template
               (lambda (context preamble body trailer)
                 (declare (ignore context preamble trailer))
                 body)
               :renderer
               (lambda (context)
                 (export-render-node
                  context
                  (export-html-test-node-of-type
                   (export-render-context-document context) :bold)))
               :transcoders
               (list
                (cons (node-type child)
                      (lambda (node view frame context)
                        (declare (ignore node view frame context))
                        "VIEWLESS-CHILD"))))
              (setf registered-p t
                    output (export-org document backend))
              (expect output :to-equal "<b>VIEWLESS-CHILD</b>"))
          (when registered-p
            (unregister-export-backend backend)))))
  (it "dispatches anonymous inline footnote children through the registry"
      (let* ((document (parse-org "Before [fn::*inline*]after."))
             (backend :fr106-html-inline-footnote)
             (registered-p nil)
             (output nil))
        (unwind-protect
            (progn
              (register-derived-export-backend
               backend :html
               :template
               (lambda (context preamble body trailer)
                 (declare (ignore context preamble trailer))
                 body)
               :renderer
               (lambda (context)
                 (export-render-node
                  context
                  (export-html-test-node-of-type
                   (export-render-context-document context) :footnote-reference)
                  :mode :inline))
               :transcoders
               (list
                (cons :bold
                      (lambda (node view frame context)
                        (declare (ignore node view frame context))
                        "INLINE-FOOTNOTE-CHILD"))))
              (setf registered-p t
                    output (export-org document backend))
              (expect output :to-equal "INLINE-FOOTNOTE-CHILD"))
          (when registered-p
            (unregister-export-backend backend)))))
  (it "validates ATTR_HTML before invoking the node wrapper"
      (let* ((invalid-document (parse-org (format nil "* Invalid~%")))
             (invalid-heading
              (export-html-test-node-of-type invalid-document :headline))
             (valid-document (parse-org (format nil "* Valid~%")))
             (backend :fr106-html-wrapper-order)
             (registered-p nil)
             (headline-wrapper-calls 0)
             (invalid-condition nil)
             (valid-output nil))
        (setf (node-property invalid-heading :ATTR_HTML) ":id \"invalid\"")
        (unwind-protect
            (progn
              (register-derived-export-backend
               backend :html
               :node-wrapper
               (lambda (node view frame context render-next)
                 (declare (ignore view frame context))
                 (if (eq (node-type node) :headline)
                     (progn
                       (incf headline-wrapper-calls)
                       (funcall render-next
                                "<heading-wrapper>" "</heading-wrapper>"))
                   (funcall render-next "" ""))))
              (setf registered-p t
                    invalid-condition
                    (export-html-test-catch-error
                     (lambda () (export-org invalid-document backend))))
              (with-soft-assertions
               (expect (typep invalid-condition 'org-export-unsupported-syntax)
                       :to-be t)
               (when (typep invalid-condition 'org-export-unsupported-syntax)
                 (expect (org-export-unsupported-syntax-feature invalid-condition)
                         :to-be :html-attribute))
               (expect headline-wrapper-calls :to-be 0))
              (setf valid-output (export-org valid-document backend))
              (with-soft-assertions
               (expect (search "<heading-wrapper>" valid-output) :not :to-be nil)
               (expect (search "</heading-wrapper>" valid-output) :not :to-be nil)
               (expect headline-wrapper-calls :to-be 1)))
          (when registered-p
            (unregister-export-backend backend)))))
  (it "dispatches wrapped list paragraphs through the registry"
      (let* ((document
               (parse-org (format nil "- | cell |~%  paragraph~%")))
             (backend :fr106-html-list-paragraph-wrapper)
             (registered-p nil)
             (paragraph-wrapper-calls 0)
             (output nil))
        (unwind-protect
            (progn
              (register-derived-export-backend
               backend :html
               :node-wrapper
               (lambda (node view frame context render-next)
                 (declare (ignore view frame context))
                 (if (eq (node-type node) :paragraph)
                     (progn
                       (incf paragraph-wrapper-calls)
                       (funcall render-next
                                "<list-paragraph-wrapper>"
                                "</list-paragraph-wrapper>"))
                   (funcall render-next "" ""))))
              (setf registered-p t
                    output (export-org document backend))
              (with-soft-assertions
               (expect
                (search
                 (format nil
                         "</table>~%<list-paragraph-wrapper><p>~%paragraph")
                 output)
                :not :to-be nil)
               (expect
                (search
                 (format nil "</p>~%</list-paragraph-wrapper></li>")
                 output)
                :not :to-be nil)
               (expect paragraph-wrapper-calls :to-be 1)))
          (when registered-p
            (unregister-export-backend backend)))))
  (it "dispatches standalone image paragraphs through the registry"
      (let* ((document
               (parse-org
                (format nil "#+ATTR_HTML: :title \"<tag>&\"~%[[file:image.png]]")))
             (backend :fr106-html-image-wrapper)
             (registered-p nil)
             (link-wrapper-calls 0)
             (output nil))
        (unwind-protect
            (progn
              (register-derived-export-backend
               backend :html
               :node-wrapper
               (lambda (node view frame context render-next)
                 (declare (ignore view frame context))
                 (if (eq (node-type node) :link)
                     (progn
                       (incf link-wrapper-calls)
                       (funcall render-next
                                "<image-wrapper>" "</image-wrapper>"))
                   (funcall render-next "" ""))))
              (setf registered-p t
                    output (export-org document backend))
              (with-soft-assertions
               (expect (search
                        (format nil "class=\"figure\">~%<p><image-wrapper>")
                        output)
                       :not :to-be nil)
               (expect (search "title=\"&lt;tag&gt;&amp;\"" output)
                       :not :to-be nil)
               (expect (search
                        (format nil "</image-wrapper>~%</p>~%</div>")
                        output)
                       :not :to-be nil)
               (expect link-wrapper-calls :to-be 1)))
          (when registered-p
            (unregister-export-backend backend)))))
  (it "renders registered HTML links and images only for safe destinations"
    (let ((backend :html-test-link-results)
          (backend-registered-p nil)
          (image-registered-p nil)
          (link-registered-p nil)
          (output nil))
      (unwind-protect
          (progn
            (register-derived-export-backend backend :html)
            (setf backend-registered-p t)
            (register-export-link-type
             backend "image-scheme"
             (lambda (path description frame context)
               (declare (ignore frame context))
               (make-export-link-result
                :kind :image :destination path :description description)))
            (setf image-registered-p t)
            (register-export-link-type
             backend "link-scheme"
             (lambda (path description frame context)
               (declare (ignore frame context))
               (make-export-link-result
                :kind :link
                :destination (format nil "https://links.example.test/~A" path)
                :description description)))
            (setf link-registered-p t
                  output
                  (export-org
                   (parse-org
                    (format nil
                            "[[image-scheme:https://cdn.example.test/remote.png][Remote image]]~%[[image-scheme:assets/local.png][Local image]]~%[[image-scheme:mailto:images@example.test][Mail image]]~%[[link-scheme:article][Article]]~%"))
                   backend))
            (with-soft-assertions
              (expect (search
                       "<img src=\"https://cdn.example.test/remote.png\" alt=\"Remote image\" />"
                       output)
                      :not :to-be nil)
              (expect (search
                       "<img src=\"assets/local.png\" alt=\"Local image\" />"
                       output)
                      :not :to-be nil)
              (expect (search "src=\"mailto:images@example.test\"" output)
                      :to-be nil)
              (expect (search "Mail image" output) :not :to-be nil)
              (expect (search
                       "href=\"https://links.example.test/article\">Article</a>"
                       output)
                      :not :to-be nil)))
        (when link-registered-p
          (unregister-export-link-type backend "link-scheme"))
        (when image-registered-p
          (unregister-export-link-type backend "image-scheme"))
        (when backend-registered-p
          (unregister-export-backend backend))))))
(describe "Org HTML TOC keyword rendering"
  (it "renders headline, local, table, and listing TOCs"
    (let* ((source
             (format nil
                     "#+OPTIONS: toc:nil num:nil~%#+TOC: headlines 1~%* Alpha~%** Beta~%* Parent~%#+TOC: headlines 1 local~%** Child~%*** Deep~%#+TOC: tables~%#+CAPTION: Table caption~%| Value |~%|-------|~%| x |~%#+TOC: listings~%#+CAPTION: Listing caption~%#+BEGIN_SRC text~%source~%#+END_SRC~%"))
           (output (export-org (parse-org source) :html)))
      (with-soft-assertions
        (expect (search "id=\"table-of-contents\"" output)
                :not :to-be nil)
        (expect (search "id=\"text-table-of-contents-1\"" output)
                :not :to-be nil)
        (expect (search ">Alpha</a>" output) :not :to-be nil)
        (expect (search ">Beta</a>" output) :to-be nil)
        (expect (search ">Child</a>" output) :not :to-be nil)
        (expect (search ">Deep</a>" output) :to-be nil)
        (expect (search "id=\"list-of-tables\"" output)
                :not :to-be nil)
        (expect (search "<span class=\"table-number\">Table 1:</span> Table caption"
                        output)
                :not :to-be nil)
        (expect (search "id=\"list-of-listings\"" output)
                :not :to-be nil)
        (let* ((fancy-output
                 (org-kit::export-render-preparation
                  (org-kit::export-prepare
                   (parse-org
                    (format nil
                            "#+OPTIONS: toc:nil num:nil html5-fancy:t~%#+TOC: headlines 1~%* Fancy heading~%"))
                   :html)
                  :html)))
          (expect (search "<nav id=\"table-of-contents\" role=\"doc-toc\">"
                          fancy-output)
                  :not :to-be nil)
          (expect (search "<div id=\"table-of-contents\"" fancy-output)
                  :to-be nil))
        (expect (search "<span class=\"listing-number\">Listing 1:</span> Listing caption"
                        output)
                :not :to-be nil))))
  (it "preserves the default content class and escapes HTML_CONTENT_CLASS"
    (let* ((default-output (export-org (parse-org "Body") :html))
           (custom-output
             (export-org
              (parse-org
               (format nil
                       "#+HTML_CONTENT_CLASS: article\" data-x=\"value~%Body"))
              :html)))
      (with-soft-assertions
        (expect (search "<div id=\"content\" class=\"content\">"
                        default-output)
                :not :to-be nil)
        (expect (search "class=\"article&quot; data-x=&quot;value\""
                        custom-output)
                :not :to-be nil)
        (expect (search "class=\"article\" data-x=\"value\""
                        custom-output)
                 :to-be nil))))
  (it "rejects invalid HTML OPTIONS values with the named condition"
    (let* ((condition
             (export-html-test-catch-error
              (lambda ()
                (export-org
                 (parse-org "#+OPTIONS: html5-fancy:maybe") :html)))))
      (with-soft-assertions
        (expect (typep condition 'org-export-unsupported-syntax) :to-be t)
        (when (typep condition 'org-export-unsupported-syntax)
          (expect (org-export-unsupported-syntax-backend condition)
                  :to-be :html)
          (expect (org-export-unsupported-syntax-feature condition)
                  :to-be :invalid-option)))))
  (it "rejects unsupported TOC modes with the named condition"
    (let* ((condition
             (export-html-test-catch-error
              (lambda ()
                (export-org (parse-org "#+TOC: unknown") :html)))))
      (with-soft-assertions
        (expect (typep condition 'org-export-error) :to-be t)
        (when (typep condition 'org-export-error)
          (expect (org-export-error-reason condition) :to-be :toc-mode)))))
  (it "leaves standalone local TOC empty"
    (let ((output
           (export-org
            (parse-org
             (format nil
                     "#+OPTIONS: toc:nil num:nil~%#+TOC: local~%* Alpha~%Body"))
            :html)))
      (with-soft-assertions
        (expect (search "table-of-contents" output) :to-be nil)
        (expect (search "Table of Contents" output) :to-be nil))))
  (it "renders recursive headline TOCs with nested sections"
    (let* ((output
             (export-org
              (parse-org
               (format nil
                       "#+OPTIONS: toc:nil num:nil~%#+TOC: headlines 3~%* One~%** Two~%*** Three~%* Four~%"))
              :html))
           (one (search ">One</a>" output))
           (two (search ">Two</a>" output))
           (three (search ">Three</a>" output))
           (four (search ">Four</a>" output)))
      (with-soft-assertions
        (expect (and one two three four (< one two three four)) :to-be t)
        (expect (search "</a><ul>" output) :not :to-be nil))))
  (it "parses HTML preamble and postamble values through export-org"
    (let ((accepted-options
            '("html-preamble:nil"
              "html-preamble:t"
              "html-preamble:\"Quoted preamble\""
              "html-postamble:nil"
              "html-postamble:t"
              "html-postamble:auto"
              "html-postamble:\"Quoted postamble\""))
          (rejected-options
            '("html-preamble:auto"
              "html-postamble:maybe")))
      (dolist (option accepted-options)
        (let ((output
                (export-org
                 (parse-org (format nil "#+OPTIONS: ~A~%Body" option))
                 :html)))
          (with-soft-assertions
            (expect (typep output 'string) :to-be t)
            (expect (search "Body" output) :not :to-be nil))))
      (dolist (option rejected-options)
        (let ((condition
                (export-html-test-catch-error
                 (lambda ()
                   (export-org
                    (parse-org (format nil "#+OPTIONS: ~A~%Body" option))
                    :html)))))
          (with-soft-assertions
            (expect (typep condition 'org-export-unsupported-syntax)
                    :to-be t)
            (when (typep condition 'org-export-unsupported-syntax)
              (expect (org-export-unsupported-syntax-backend condition)
                      :to-be :html)
              (expect (org-export-unsupported-syntax-feature condition)
                      :to-be :invalid-option)))))))
  (it "rejects duplicate headline TOC qualifiers through export-org"
    (let ((condition
            (export-html-test-catch-error
             (lambda ()
               (export-org
                (parse-org
                 (format nil "#+TOC: headlines 1 2~%* One~%** Two~%"))
                :html)))))
      (with-soft-assertions
        (expect (typep condition 'org-export-error) :to-be t)
        (when (typep condition 'org-export-error)
          (expect (org-export-error-reason condition) :to-be :toc-mode)))))
  (it "prints nonstring table captions in HTML table TOCs"
    (let* ((document
             (parse-org
              (format nil
                      "#+OPTIONS: toc:nil num:nil~%#+TOC: tables~%#+CAPTION: Table caption~%| Value |~%|-------|~%| x |~%")))
           (table (export-html-test-node-of-type document :table)))
      (setf (node-property table :caption) 42)
      (let ((output (export-org document :html)))
        (expect (search "<span class=\"table-number\">Table 1:</span> 42"
                        output)
                :not :to-be nil))))
  (it "joins adjacent included paragraphs under the deepest heading"
    (let* ((output
             (export-org
              (parse-org
               (format nil
                       "#+OPTIONS: toc:nil num:nil~%* Host~%#+INCLUDE: \"heading.org\"~%#+INCLUDE: \"tail.org\"~%"))
              :html
              :include-resolver
              (lambda (path parent-source)
                (declare (ignore parent-source))
                (cond
                  ((string= path "heading.org")
                   (format nil "* Imported~%** Intermediate~%*** Nested~%Nested body"))
                  ((string= path "tail.org") "Included tail")))))
           (direct-output
             (export-org
              (parse-org
               (format nil
                       "#+OPTIONS: toc:nil num:nil~%* Host~%#+INCLUDE: \"heading.org\"~%#+INCLUDE: \"tail.org\"~%"))
              :html
              :include-resolver
              (lambda (path parent-source)
                (declare (ignore parent-source))
                (cond
                  ((string= path "heading.org")
                   (format nil "* Imported~%Imported body"))
                  ((string= path "tail.org") "Included tail")))))
           (paragraph-start (search (format nil "<p>~%Nested body") output))
           (body-position (search "Nested body" output))
           (tail-position (search "Included tail" output))
           (paragraph-end
             (and paragraph-start
                  (search "</p>" output :start2 paragraph-start))))
      (with-soft-assertions
       (expect
        (and paragraph-start
             body-position
             tail-position
             paragraph-end
             (< paragraph-start body-position tail-position paragraph-end)
             (not
              (null
               (search
                (format nil "<p>~%Nested body~%Included tail~%</p>")
                output))))
        :to-be
        t)
       (expect
        (search
         (format nil "<p>~%Imported body~%Included tail~%</p>")
         direct-output)
        :not :to-be nil))))
  (it "keeps HTML include paragraphs separate when merge preconditions fail"
    (labels ((section-result (previous-node next-node previous-source next-source
                             &key pending-tail heading-sibling)
               (let* ((previous-view
                        (org-kit::%make-export-view
                         :node previous-node
                         :source-document previous-source))
                      (next-view
                        (org-kit::%make-export-view
                         :node next-node
                         :source-document next-source))
                      (section-view
                        (org-kit::%make-export-view
                         :node (make-node :section)
                         :children (list previous-view)))
                      (heading-view
                        (org-kit::%make-export-view
                         :node (make-node :headline)
                         :children
                         (append (list section-view)
                                 (when heading-sibling
                                   (list heading-sibling)))))
                      (result
                        (org-kit::export-html-append-to-deepest-section
                         heading-view
                         (cons next-view pending-tail))))
                 (values result previous-view next-view)))
             (section-children (heading)
               (org-kit::export-view-children
                (find-if
                 (lambda (view)
                   (eq (node-type (org-kit::export-view-node view)) :section))
                 (org-kit::export-view-children heading))))
             (expect-separated (previous-node next-node previous-source next-source)
               (multiple-value-bind (heading previous-view next-view)
                   (section-result
                    previous-node next-node previous-source next-source)
                 (let ((children (section-children heading)))
                   (with-soft-assertions
                     (expect (length children) :to-be 2)
                     (expect (first children) :to-be previous-view)
                     (expect (second children) :to-be next-view))))))
      (let* ((previous-document (make-document "Previous"))
             (next-document (make-document "Next"))
             (previous-node
               (make-node :paragraph :begin 0 :end 8))
             (next-node
               (make-node :paragraph :begin 0 :end 4)))
        (expect-separated
         (make-node :paragraph :begin 0 :end 8
                    :properties (list :name "marked"))
         next-node previous-document next-document)
        (expect-separated
         previous-node
         (make-node :paragraph :begin 0 :end 4
                    :properties (list :name "marked"))
         previous-document next-document)
        (expect-separated
         (make-node :paragraph :begin 0 :end 8 :post-blank 1)
         next-node previous-document next-document)
        (expect-separated
         previous-node
         (make-node :keyword :begin 0 :end 4
                    :properties (list :key "TITLE"))
         previous-document next-document)
        (let* ((pending-tail
                 (org-kit::%make-export-view
                  :node (make-node :keyword
                                   :properties (list :key "TAIL"))))
               (heading-sibling
                 (org-kit::%make-export-view
                  :node (make-node :keyword
                                   :properties (list :key "SIBLING")))))
          (multiple-value-bind (heading)
              (section-result
               previous-node next-node previous-document next-document
               :pending-tail (list pending-tail)
               :heading-sibling heading-sibling)
            (let* ((heading-children (org-kit::export-view-children heading))
                   (children (org-kit::export-view-children
                              (first heading-children)))
                   (merged-view (first children))
                   (merge-children (org-kit::export-view-children merged-view)))
              (with-soft-assertions
                (expect (length children) :to-be 2)
                (expect (eq (org-kit::export-view-node merged-view)
                            previous-node)
                        :to-be t)
                (expect (second children) :to-be pending-tail)
                (expect (second heading-children) :to-be heading-sibling)
                (expect (length merge-children) :to-be 1)
                (expect
                 (node-property (org-kit::export-view-node
                                 (first merge-children))
                                :value)
                 :to-equal (format nil "~%")))))))))
  (it "routes TOC and ordinary keywords differently in the legacy HTML renderer"
    (let* ((document
             (parse-org
              (format nil
                      "#+OPTIONS: toc:nil num:nil~%#+TITLE: Legacy title~%#+TOC: headlines 1~%* Alpha~%")))
           (ordinary-keyword nil)
           (toc-keyword nil)
           (state
             (org-kit::%make-export-html-state
              :preparation (org-kit::export-prepare document :html)
              :limits (document-limits document))))
      (map-nodes
       (lambda (node)
         (when (eq (node-type node) :keyword)
           (let ((key (node-property node :key)))
             (cond
               ((string-equal (or key "") "TITLE")
                (setf ordinary-keyword node))
               ((string-equal (or key "") "TOC")
                (setf toc-keyword node))))))
       (document-root document))
      (with-soft-assertions
        (expect ordinary-keyword :not :to-be nil)
        (expect toc-keyword :not :to-be nil)
        (when (and ordinary-keyword toc-keyword)
          (org-kit::export-html-render-node-legacy
           state ordinary-keyword nil nil)
          (expect (fill-pointer (org-kit::export-html-state-output state))
                  :to-be 0)
          (org-kit::export-html-render-node-legacy state toc-keyword nil nil)
          (let ((output (org-kit::export-html-state-output state)))
            (expect (search "id=\"table-of-contents\"" output)
                    :not :to-be nil)
            (expect (search "Table of Contents" output)
                    :not :to-be nil)
            (expect (search "Alpha" output)
                    :not :to-be nil))))))
  (it "keeps reordered paragraphs from the same source separate"
    (let* ((document
             (parse-org (format nil "First paragraph~%~%Last paragraph")))
           (paragraphs nil))
      (map-nodes
       (lambda (node)
         (when (eq (node-type node) :paragraph)
           (push node paragraphs)))
       (document-root document))
      (setf paragraphs (nreverse paragraphs))
      (let* ((first-node (first paragraphs))
             (last-node (second paragraphs))
             (previous-view
               (org-kit::%make-export-view
                :node last-node :source-document document))
             (next-view
               (org-kit::%make-export-view
                :node first-node :source-document document))
             (section-view
               (org-kit::%make-export-view
                :node (make-node :section)
                :children (list previous-view)))
             (heading-view
               (org-kit::%make-export-view
                :node (make-node :headline)
                :children (list section-view)))
             (result
               (org-kit::export-html-append-to-deepest-section
                heading-view (list next-view)))
             (section-children
               (org-kit::export-view-children
                (first (org-kit::export-view-children result)))))
        (with-soft-assertions
          (expect (length paragraphs) :to-be 2)
          (expect (node-begin first-node) :to-be 0)
          (expect (node-end last-node)
                  :to-be (length (document-text document)))
          (expect (length section-children) :to-be 2)
          (expect (first section-children) :to-be previous-view)
          (expect (second section-children) :to-be next-view))))))
