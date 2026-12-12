;;;; -- Source Checks --

;;; Run cheque on the project source. Pass command line arguments to CHEQUE:MAIN.
;;; Keep the tools outside the ASDF source tree because Mallet includes a copy of ASDF.
;;; Use a separate cache directory for each set of files under checks/.
;;; Check for updates to cheque at most once an hour.

(require :asdf)
;; Load the tools from the cache even if there are local checkouts.
(asdf:initialize-source-registry '(:source-registry :ignore-inherited-configuration))
(require :sb-md5)

(defparameter *check-floating-tools* '("cheque")
  "The development tools that follow their default branch instead of the lock.")

(defparameter *check-refresh-seconds* 3600
  "The interval between checks for updates, in seconds.")

(defun check--tool-files (root)
  "Return the files under checks/ in ROOT in alphabetical order."
  (sort (uiop:directory-files (merge-pathnames "checks/" root))
        #'string<
        :key #'file-namestring))

(defun check--tool-root (root)
  "Return the cache directory for the tools defined under ROOT."
  (let ((digest (sb-md5:md5sum-string
                 (with-output-to-string (stream)
                   (dolist (file (check--tool-files root))
                     (write-string (file-namestring file) stream)
                     (write-char #\Nul stream)
                     (write-string (uiop:read-file-string file) stream)
                     (write-char #\Nul stream)))
                 :external-format ':utf-8)))
    (uiop:xdg-cache-home "cheque/tools/" (format nil "~(~{~2,'0x~}~)/" (coerce digest 'list)))))

(defun check--run-qlot (tools &rest projects)
  "Install the tools in TOOLS or update PROJECTS. Return T on success.
Run Qlot in a separate process with the default ASDF configuration."
  (let ((form `(progn
                 (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
                 (funcall (intern "QUICKLOAD" "QL") :qlot :silent t)
                 (progv (list (find-symbol "*PROJECT-ROOT*" "QLOT"))
                     (list ,(uiop:native-namestring tools))
                   ,(if projects
                        `(funcall (find-symbol "UPDATE" "QLOT") ',projects)
                        `(funcall (find-symbol "INSTALL" "QLOT")))))))
    (zerop (nth-value 2 (uiop:run-program (list (uiop:native-namestring sb-ext:*runtime-pathname*)
                                                "--noinform" "--non-interactive" "--no-userinit"
                                                "--eval" (with-standard-io-syntax
                                                           (prin1-to-string form)))
                                          :directory           tools
                                          :output              ':interactive
                                          :error-output        ':interactive
                                          :ignore-error-status t)))))

(defun check--tools-complete-p (tools)
  "Check that all Git dependencies in the qlfile under TOOLS are installed."
  (every (lambda (line)
           (let ((words (uiop:split-string line :separator " ")))
             (or (not (equal (first words) "git"))
                 (and (uiop:subdirectories
                       (merge-pathnames (format nil ".qlot/dists/~A/software/" (second words)) tools))
                      t))))
         (uiop:read-file-lines (merge-pathnames "qlfile" tools))))

(defun check--touch (file)
  "Write the name of FILE to it to update the modification time."
  (with-open-file (stream file :direction ':output :if-exists ':supersede)
    (write-line (file-namestring file) stream)))

(defun check--ensure-tools (root)
  "Install or update the tools for ROOT and return the path to setup.lisp."
  (let* ((tools     (check--tool-root root))
         (installed (merge-pathnames "installed" tools))
         (refreshed (merge-pathnames "refreshed" tools)))
    (unless (probe-file installed)
      (format t "~&Installing the locked development tools.~%")
      (finish-output)
      (dolist (file (check--tool-files root))
        (uiop:copy-file file (ensure-directories-exist (merge-pathnames (file-namestring file) tools))))
      (unless (and (check--run-qlot tools) (check--tools-complete-p tools))
        (format t "~&Failed to install the development tools.~%")
        (uiop:delete-directory-tree tools :validate t)
        (uiop:quit 2))
      (check--touch installed))
    (when (or (not (probe-file refreshed))
              (> (- (get-universal-time) (file-write-date refreshed)) *check-refresh-seconds*))
      (format t "~&Refreshing ~{~A~^, ~}.~%" *check-floating-tools*)
      (finish-output)
      (if (apply #'check--run-qlot tools *check-floating-tools*)
          (check--touch refreshed)
          (format t "~&Could not update the development tools. Using the installed versions.~%")))
    (merge-pathnames ".qlot/setup.lisp" tools)))

(let ((root (uiop:pathname-parent-directory-pathname
             (uiop:pathname-directory-pathname (truename *load-truename*)))))
  (load (check--ensure-tools root))
  (asdf:load-system "cheque")
  (uiop:quit (uiop:symbol-call '#:cheque '#:main (uiop:command-line-arguments) :root root)))
