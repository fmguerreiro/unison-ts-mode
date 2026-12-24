;;; corpus.el --- Batch snapshots for compare-corpus.py -*- lexical-binding: t; -*-

(require 'json)
(require 'treesit)

(defun corpus-errors (root)
  (let ((stack (list root)) errors)
    (while stack
      (let ((node (pop stack)))
        (when (treesit-node-check node 'has-error)
          (when (or (treesit-node-check node 'missing)
                    (equal (treesit-node-type node) "ERROR"))
            (push (vector (treesit-node-start node) (treesit-node-end node)
                          (treesit-node-type node)) errors))
          (dotimes (i (treesit-node-child-count node))
            (push (treesit-node-child node i) stack)))))
    (vconcat errors)))

(defun corpus-faces ()
  (let ((pos (point-min)) faces)
    (while (< pos (point-max))
      (let ((end (next-single-property-change pos 'face nil (point-max)))
            (face (get-text-property pos 'face)))
        (when face (push (vector pos end face) faces))
        (setq pos end)))
    (vconcat (nreverse faces))))

(defun corpus-snapshot (source parse-only)
  (with-temp-buffer
    (insert source)
    (if parse-only
        (let ((parser (treesit-parser-create 'unison)))
          `((errors . ,(corpus-errors (treesit-parser-root-node parser)))))
      (unison-ts-mode)
      (unless (treesit-parser-list) (error "Mode did not activate a parser"))
      (let ((start (current-time)))
        (font-lock-ensure)
        `((seconds . ,(float-time (time-since start)))
          (errors . ,(corpus-errors (treesit-buffer-root-node 'unison)))
          (faces . ,(corpus-faces)))))))

(let* ((grammar (pop command-line-args-left))
       (cases (pop command-line-args-left))
       (parse-only (equal (pop command-line-args-left) "--parse-only")))
  (setq treesit-extra-load-path (list grammar)
        coding-system-for-write 'utf-8-unix)
  (unless parse-only
    (require 'unison-ts-mode)
    (setq unison-ts-grammar-install nil))
  (unless (treesit-ready-p 'unison t) (error "Cannot load the corpus grammar"))
  (message "Emacs %s, grammar %s%s" emacs-version grammar
           (if parse-only " (parse only)" ""))
  (with-temp-buffer
    (insert-file-contents cases)
    (while (not (eobp))
      (let* ((input (json-parse-string (buffer-substring-no-properties
                                        (point) (line-end-position))))
             (snapshot (condition-case err
                           (corpus-snapshot (gethash "source" input) parse-only)
                         (error `((exception . ,(error-message-string err)))))))
        (princ (json-encode (cons (cons 'id (gethash "id" input)) snapshot)))
        (terpri))
      (forward-line 1))))

;;; corpus.el ends here
