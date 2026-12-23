;;; corpus.el --- Batch snapshots for compare-corpus.py -*- lexical-binding: t; -*-

(require 'json)
(require 'unison-ts-mode)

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

(defun corpus-snapshot (source)
  (with-temp-buffer
    (insert source)
    (unison-ts-mode)
    (unless (treesit-parser-list) (error "Mode did not activate a parser"))
    (let ((start (current-time)))
      (font-lock-ensure)
      `((seconds . ,(float-time (time-since start)))
        (errors . ,(corpus-errors (treesit-buffer-root-node 'unison)))
        (faces . ,(corpus-faces))))))

(setq treesit-extra-load-path (list (pop command-line-args-left))
      unison-ts-grammar-install nil
      coding-system-for-write 'utf-8-unix)
(unless (treesit-ready-p 'unison t) (error "Cannot load the corpus grammar"))
(message "Emacs %s, grammar %s" emacs-version (car treesit-extra-load-path))
(with-temp-buffer
  (insert-file-contents (pop command-line-args-left))
  (while (not (eobp))
    (let* ((input (json-parse-string (buffer-substring-no-properties
                                      (point) (line-end-position))))
           (snapshot (condition-case err
                         (corpus-snapshot (gethash "source" input))
                       (error `((exception . ,(error-message-string err)))))))
      (princ (json-encode (cons (cons 'id (gethash "id" input)) snapshot)))
      (terpri))
    (forward-line 1)))

;;; corpus.el ends here
