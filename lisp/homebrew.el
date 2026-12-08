;;; homebrew.el --- Locate the Homebrew prefix -*- lexical-binding: t; -*-

;;; Commentary:
;; Locate Homebrew even when a graphical Emacs has a minimal PATH.

;;; Code:

(require 'seq)
(require 'subr-x)

(defvar homebrew-executable
  (or (executable-find "brew")
      (seq-find #'file-executable-p
                '("/opt/homebrew/bin/brew" "/usr/local/bin/brew")))
  "Path to the Homebrew executable, or nil if it was not found.")

(defun homebrew-prefix ()
  "Return the Homebrew prefix, or nil if it cannot be determined."
  (when homebrew-executable
    (with-temp-buffer
      (when (zerop (call-process homebrew-executable nil t nil "--prefix"))
        (let ((prefix (string-trim (buffer-string))))
          (unless (string-empty-p prefix) prefix))))))

(provide 'homebrew)

;;; homebrew.el ends here
