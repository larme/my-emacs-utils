;;; my-utils.el --- Personal utility commands -*- lexical-binding: t; -*-

;;; Commentary:

;; Miscellaneous personal utility commands.

;;; Code:

(require 'subr-x)

(defun my/copy-to-tmux ()
  "Copy the active region, or the entire buffer, to the tmux paste buffer."
  (interactive)
  (unless (executable-find "tmux")
    (user-error "Cannot find the tmux executable"))
  (let ((region-active (use-region-p))
        (output-buffer (generate-new-buffer " *tmux load-buffer*")))
    (unwind-protect
        (save-restriction
          (unless region-active
            (widen))
          (let* ((start (if region-active (region-beginning) (point-min)))
                 (end (if region-active (region-end) (point-max)))
                 (coding-system-for-write 'utf-8-unix)
                 (status (call-process-region
                          start end "tmux" nil (list output-buffer t) nil
                          "load-buffer" "-")))
            (unless (and (integerp status) (zerop status))
              (let ((details
                     (with-current-buffer output-buffer
                       (string-trim (buffer-string)))))
                (user-error "Tmux load-buffer failed%s"
                            (if (string-empty-p details)
                                ""
                              (format ": %s" details)))))
            (message "Copied %d character%s to the tmux paste buffer"
                     (- end start)
                     (if (= (- end start) 1) "" "s"))))
      (kill-buffer output-buffer))))

(defun my/rex-copy-string (text)
  "Copy TEXT to the Rex (local) clipboard via OSC 52."
  (if (display-graphic-p)
      (gui-set-selection 'CLIPBOARD text)
    (let* ((bytes (encode-coding-string text 'utf-8))
           (b64 (base64-encode-string bytes t))
           (seq (format "\e]52;c;%s\e\\" b64)))
      (when (getenv "TMUX")
        (setq seq (format "\ePtmux;%s\e\\"
                          (replace-regexp-in-string "\e" "\e\e" seq))))
      (send-string-to-terminal seq))))

(defun my/rex-copy-region (beg end)
  "Copy active region (or latest kill) to the Rex clipboard."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list nil nil)))
  (let ((text (if (and beg end)
                  (buffer-substring-no-properties beg end)
                (current-kill 0 t))))
    (my/rex-copy-string text)
    (when (use-region-p)
      (deactivate-mark))
    (message "Copied %d chars to Rex clipboard" (length text))))

(provide 'my-utils)

;;; my-utils.el ends here
