;;; amread-mode.el --- Guide reading one word at a time -*- lexical-binding: t; -*-

;;; Time-stamp: <2020-02-02 17:37:14 stardiviner>

;; Authors: stardiviner <numbchild@gmail.com>
;; Package-Requires: ((emacs "24.3"))
;; Package-Version: 0.1
;; Keywords: tools reader
;; homepage: https://github.com/stardiviner/amread-mode

;; amread-mode is free software; you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; amread-mode is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public
;; License for more details.
;;
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Enable amread-mode to highlight one word at a time at a configurable
;; pace.  An active region limits reading to its text; otherwise reading
;; starts at the beginning of the accessible buffer.

;;; Code:

(defgroup amread nil
  "Read text one word at a time."
  :group 'convenience
  :prefix "amread-")

(defun amread--valid-wps-p (value)
  "Return non-nil if VALUE gives a usable timer interval."
  (condition-case nil
      (and (numberp value)
           (> value 0)
           (let ((interval (/ 1.0 value)))
             (< 0 interval (float most-positive-fixnum))))
    (arith-error nil)))

(defcustom amread-wps 3.0
  "Number of words to read per second.
A positive integer or floating-point number is allowed.  Changes take
effect the next time you start or resume reading."
  :type 'number
  :safe #'amread--valid-wps-p
  :group 'amread)

(defface amread-word-face
  '((t :foreground "white" :background "dark green"))
  "Face used to highlight the word being read."
  :group 'amread)

(defvar-local amread--running nil
  "Active reading timer in the current buffer, or nil.")
(defvar-local amread--overlay nil
  "Overlay highlighting the current word.")
(defvar-local amread--position nil
  "Marker from which to search for the next word.")
(defvar-local amread--limit nil
  "Exclusive end marker when reading a region, or nil.")
(defvar-local amread--saved-read-only nil
  "Value of `buffer-read-only' before the current reading timer started.")

(defun amread--update (buffer)
  "Highlight the next word in BUFFER, or finish reading at its limit."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when amread--running
        (save-match-data
          (let ((limit (min (point-max)
                            (if amread--limit
                                (marker-position amread--limit)
                              (point-max)))))
            (goto-char (max (point-min)
                            (min limit (marker-position amread--position))))
            (if (and (< (point) limit)
                     (re-search-forward "\\sw+" limit t))
                (let ((begin (match-beginning 0))
                      (end (match-end 0)))
                  (unless amread--overlay
                    (setq amread--overlay (make-overlay begin end))
                    (overlay-put amread--overlay 'face 'amread-word-face))
                  (move-overlay amread--overlay begin end)
                  (set-marker amread--position end)
                  (goto-char begin))
              (goto-char (max (point-min) limit))
              (amread-mode -1))))))))

(defun amread--start ()
  "Start the current buffer's reading timer if it is not running."
  (unless amread--running
    (unless (amread--valid-wps-p amread-wps)
      (user-error "Reading speed (amread-wps) must be positive and finite"))
    (setq amread--running
          (run-with-timer 0 (/ 1.0 amread-wps) #'amread--update (current-buffer))
          amread--saved-read-only buffer-read-only
          buffer-read-only t)
    (unless amread--position
      (if (use-region-p)
          (progn
            (setq amread--position (copy-marker (region-beginning))
                  amread--limit (copy-marker (region-end)))
            (deactivate-mark))
        (setq amread--position (copy-marker (point-min))))
      (add-hook 'kill-buffer-hook #'amread--reset nil t)
      (add-hook 'change-major-mode-hook #'amread--reset nil t))
    (force-mode-line-update)))

(defun amread--pause ()
  "Stop the timer and remove highlighting without forgetting progress."
  (when amread--running
    (cancel-timer amread--running)
    (setq amread--running nil
          buffer-read-only amread--saved-read-only
          amread--saved-read-only nil))
  (when amread--overlay
    (delete-overlay amread--overlay)
    (setq amread--overlay nil))
  (force-mode-line-update))

(defun amread--reset ()
  "Stop reading and release the current buffer's reading state."
  (amread--pause)
  (when amread--position
    (set-marker amread--position nil))
  (when amread--limit
    (set-marker amread--limit nil))
  (setq amread--position nil
        amread--limit nil)
  (remove-hook 'kill-buffer-hook #'amread--reset t)
  (remove-hook 'change-major-mode-hook #'amread--reset t))

(defun amread-mode-enable ()
  "Enable amread mode."
  (interactive)
  (amread-mode 1))

(defun amread-mode-disable ()
  "Disable amread mode."
  (interactive)
  (amread-mode -1))

(defvar amread-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'amread-mode-disable)
    (define-key map (kbd "SPC") #'amread-pause-or-resume)
    (define-key map [remap keyboard-quit] #'amread-mode-disable)
    map)
  "Keymap for amread-mode buffers.")

;;;###autoload
(define-minor-mode amread-mode
  "Highlight one word at a time in the current buffer.
Read the active region, or start at the beginning of the accessible
buffer if no region is active.  Press \\[amread-pause-or-resume] to pause
or resume, or \\[amread-mode-disable] to stop reading."
  :group 'amread
  :lighter (:eval (if amread--running " Reading" " Reading paused"))
  :keymap amread-mode-map
  (if amread-mode
      (condition-case err
          (amread--start)
        (error
         (setq amread-mode nil)
         (amread--reset)
         (signal (car err) (cdr err))))
    (amread--reset)))

(defun amread-start ()
  "Start or resume assisted reading in the current buffer."
  (interactive)
  (if amread-mode
      (amread--start)
    (amread-mode-enable)))

(defun amread-stop ()
  "Pause assisted reading in the current buffer."
  (interactive)
  (amread--pause))

(defun amread-pause-or-resume ()
  "Pause or resume assisted reading."
  (interactive)
  (if amread--running
      (amread-stop)
    (amread-start)))

(provide 'amread-mode)

;;; amread-mode.el ends here
