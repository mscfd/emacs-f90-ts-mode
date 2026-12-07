(defvar-local f90-ts--breakpoint-positions nil
  "List of buffer positions (points) representing breakpoint candidates.")

(defvar-local f90-ts--breakpoint-index 0
  "The current index in `f90-ts--breakpoint-positions'.")

(defvar-local f90-ts--breakpoint-overlay nil
  "Overlay used to preview the current breakpoint selection.")

(defvar-local f90-ts--breakpoint-at-end nil
  "Internal flag tracking whether we are at the end of a block.")

(defun f90-ts--breakpoint-cleanup ()
  "Clean up overlays and disable the interactive breakpoint mode."
  (when (overlayp f90-ts--breakpoint-overlay)
    (delete-overlay f90-ts--breakpoint-overlay))
  (setq f90-ts--breakpoint-overlay nil)
  (f90-ts-breakpoint-mode -1)
  (message "Breakpoint selection ended."))

(defun f90-ts--breakpoint-update-preview ()
  "Update the cursor position and overlay preview based on the current index."
  (let* ((positions f90-ts--breakpoint-positions)
         (idx f90-ts--breakpoint-index)
         (target-pos (nth idx positions)))
    (when target-pos
      (goto-char target-pos)
      ;; Update or create the preview overlay
      (if f90-ts--breakpoint-overlay
          (move-overlay f90-ts--breakpoint-overlay target-pos (1+ target-pos))
        (setq f90-ts--breakpoint-overlay (make-overlay target-pos (1+ target-pos))))
      (overlay-put f90-ts--breakpoint-overlay 'face 'highlight)
      ;; Keep the user informed with a non-blocking message
      (message "Breakpoint %d/%d: [RET] confirm, [left/right] move, [q] skip, [C-g] abort"
               (1+ idx) (length positions)))))

;; --- Navigation Commands for our Mode ---

(defun f90-ts-breakpoint-next ()
  "Move to the next breakpoint candidate."
  (interactive)
  (setq f90-ts--breakpoint-index (mod (1+ f90-ts--breakpoint-index) 
                                      (length f90-ts--breakpoint-positions)))
  (f90-ts--breakpoint-update-preview))

(defun f90-ts-breakpoint-prev ()
  "Move to the previous breakpoint candidate."
  (interactive)
  (setq f90-ts--breakpoint-index (mod (1- f90-ts--breakpoint-index) 
                                      (length f90-ts--breakpoint-positions)))
  (f90-ts--breakpoint-update-preview))

(defun f90-ts-breakpoint-home ()
  "Go to the first breakpoint candidate."
  (interactive)
  (setq f90-ts--breakpoint-index 0)
  (f90-ts--breakpoint-update-preview))

(defun f90-ts-breakpoint-end ()
  "Go to the last breakpoint candidate."
  (interactive)
  (setq f90-ts--breakpoint-index (1- (length f90-ts--breakpoint-positions)))
  (f90-ts--breakpoint-update-preview))

(defun f90-ts-breakpoint-confirm ()
  "Confirm the current breakpoint selection and run your action."
  (interactive)
  (let ((chosen-pos (nth f90-ts--breakpoint-index f90-ts--breakpoint-positions)))
    (f90-ts--breakpoint-cleanup)
    ;; --- CALL YOUR ACTUAL BREAKPOINT INSERTION FUNCTION HERE ---
    ;; e.g., (f90-ts--insert-breakpoint-at chosen-pos)
    (message "Breakpoint confirmed at %d!" chosen-pos)))

(defun f90-ts-breakpoint-abort ()
  "Abort the breakpoint selection."
  (interactive)
  (f90-ts--breakpoint-cleanup)
  (message "Breakpoint selection aborted."))

;; --- Define the Keymap and Mode ---

(defvar f90-ts-breakpoint-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "<right>") 'f90-ts-breakpoint-next)
    (define-key map (kbd "C-n")     'f90-ts-breakpoint-next)
    (define-key map (kbd "<left>")  'f90-ts-breakpoint-prev)
    (define-key map (kbd "C-p")     'f90-ts-breakpoint-prev)
    (define-key map (kbd "<home>")  'f90-ts-breakpoint-home)
    (define-key map (kbd "<end>")   'f90-ts-breakpoint-end)
    (define-key map (kbd "RET")     'f90-ts-breakpoint-confirm)
    (define-key map (kbd "C-m")     'f90-ts-breakpoint-confirm)
    (define-key map (kbd "q")       'f90-ts-breakpoint-abort)
    (define-key map (kbd "C-g")     'f90-ts-breakpoint-abort)
    map)
  "Keymap for `f90-ts-breakpoint-mode'.")

(define-minor-mode f90-ts-breakpoint-mode
  "A non-blocking, interactive mode for picking a code breakpoint."
  :init-value nil
  :lighter " [BP-Pick]"
  :keymap f90-ts-breakpoint-mode-map)

;; --- Entry Point (Replaces your old blocking loop initiator) ---

(defun f90-ts-start-breakpoint-selection (positions &optional at-end)
  "Initialize a non-blocking breakpoint selection."
  (interactive)
  (unless positions
    (user-error "No breakpoint candidates available"))
  ;; Initialize state variables
  (setq f90-ts--breakpoint-positions positions
        f90-ts--breakpoint-index 0
        f90-ts--breakpoint-at-end at-end)
  ;; Enable the minor mode
  (f90-ts-breakpoint-mode 1)
  ;; Show the initial state
  (f90-ts--breakpoint-update-preview))
