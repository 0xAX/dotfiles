;;; .emacs --- Latex and org-mode configuration  -*- lexical-binding: t -*-

(require 'org)

;; Set to nil here, because its incompatible with viewing the agenda
(setq org-startup-with-latex-preview nil)

;; Set latex live preview backend
(setq org-preview-latex-default-process 'dvisvgm)

;; Set Latex formatting options
(setq org-format-latex-options
        (plist-put org-format-latex-options :background nil))
;; Previews render at a fixed pt size that ignores the frame font, so the
;; right size differs per machine.  Hostnames are all `fedora', so key it on
;; the panel model sway reports (`swaymsg -t get_outputs' -> "model").
;;
;; Org multiplies :scale by the DPI it works out from the monitor's physical
;; size (`org--get-display-dpi') and by the backend's :image-size-adjust (1.7
;; for dvisvgm).  What that DPI is depends on the Emacs build: the laptop
;; panel used to be reported as 96 and is now reported as its real 160, which
;; blew a fixed :scale up by 1.67x.  So the table holds the scale as it looks
;; at 96 dpi and `my-org-latex-scale' divides the reported DPI back out.
(defvar my-org-latex-scale-by-monitor
  '(("0x41A0" . 1.8))  ; laptop: 1920x1200 14" panel
  "LaTeX preview scale, as it looks at 96 dpi, keyed by sway output model.")

(defun my-org-latex-scale ()
  "Preview scale for this machine's panel, see `my-org-latex-scale-by-monitor'.
Unknown panels and sessions without sway fall back to following the font
size: 1.0 matched 13pt text, 22pt on the 4K panel gives ~1.7."
  (let ((at-96 (cdr (assoc (emacs-output-model) my-org-latex-scale-by-monitor))))
    (if at-96
        (let ((dpi (and (display-graphic-p)
                        (fboundp 'org--get-display-dpi)
                        (ignore-errors (org--get-display-dpi)))))
          (if (and dpi (> dpi 0)) (/ (* at-96 96.0) dpi) at-96))
      (/ (string-to-number (get-font-size)) 13.0))))

(setq org-format-latex-options
      (plist-put org-format-latex-options :scale (my-org-latex-scale)))
(when (equal current-theme 'nord)
  (setq org-format-latex-options
        (plist-put org-format-latex-options :foreground "White")))

;; \qed entity for the end of proofs: shown as ∎ with `org-pretty-entities',
;; exported as $\blacksquare$ to LaTeX (safe for pdflatex) and ∎ elsewhere
(add-to-list 'org-entities-user
             '("qed" "\\blacksquare" t "&#8718;" "[]" "[]" "∎"))
