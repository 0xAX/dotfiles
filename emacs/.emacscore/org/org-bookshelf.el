;;; org-bookshelf.el --- Book covers from the web in Org  -*- lexical-binding: t -*-

;; Org shows only local images inline, so a cover from the web is first
;; downloaded into a covers/ directory next to the Org file and then linked
;; with a relative [[file:...]] link.  `org-startup-with-inline-images'
;; (set in orgmode.el) makes it show up when the file is opened.
;;
;;   `org-insert-image-from-url' - any image from a URL, at point
;;   `org-bookshelf-add-book'    - a new book heading with its cover
;;
;; Both accept either a URL or an ISBN; an ISBN is looked up on Open Library.
;;
;; When the Org file itself is encrypted (.org.gpg), the image is stored
;; encrypted too, as covers/<hash>.jpg.gpg, with the reading-notes
;; passphrase (`org-reading-passphrase' in orgmode.el), symmetrically like
;; the notes.  Org cannot show such a file by itself, so
;; `org-bookshelf--create-gpg-image' decrypts it in memory for the preview.
;; The passphrase is asked once per session, the first time it is needed.

(require 'org)
(require 'url)
(require 'epg)
(require 'image-file)

(defvar org-bookshelf-covers-directory "covers/"
  "Directory for downloaded images, relative to the Org file.")

(defvar org-bookshelf-cover-width 200
  "Display width in pixels written into #+attr_org above each cover.")

(defvar org-bookshelf-encrypt 'auto
  "Whether downloaded images are stored encrypted.
`auto' encrypts them when the Org file is a .gpg file, t always, nil never.")

(defvar org-bookshelf-statuses '("TO-READ" "READING" "DONE")
  "Statuses offered by `org-bookshelf-add-book', stored in :STATUS:.")

;; nil: use the #+attr_org :width of an image when it has one, and its
;; real size otherwise, so images without the attribute look as before.
(setq org-image-actual-width nil)

(defun org-bookshelf--isbn-p (string)
  "Return the ISBN in STRING without dashes or spaces, or nil."
  (let ((digits (replace-regexp-in-string "[- ]" "" string)))
    (when (string-match-p "\\`\\([0-9]\\{9\\}[0-9Xx]\\|[0-9]\\{13\\}\\)\\'" digits)
      digits)))

(defun org-bookshelf--source-url (input)
  "Turn INPUT, a URL or an ISBN, into the URL to download."
  (let ((isbn (org-bookshelf--isbn-p input)))
    (if isbn
        ;; default=false: a 404 instead of a 1x1 placeholder when not found
        (format "https://covers.openlibrary.org/b/isbn/%s-L.jpg?default=false" isbn)
      input)))

;;; Encryption

(defvar org-reading-passphrase)         ; orgmode.el

(defun org-bookshelf--passphrase (&optional confirm)
  "Return the reading-notes passphrase, asking for it if not known yet.
With CONFIRM, ask twice: used before encrypting, where a typo would
leave an image that nothing can open."
  (or org-reading-passphrase
      (setq org-reading-passphrase
            (read-passwd "Passphrase for reading notes: " confirm))))

(defun org-bookshelf--context ()
  "Return an epg context that answers with the reading-notes passphrase.
`epg-pinentry-mode' is `loopback' (gpg.el), so the callback is used."
  (let ((context (epg-make-context 'OpenPGP)))
    (setf (epg-context-armor context) nil)
    (epg-context-set-passphrase-callback
     context
     (cons (lambda (&rest _) (copy-sequence org-reading-passphrase)) nil))
    context))

(defun org-bookshelf--encrypt-p ()
  "Return non-nil if images for the current buffer are stored encrypted."
  (if (eq org-bookshelf-encrypt 'auto)
      (and buffer-file-name (string-suffix-p ".gpg" buffer-file-name))
    org-bookshelf-encrypt))

(defun org-bookshelf--encrypt-file (from to)
  "Encrypt the file FROM symmetrically into the file TO."
  (org-bookshelf--passphrase t)
  ;; File to file: with the data on stdin (`epg-encrypt-string') gpg shares
  ;; it with --command-fd 0 and epg never sees the process finish.
  (epg-encrypt-file (org-bookshelf--context) from nil to))

(defvar org-bookshelf--give-up nil
  "Non-nil after a failed decryption, until the current command ends.
Keeps a wrong or cancelled passphrase from asking again for every image.")

(defun org-bookshelf--decrypt (file)
  "Return the decrypted contents of FILE as a unibyte string, or nil."
  (unless org-bookshelf--give-up
    (condition-case err
        (progn
          (org-bookshelf--passphrase)
          (let ((data (epg-decrypt-file (org-bookshelf--context) file nil)))
            (if (multibyte-string-p data) (string-to-unibyte data) data)))
      ((quit error)
       (setq org-reading-passphrase nil
             org-bookshelf--give-up t)
       (run-at-time 0 nil (lambda () (setq org-bookshelf--give-up nil)))
       (message "Cannot decrypt %s: %s" (file-name-nondirectory file)
                (if (eq (car err) 'quit) "cancelled" (error-message-string err)))
       nil))))

(defun org-bookshelf--max-width ()
  "Return the :max-width for an image, as `org--create-inline-image' does."
  (pcase org-image-max-width
    ('fill-column (* fill-column (frame-char-width (selected-frame))))
    ('window (window-width nil t))
    ((pred integerp) org-image-max-width)
    ((pred floatp) (floor (* org-image-max-width (window-width nil t))))
    (_ nil)))

(defun org-bookshelf--create-gpg-image (orig file width)
  "Around advice for `org--create-inline-image': show encrypted images.
For FILE ending in .gpg build the image from its decrypted contents;
call ORIG with FILE and WIDTH for every other file."
  (if (not (string-suffix-p ".gpg" file))
      (funcall orig file width)
    (when-let* ((data (org-bookshelf--decrypt file)))
      (create-image data nil t
                    :width width
                    :max-width (org-bookshelf--max-width)
                    :scale 1))))

(advice-add 'org--create-inline-image :around #'org-bookshelf--create-gpg-image)

;; `org-link-preview-file' only previews files matching
;; `image-file-name-regexp', and img.jpg.gpg does not.
(add-to-list 'image-file-name-regexps
             "\\.\\(?:jpe?g\\|png\\|gif\\|webp\\|svg\\)\\.gpg\\'")

;;; Download

(defun org-bookshelf--download (input)
  "Download the image named by INPUT next to the current Org file.
Return its path relative to the file's directory.  The file name is a
hash of the URL, so that it does not give away what the notes are about."
  (unless buffer-file-name
    (user-error "Save the buffer to a file first"))
  (let* ((url (org-bookshelf--source-url input))
         (dir (expand-file-name org-bookshelf-covers-directory
                                (file-name-directory buffer-file-name)))
         (tmp (make-temp-file "org-bookshelf-")))
    (make-directory dir t)
    (unwind-protect
        (progn
          (message "Downloading %s..." url)
          (condition-case err
              (url-copy-file url tmp t)
            (error (user-error "Could not download %s: %s"
                               url (error-message-string err))))
          (let ((type (image-type-from-file-header tmp)))
            (unless type
              (user-error "%s is not an image" url))
            (let* ((name (format "%s.%s%s" (substring (sha1 url) 0 16)
                                 (if (eq type 'jpeg) "jpg" type)
                                 (if (org-bookshelf--encrypt-p) ".gpg" "")))
                   (file (expand-file-name name dir)))
              (if (org-bookshelf--encrypt-p)
                  (org-bookshelf--encrypt-file tmp file)
                (copy-file tmp file t))
              (file-relative-name file (file-name-directory buffer-file-name)))))
      (delete-file tmp))))

(defun org-bookshelf--insert-image (file)
  "Insert a link to FILE with a width attribute, and show it."
  (insert (format "#+attr_org: :width %d\n[[file:%s]]\n"
                  org-bookshelf-cover-width file))
  (org-link-preview-region nil t))

(defun org-insert-image-from-url (input)
  "Download the image at INPUT (a URL or an ISBN) and insert it at point."
  (interactive "sImage URL or ISBN: ")
  (unless (bolp) (insert "\n"))
  (org-bookshelf--insert-image (org-bookshelf--download input)))

(defun org-bookshelf-add-book (title author input status)
  "Add a book heading with TITLE, AUTHOR, STATUS and the cover from INPUT.
INPUT is a cover URL or an ISBN; leave it empty for no cover.  The
heading goes at the end of the current subtree's parent level, or at
the end of the buffer when point is before the first heading."
  (interactive
   (list (read-string "Title: ")
         (read-string "Author: ")
         (read-string "Cover URL or ISBN (empty for none): ")
         (completing-read "Status: " org-bookshelf-statuses nil t
                          nil nil (car org-bookshelf-statuses))))
  (let ((cover (unless (string-empty-p input)
                 (org-bookshelf--download input)))
        (level (or (org-current-level) 1)))
    (if (org-before-first-heading-p)
        (goto-char (point-max))
      (org-end-of-subtree t t))
    (unless (bolp) (insert "\n"))
    (insert (make-string level ?*) " " title "\n"
            ":PROPERTIES:\n"
            ":AUTHOR: " author "\n"
            ":STATUS: " status "\n"
            ":ADDED: " (format-time-string "[%Y-%m-%d %a]") "\n"
            (if (org-bookshelf--isbn-p input)
                (concat ":ISBN: " (org-bookshelf--isbn-p input) "\n")
              "")
            ":END:\n")
    (when cover
      (org-bookshelf--insert-image cover))))

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c o b") #'org-bookshelf-add-book)
  (define-key org-mode-map (kbd "C-c o i") #'org-insert-image-from-url))
