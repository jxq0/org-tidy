;;; org-tidy.el --- A minor mode to tidy org-mode buffers -*- lexical-binding: t; -*-

;; Copyright (C) 2023 Xuqing Jia

;; Author: Xuqing Jia <jxq@jxq.me>
;; URL: https://github.com/jxq0/org-tidy
;; Version: 0.1
;; Package-Requires: ((emacs "27.1") (dash "2.19.1"))
;; Keywords: convenience, org

;;; License:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; A minor mode to tidy org-mode buffers.

(require 'org)
(require 'org-element)
(require 'dash)

(eval-when-compile
  (require 'org))

(defun org-tidy--get-element-pos (element type)
  "Get position of TYPE from ELEMENT based on org version."
  (if (version< org-version "9.7")
      ;; 老版本使用 property
      (org-element-property type element)
    ;; 新版本使用函数
    (pcase type
      (:begin (org-element-begin element))
      (:end (org-element-end element))
      (_ (org-element-property type element)))))

;;; Code:

(defgroup org-tidy nil
  "A minor mode to tidy `org-mode' buffers."
  :prefix "org-tidy-"
  :group 'convenience)

(defcustom org-tidy-properties-style 'inline
  "How to tidy property drawers."
  :group 'org-tidy
  :type '(choice
          (const :tag "Show fringe bitmap" fringe)
          (const :tag "Show inline symbol" inline)
          (const :tag "Completely invisible" invisible)))

(defcustom org-tidy-top-property-style 'invisible
  "How to tidy the topmost property drawer."
  :group 'org-tidy
  :type '(choice
          (const :tag "Completely invisible" invisible)
          (const :tag "Keep" keep)))

(defcustom org-tidy-properties-inline-symbol "♯"
  "The inline symbol."
  :group 'org-tidy
  :type 'string)

(defcustom org-tidy-property-drawer-indicators nil
  "Indicators for important properties in property drawers.
When non-nil, each entry specifies a property key and how to display its
inline indicator when that property is present in a tidied property drawer.
Multiple matching properties produce multiple indicators in the order they
appear in this list.

Each entry may be:
- KEY (a string): display `org-tidy-properties-inline-symbol' with default face.
- (KEY . STRING): display STRING (which may already have text properties).
- (KEY . FACE): display `org-tidy-properties-inline-symbol' with FACE, where
  FACE is a face symbol (e.g., `error') or a face attribute plist
  (e.g., (:foreground \"blue\")).
- (KEY . PLIST): a plist with optional `:symbol' (string) and `:face'
  (face symbol or face attribute plist).

Property keys are matched case-insensitively.  If a property drawer does
not match any entry, it falls back to `org-tidy-properties-style'.  To show
indicators only for important properties and hide indicators for ordinary
drawers, set `org-tidy-properties-style' to `invisible'."
  :group 'org-tidy
  :type '(repeat
          (choice
           (string :tag "Property name (default symbol)")
           (cons :tag "Property -> Custom string"
                 (string :tag "Property name")
                 (string :tag "Indicator string"))
           (cons :tag "Property -> Face"
                 (string :tag "Property name")
                 (face :tag "Face"))
           (cons :tag "Property -> Symbol and/or Face"
                 (string :tag "Property name")
                 (plist :key-type (choice (const :symbol)
                                          (const :face))
                        :value-type sexp)))))

(defcustom org-tidy-property-drawer-flag t
  "Non-nil means should tidy property drawers."
  :group 'org-tidy
  :type '(choice
          (const :tag "Tidy property drawers" t)
          (const :tag "Keep property drawers" nil)))

(defcustom org-tidy-property-drawer-property-whitelist ()
  "Whitelist of properties.
If set, only property drawers which contain property in this list
 will be tidied."
  :group 'org-tidy
  :type '(repeat string))

(defcustom org-tidy-property-drawer-property-blacklist ()
  "Blacklist of properties.
If set, property drawers which contain property in this list
will not be tidied."
  :group 'org-tidy
  :type '(repeat string))

(defcustom org-tidy-general-drawer-flag t
  "Non-nil means should tidy general drawers."
  :group 'org-tidy
  :type '(choice
          (const :tag "Tidy general drawers" t)
          (const :tag "Keep general drawers" nil)))

(defcustom org-tidy-general-drawer-name-whitelist ()
  "Whitelist of drawer names.
If set, only general drawers whose name is in this list
 will be tidied."
  :group 'org-tidy
  :type '(repeat string))

(defcustom org-tidy-general-drawer-name-blacklist ()
  "Blacklist of drawer names.
If set, general drawers whose name is in this list
will not be tidied."
  :group 'org-tidy
  :type '(repeat string))

(defcustom org-tidy-protect-overlay t
  "If non-nil, org-tidy will protect hidden drawers from accidental deletion."
  :group 'org-tidy
  :type 'boolean)

(defun org-tidy--protect-modification-hook (ov after-p beg end &optional _len)
  "Prevent accidental partial edits to a hidden drawer covered by OV.
AFTER-P, BEG, and END are as described in `modification-hooks'."
  (when (and (not after-p)
             org-tidy-protect-overlay
             (not undo-in-progress)
             (not inhibit-read-only))
    (let ((ov-beg (overlay-start ov))
          (ov-end (overlay-end ov)))
      (when (and ov-beg ov-end)
        (cond
         ;; Block inserting text right after :END: (visually after ♯),
         ;; which would silently corrupt the :END: line.
         ((and (= beg end)
               (= beg (1- ov-end)))
          (user-error "Property drawer is protected in org-tidy mode"))
         ;; Block partial deletions eating into the drawer boundaries
         ;; (leading newline, :END: tail, or trailing newline), while
         ;; allowing full drawer removal (e.g. kill-region over subtree,
         ;; org-cut-subtree, org-refile, org-delete-property removing the
         ;; last property, revert-buffer) and interior property edits.
         ((and (< beg end)
               (not (and (<= beg (1+ ov-beg))
                         (>= end ov-end)))
               (or (<= beg ov-beg)
                   (>= end (1- ov-end))))
          (user-error "Property drawer is protected in org-tidy mode")))))))

(defvar-local org-tidy-overlays nil
  "Variable to store the regions we put an overlay on.")

(defvar-local org-tidy-toggle-state t
  "Variable to control whether this buffer should be tidied.")

(define-fringe-bitmap
  'org-tidy-fringe-bitmap-sharp
  [#b00100100
   #b00100100
   #b11111111
   #b00100100
   #b00100100
   #b11111111
   #b00100100
   #b00100100])

(defun org-tidy-overlay-exists (ovly-beg ovly-end)
  "Check whether overlay from OVLY-BEG to OVLY-END exists."
  (-filter (lambda (item)
             (when (eq (plist-get item :type) 'property)
               (let* ((ov (plist-get item :ov))
                      (old-ovly-beg (overlay-start ov))
                      (old-ovly-end (overlay-end ov)))
                 (and old-ovly-beg
                      old-ovly-end
                      (= ovly-beg old-ovly-beg)
                      (>= ovly-end old-ovly-end)))))
           org-tidy-overlays))

(defun org-tidy--make-protect-ov (protect-beg protect-end)
  "Make a protection overlay from PROTECT-BEG to PROTECT-END.
Uses `modification-hooks' with FRONT-ADVANCE t and REAR-ADVANCE nil so it
never interferes with keymaps or stretches into newly typed text."
  (let ((protect-ov (make-overlay protect-beg protect-end nil t nil)))
    (overlay-put protect-ov 'modification-hooks
                 (list #'org-tidy--protect-modification-hook))
    (push (list :type 'protect :ov protect-ov) org-tidy-overlays)))

(defun org-tidy-property-drawer-has-key-in-list (element check-list)
  "Return t if the property drawer ELEMENT contain a key in CHECK-LIST.
Otherwise return nil."
  (-let* ((l (cddr element)))
    (when-let* ((check-list)
                (not-hit t))
      (while (and l not-hit)
        (-let* ((element (car l))
                ((type content) element))
          (when (eq type 'node-property)
            (if (member (plist-get content :key) check-list)
                (setq not-hit nil)))
          (setq l (cdr l))))
      (not not-hit))))

(defun org-tidy-general-drawer-name-in-list (element check-list)
  "Return t if the general drawer ELEMENT contain a key in CHECK-LIST.
Otherwise return nil."
  (-let* ((content (cadr element))
          (drawer-name (plist-get content :drawer-name)))
    (if (member drawer-name check-list)
        t)))

(defun org-tidy-should-tidy (element)
  "Return whether ELEMENT should be tidied."
  (-let* ((type (car element)))
    (pcase type
      ('drawer
       (and org-tidy-general-drawer-flag
            (if org-tidy-general-drawer-name-whitelist
                (org-tidy-general-drawer-name-in-list
                 element
                 org-tidy-general-drawer-name-whitelist)
              (not (org-tidy-general-drawer-name-in-list
                    element
                    org-tidy-general-drawer-name-blacklist)))))
      ('property-drawer
       (and org-tidy-property-drawer-flag
            (if org-tidy-property-drawer-property-whitelist
                (org-tidy-property-drawer-has-key-in-list
                 element org-tidy-property-drawer-property-whitelist)
              (not (org-tidy-property-drawer-has-key-in-list
                    element
                    org-tidy-property-drawer-property-blacklist))))))))

(defun org-tidy--property-drawer-keys (element)
  "Return list of downcased property keys in property drawer ELEMENT."
  (let (keys)
    (dolist (child (org-element-contents element))
      (when (eq (org-element-type child) 'node-property)
        (when-let* ((key (org-element-property :key child)))
          (push (downcase key) keys))))
    keys))

(defun org-tidy--format-indicator (spec)
  "Format a single indicator from SPEC into a display string."
  (cond
   ((null spec) org-tidy-properties-inline-symbol)
   ((stringp spec) spec)
   ((and (listp spec)
         (or (plist-member spec :symbol)
             (plist-member spec :face)))
    (let ((sym (or (plist-get spec :symbol)
                   org-tidy-properties-inline-symbol))
          (face (plist-get spec :face)))
      (if face
          (propertize sym 'face face)
        sym)))
   (t
    (propertize org-tidy-properties-inline-symbol 'face spec))))

(defun org-tidy--property-drawer-indicator (element)
  "Return inline indicator string for property drawer ELEMENT, or nil."
  (when (and org-tidy-property-drawer-indicators
             (eq (org-element-type element) 'property-drawer))
    (let ((keys (org-tidy--property-drawer-keys element))
          (parts nil))
      (dolist (entry org-tidy-property-drawer-indicators)
        (let ((key (if (stringp entry) entry (car entry)))
              (spec (if (stringp entry) nil (cdr entry))))
          (when (and (stringp key)
                     (member (downcase key) keys))
            (push (org-tidy--format-indicator spec) parts))))
      (when parts
        (concat " " (mapconcat #'identity (nreverse parts) " "))))))

(defun org-tidy--element-to-ov (element)
  "Turn a single property ELEMENT into a plist for merge."
  (let* ((should-tidy (org-tidy-should-tidy element))
         (beg (org-tidy--get-element-pos element :begin))
         (end (org-tidy--get-element-pos element :end))
         (is-top-property (= 1 beg))
         (indicator (and (not is-top-property)
                         (org-tidy--property-drawer-indicator element)))
         (push-ovly nil)
         (display nil))

    (if indicator
        (setq display indicator push-ovly t)
      (pcase (list is-top-property org-tidy-top-property-style
                   org-tidy-properties-style)
        (`(t invisible ,_)
         (setq display 'empty push-ovly t))

        (`(t keep ,_) )

        (`(nil ,_ invisible)
         (setq display 'empty push-ovly t))

        (`(nil ,_ inline)
         (setq display 'inline-symbol push-ovly t))

        (`(nil ,_ fringe)
         (setq display 'fringe push-ovly t))))

    (when (and should-tidy push-ovly)
      (list :beg beg
            :end end
            :is-top-property is-top-property
            :display display))))

(defun org-tidy--merge-display (d1 d2)
  "Merge two display specs D1 and D2 for adjacent drawers."
  (cond
   ((eq d1 'empty) d2)
   ((eq d2 'empty) d1)
   ((and (stringp d1) (stringp d2)) (concat d1 d2))
   ((stringp d1) d1)
   ((stringp d2) d2)
   (t d1)))

(defun org-tidy--merge-raw-ovs (raw-ovs)
  "Merge adjacent RAW-OVS."
  (let* ((result nil))
    (while raw-ovs
      (let* ((curr (car raw-ovs))
             (curr-beg (plist-get curr :beg))
             (curr-end (plist-get curr :end))
             (last (car result))
             (last-end (plist-get last :end)))
        (if (and last (= curr-beg last-end))
            (setf (car result)
                  (plist-put
                   (plist-put last :end curr-end)
                   :display (org-tidy--merge-display
                             (plist-get last :display)
                             (plist-get curr :display))))
          (push curr result)))
      (setq raw-ovs (cdr raw-ovs)))
    result))

(defun org-tidy--calc-ovly (merged-ovs)
  "Calculate overlay and protect regions for MERGED-OVS."
  (mapcar (lambda (l)
            (-let* (((&plist :beg
                             :end
                             :is-top-property) l)
                    (ovly-beg (if is-top-property 1 (1- beg)))
                    (ovly-end (if is-top-property end (1- end))))
              (append l (list :ovly-beg ovly-beg
                              :ovly-end ovly-end
                              :protect-beg ovly-beg
                              :protect-end end))))
          merged-ovs))

(defun org-tidy--put-overlays (ovs)
  "Put overlays from OVS."
  (unless (listp ovs)
    (signal 'wrong-type-argument (list 'listp ovs)))

  (dolist (l ovs)
    (-when-let* (((&plist :ovly-beg :ovly-end :display
                          :protect-beg :protect-end) l)
                 (valid-pos (and (numberp ovly-beg)
                               (numberp ovly-end)
                               (> ovly-end ovly-beg)))
                 (not-exists (not (org-tidy-overlay-exists ovly-beg ovly-end)))
                 (ovly (ignore-errors
                        (make-overlay ovly-beg ovly-end nil t nil))))
      (when ovly
        (pcase display
          ('empty (overlay-put ovly 'display ""))

          ('inline-symbol
           (overlay-put ovly 'display
                        (format " %s" org-tidy-properties-inline-symbol)))

          ('fringe
           (overlay-put ovly 'display
                        '(left-fringe org-tidy-fringe-bitmap-sharp org-drawer)))

          ((pred stringp)
           (overlay-put ovly 'display display)))

        (push (list :type 'property :ov ovly) org-tidy-overlays)

        (when org-tidy-protect-overlay
          (org-tidy--make-protect-ov protect-beg protect-end))))))

(defun org-tidy-untidy-buffer ()
  "Untidy."
  (interactive)
  (while org-tidy-overlays
    (-let* ((item (pop org-tidy-overlays))
            ((&plist :type type) item))
      (pcase type
        ('property (delete-overlay (plist-get item :ov)))
        ('protect (delete-overlay (plist-get item :ov)))
        (_ nil)))))

(defun org-tidy-buffer ()
  "Tidy."
  (interactive)
  (save-excursion
    (condition-case err
        (let* ((ast (org-element-parse-buffer))
               (raw-ovs (org-element-map ast
                           '(property-drawer drawer)
                         (lambda (element)
                           (org-tidy--element-to-ov element)))))
          (org-tidy--put-overlays
           (org-tidy--calc-ovly
            (org-tidy--merge-raw-ovs raw-ovs))))
      (error
       (message "org-tidy error: %S" err)
       nil))))

(defun org-tidy-toggle ()
  "Toggle between tidy and untidy."
  (interactive)
  (if org-tidy-toggle-state
      (progn (setq org-tidy-toggle-state nil)
             (org-tidy-untidy-buffer))
    (progn (setq org-tidy-toggle-state t)
           (org-tidy-buffer))))

(defun org-tidy-on-save ()
  "Tidy buffer on save if `org-tidy-toggle-state' is t."
  (interactive)
  (if org-tidy-toggle-state (org-tidy-buffer)))

(defconst org-tidy-min-org-version "9.3"
  "Minimum supported Org mode version.")

(defun org-tidy--check-compatibility ()
  "Check if current Org mode version is compatible."
  (when (version< org-version org-tidy-min-org-version)
    (display-warning 'org-tidy
                    (format "org-tidy requires Org mode %s or later"
                            org-tidy-min-org-version))))

;;;###autoload
(define-minor-mode org-tidy-mode
  "Automatically tidy org mode buffers."
  :global nil
  :group 'org-tidy
  (when org-tidy-mode
    (org-tidy--check-compatibility))
  (if org-tidy-mode
      (progn
        (if (eq org-tidy-properties-style 'fringe)
            (let* ((width 10))
              (setq left-fringe-width width)
              (set-window-fringes nil width)))
        (org-tidy-buffer)
        (add-hook 'before-save-hook #'org-tidy-on-save nil t))
    (progn
      (if (eq org-tidy-properties-style 'fringe)
          (progn (setq left-fringe-width nil)
                 (set-window-fringes nil nil)))
      (org-tidy-untidy-buffer)
      (remove-hook 'before-save-hook #'org-tidy-on-save t))))

(provide 'org-tidy)

;;; org-tidy.el ends here
