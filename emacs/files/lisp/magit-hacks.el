;;; magit-hacks.el --- Custom Magit diff helpers -*- lexical-binding: t; -*-

;;; Commentary:
;; Suppresses word-level diff refinement on change blocks that are too
;; dissimilar or fragmented, falling back to a plain line-by-line diff.
;; vibed no idea how this works

;;; Code:

(defcustom coba-magit-diff-refine-max-changed-ratio 0.42
  "Drop word-level refinement when more than this fraction of content changed.
Blocks exceeding this ratio fall back to a plain line-by-line diff.
Single-span edits (at most one refined region per side) use
`coba-magit-diff-refine-simple-max-changed-ratio'."
  :type 'float
  :group 'magit-diff)

(defcustom coba-magit-diff-refine-simple-max-changed-ratio 0.75
  "Maximum changed ratio for single-span edits (at most one overlay per side)."
  :type 'float
  :group 'magit-diff)

(defcustom coba-magit-diff-refine-max-overlays-per-line 2.0
  "Drop word-level refinement above this overlay density unless changed ratio is small."
  :type 'float
  :group 'magit-diff)

(defvar coba-magit--filtering-refinement nil
  "Non-nil while filtering Magit hunk refinement overlays.")

(defun coba-magit--count-alnum (beg end)
  "Count alphanumeric characters between BEG and END."
  (let ((count 0))
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (skip-chars-forward "^[:alnum:]" end)
        (setq count (+ count (skip-chars-forward "[:alnum:]" end)))))
    count))

(defun coba-magit--count-nonws (beg end)
  "Count non-whitespace characters between BEG and END, skipping diff prefixes."
  (let ((count 0))
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (when (and (bolp)
                   (memq (char-after) '(?- ?+)))
          (forward-char 1))
        (let ((eol (min end (line-end-position))))
          (while (< (point) eol)
            (skip-chars-forward " \t" eol)
            (setq count (+ count (skip-chars-forward "^ \t" eol)))))
        (forward-line 1)))
    count))

(defun coba-magit--filter-refine-regions (beg1 end1 beg2 end2 &rest _)
  "Drop word-level refinement on change blocks that are too dissimilar or noisy."
  (when
      (and coba-magit--filtering-refinement
           (integerp beg1)
           (integerp end2)
           (<= beg1 end1)
           (= end1 beg2)
           (<= beg2 end2))
    (let ((del-ols 0)
          (add-ols 0)
          (fine-ols nil))
      (dolist (o (overlays-in beg1 end2))
        (when
            (and (eq (overlay-get o 'diff-mode) 'fine)
                 (<= beg1 (overlay-start o))
                 (<= (overlay-end o) end2))
          (pcase (overlay-get o 'face)
            ('diff-refine-removed
             (setq del-ols (1+ del-ols))
             (push o fine-ols))
            ('diff-refine-added
             (setq add-ols (1+ add-ols))
             (push o fine-ols)))))
      (when fine-ols
        (let* ((tot-alnum (coba-magit--count-alnum beg1 end2))
               (counter (if (> tot-alnum 0)
                            #'coba-magit--count-alnum
                          #'coba-magit--count-nonws))
               (total (if (> tot-alnum 0)
                          tot-alnum
                        (coba-magit--count-nonws beg1 end2)))
               (refined 0))
          (dolist (o fine-ols)
            (setq refined (+ refined
                             (funcall counter (overlay-start o) (overlay-end o)))))
          (let* ((ratio (if (> total 0)
                            (/ (float refined) total) 1.0))
                 (nlines (max 1 (count-lines beg1 end2)))
                 (ol-density (/ (float (+ del-ols add-ols)) nlines))
                 (simple-span (and (<= del-ols 1)
                                   (<= add-ols 1)))
                 (max-ratio (if simple-span
                                coba-magit-diff-refine-simple-max-changed-ratio
                              coba-magit-diff-refine-max-changed-ratio)))
            (unless
                (and (< ratio max-ratio)
                     (or (<= ol-density coba-magit-diff-refine-max-overlays-per-line)
                         (<= ratio 0.25)))
              (remove-overlays beg1 end2 'diff-mode 'fine))))))))

(defun coba-magit--with-refinement-filter (orig-fn &rest args)
  "Apply ORIG-FN to ARGS with Magit diff refinement filtering enabled."
  (let ((coba-magit--filtering-refinement t))
    (apply orig-fn args)))

(advice-remove #'smerge-refine-regions #'coba-magit--filter-refine-regions)

(advice-add #'smerge-refine-regions :after #'coba-magit--filter-refine-regions)

(advice-remove #'magit-diff-update-hunk-refinement #'coba-magit--with-refinement-filter)

(advice-add #'magit-diff-update-hunk-refinement :around
            #'coba-magit--with-refinement-filter)

(provide 'magit-hacks)
;;; magit-hacks.el ends here
