;;; f90-ts-toc-auxiliary.el --- Helpers of the f90-ts toc panel -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Martin Stein

;; Author: Martin Stein <mscfd@gmx.net>

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:

;; Helpers which do not depend on any state of the panel: text fitting and
;; shortening, span and range arithmetic.
;;
;; Part of the f90-ts toc panel, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(require 'f90-ts-toc-custom)


;;;-----------------------------------------------------------------------------
;;; Text fitting and shortening


(defun f90-ts-toc--indent-width (depth)
  "Return the number of columns of indentation at DEPTH."
  (* depth f90-ts-toc-indent))


(defun f90-ts-toc--tail-to-width (string width)
  "Return the longest tail of STRING with display width at most WIDTH."
  (cl-loop
   for start from 0
   when (<= (string-width (substring string start)) width)
   return (substring string start)))


(defun f90-ts-toc--shorten-name (name width &optional mode)
  "Return NAME shortened to display width WIDTH.
Shorten from the side given by MODE, one of `truncate', `left' and `right',
default `f90-ts-toc-name-shortening', and mark the cut with
`f90-ts-toc-ellipsis'.  Return NAME unchanged if it fits, if MODE is
`truncate', or if WIDTH is too small to show anything besides the marker."
  (let* ((mode     (or mode f90-ts-toc-name-shortening))
         (ellipsis (or f90-ts-toc-ellipsis ""))
         (avail    (- width (string-width ellipsis))))
    (cond
     ((eq mode 'truncate)            name)
     ((<= (string-width name) width) name)
     ((< avail 1)                    name)
     ((eq mode 'left)
      (concat ellipsis (f90-ts-toc--tail-to-width name avail)))
     (t
      (concat (truncate-string-to-width name avail) ellipsis)))))


(defun f90-ts-toc--fit-label (label name width)
  "Return LABEL with its trailing NAME shortened to fit into WIDTH columns.
The prefix of LABEL in front of NAME is kept.  Return LABEL unchanged if WIDTH
or NAME is nil, or if LABEL does not end with NAME."
  (if (and width name
           (not (string-empty-p name))
           (string-suffix-p name label))
      (let ((prefix (string-remove-suffix name label)))
        (concat prefix
                (f90-ts-toc--shorten-name name
                                          (- width (string-width prefix)))))
    label))


(defun f90-ts-toc--fit-filter-text (text width)
  "Return TEXT shortened to WIDTH columns for the filter line.
This is `f90-ts-toc--shorten-name', but also for `truncate', where it is
shortened from the right: the checkbox behind the text must stay visible."
  (f90-ts-toc--shorten-name
   text width
   (if (eq f90-ts-toc-name-shortening 'truncate)
       'right
     f90-ts-toc-name-shortening)))


(defun f90-ts-toc--add-face (string face &optional append beg end)
  "Add FACE to STRING between BEG and END and return STRING.
BEG defaults to 0, END to the length of STRING.  If APPEND is non-nil, FACE
is appended to the faces already present, otherwise it is prepended and
takes precedence.  Wrapper around `add-face-text-property', which mutates
STRING in place and returns nil."
  (add-face-text-property (or beg 0) (or end (length string))
                          face append string)
  string)


;;;-----------------------------------------------------------------------------
;;; Spans and ranges


(defun f90-ts-toc--span-minus (span subspans)
  "Return the ranges of SPAN = (BEG . END) not covered by SUBSPANS.
The result is a list of (BEG . END) in ascending order, with exclusive ends.
SUBSPANS is a list of spans in any order, which may overlap or reach outside of
SPAN.  The result is nil if SUBSPANS cover SPAN."
  (let ((beg (car span))
        (end (cdr span)))
    (cl-loop
     with sorted = (sort (copy-sequence subspans)
                         (lambda (a b)
                           (< (car a)
                              (car b))))
     for sub in (append sorted (list (cons end end)))
     ;; pos: end of everything covered before SUB
     for pos = beg then (max pos (cdr prev))
     for prev = sub
     for stop = (min (car sub) end)
     when (< pos stop)
     collect (cons pos stop))))


(defun f90-ts-toc--span-line-start (marker span)
  "Return the start of the first source line of SPAN.
MARKER is the marker of an entry in the source buffer, whose restriction is
ignored.  Without a live source buffer it is the start of SPAN.  This is the
counterpart of `f90-ts-toc--span-line-end'."
  (if (not (and (markerp marker) (marker-buffer marker)))
      (car span)
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (car span))
          (min (car span)
               (line-beginning-position)))))))


(defun f90-ts-toc--span-line-end (marker span)
  "Return the exclusive end of the last source line of SPAN.
MARKER is the marker of an entry in the source buffer, whose restriction is
ignored.  Without a live source buffer it is the end of SPAN.  This is the
counterpart of `f90-ts-toc--span-line-start'."
  (if (not (and (markerp marker) (marker-buffer marker)))
      (cdr span)
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (max (car span) (1- (cdr span))))
          (max (cdr span) (1+ (line-end-position))))))))


(defun f90-ts-toc--ranges-contain-p (ranges pos)
  "Return non-nil if POS is in one of RANGES, a list of (BEG . END).
The end of a range is exclusive."
  (cl-some (lambda (r)
             (and (<= (car r) pos)
                  (< pos (cdr r))))
           ranges))

;;;-----------------------------------------------------------------------------
;;; Positions

(defun f90-ts-toc--pos-first-nonspace (pos)
  "Return the position of the first non-blank character of the line at POS."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (skip-chars-forward " \t")
    (point)))


(defun f90-ts-toc--region-trimmed ()
  "Return (BEG . END) of the active region without surrounding whitespace."
  (cons (save-excursion
          (goto-char (region-beginning))
          (skip-chars-forward " \t\n")
          (point))
        (save-excursion
          (goto-char (region-end))
          (skip-chars-backward " \t\n")
          (point))))


(provide 'f90-ts-toc-auxiliary)

;;; f90-ts-toc-auxiliary.el ends here
