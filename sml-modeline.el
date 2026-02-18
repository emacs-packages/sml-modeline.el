;;; sml-modeline.el --- Show position in a scrollbar like way in mode-line
;;
;; Author: Lennart Borgman (lennart O borgman A gmail O com)
;; Created: 2010-03-16 Tue
;; Version: 0.5
;; Last-Updated: 2010-03-18 Thu
;; URL: http://bazaar.launchpad.net/~nxhtml/nxhtml/main/annotate/head%3A/util/sml-modeline.el
;; Keywords:
;; Compatibility:
;;
;; Features that might be required by this library:
;;
;;   None
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;; Show scrollbar like position indicator in mode line.
;; See the global minor mode `sml-modeline-mode' for more information.
;;
;; Idea and part of this code is adapted from David Engster's and Drew
;; Adam's code in these mail messages:
;;
;;   http://lists.gnu.org/archive/html/emacs-devel/2010-03/msg00523.html
;;   http://permalink.gmane.org/gmane.emacs.devel/122038
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Change log:
;;
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program; see the file COPYING.  If not, write to
;; the Free Software Foundation, Inc., 51 Franklin Street, Fifth
;; Floor, Boston, MA 02110-1301, USA.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

;;;###autoload
(defgroup sml-modeline nil
  "Customization group for `sml-modeline-mode'."
  :group 'frames)

(defun sml-modeline-refresh ()
  "Refresh after option changes if loaded."
  (when (featurep 'sml-modeline)
    (when (and (boundp 'sml-modeline-mode)
               sml-modeline-mode)
      (sml-modeline-mode -1)
      (sml-modeline-mode 1))))

(defcustom sml-modeline-len 12
  "Mode line indicator total length."
  :type 'integer
  :set (lambda (sym val)
         (set-default sym val)
         (sml-modeline-refresh))
  :group 'sml-modeline)

(defcustom sml-modeline-borders nil
  "Indicator borders.
This is a pair of indicators, like [] or nil."
  :type '(choice (const :tag "None" nil)
                 (cons (string :tag "Left border")
                       (string :tag "Right border")))
  :set (lambda (sym val)
         (set-default sym val)
         (sml-modeline-refresh))
  :group 'sml-modeline)

(defcustom sml-modeline-numbers 'percentage
  "Position number style.
This can be 'percentage or 'line-number."
  :type '(choice (const :tag "Line numbers" line-numbers)
                 (const :tag "Percentage" percentage))
  :set (lambda (sym val)
         (set-default sym val)
         (sml-modeline-refresh))
  :group 'sml-modeline)

(defface sml-modeline-end-face
  '((t (:inherit match)))
  "Face for invisible buffer parts."
  :group 'sml-modeline)
;; 'face `(:background ,(face-foreground 'mode-line-inactive)
;;         :foreground ,(face-background 'mode-line))

(defface sml-modeline-vis-face
  '((t (:inherit region)))
  "Face for invisible buffer parts."
  :group 'sml-modeline)
;; 'face `(:background ,(face-foreground 'mode-line)
;;         :foreground ,(face-background 'mode-line))

;;(sml-modeline-create)
;;;
;;; sml-modeline-create
;;;
;;;   This function calculates and formats a string that visually represents the
;;;   buffer's visible position. It uses window information, optional
;;;   borders, and padding to construct the indicator string.
;;;
;;; Variables:
;;;
;;; - wstart: The buffer position of the beginning of the visible window.
;;; - wend: The buffer position of the end of the visible window.
;;; - number-max:  A value used to normalize the window positions,
;;;   depending on the `sml-modeline-numbers` setting.
;;; - number-beg: The normalized starting position of the visible window.
;;; - number-end: The normalized ending position of the visible window.
;;; - scrollbar-left-border: The string used for the left border of the indicator (if any).
;;; - scrollbar-right-border: The string used for the right border of the indicator (if any).
;;; - scrollbar-indicator-length: The length available for the indicator itself, after
;;;   accounting for the borders.
;;; - bpad-len: The length of the padding to add before the indicator.
;;; - epad-len: The length of the padding to add after the indicator.
;;; - pos-%:  The position of the percentage sign.
;;; - start: The starting position within the final string where the
;;;   visible portion should be indicated.
;;; - end: The ending position within the final string where the visible
;;;   portion should be indicated.
;;; - string: The final string that will be displayed in the mode line.
;;;
;;; The function calculates `start` and `end` based on the visible window
;;; (`wstart`, `wend`) and normalizes these values relative to the total
;;;   buffer size or number of lines.
;;; It then constructs a string that
;;;   includes the optional borders (`scrollbar-left-border`, `scrollbar-right-border`), padding
;;;   (`bpad-len`, `epad-len`), and the indicator itself.
;;; The `start` and
;;;   `end` values are used later to apply text properties to this string,
;;;   highlighting the visible portion.
;;;
(defun sml-modeline-create-percentage-indicator (wstart wend scrollbar-indicator-length scrollbar-left-border scrollbar-right-border)
  "Create percentage-based scrollbar indicator.
Arguments WSTART and WEND are window positions.
SCROLLBAR-INDICATOR-LENGTH is the length available for the indicator.
SCROLLBAR-LEFT-BORDER and SCROLLBAR-RIGHT-BORDER are the border strings."
  (let* ((number-max (save-restriction (widen) (point-max)))
         (number-beg (/ (float wstart) (float number-max)))
         (number-end (/ (float wend) (float number-max)))
         (start (floor (* number-beg scrollbar-indicator-length)))
         (end (floor (* number-end scrollbar-indicator-length)))
         (percentage-conversion-factor 100)
         (ascii-space 32)
         (string (concat (format "%02d" (round (* number-beg percentage-conversion-factor)))
                        "-"
                        (format "%02d" (round (* number-end percentage-conversion-factor))) "%%"))
         (scrollbar-indicator-length (max scrollbar-indicator-length (length string)))
         (bpad-len (floor (/ (- scrollbar-indicator-length (length string)) 2.0)))
         (epad-len (- scrollbar-indicator-length (length string) bpad-len))
         (pos-% (+ bpad-len (length string) -1)))
    (list start end pos-%
          (concat scrollbar-left-border
                  (make-string bpad-len ascii-space)
                  string
                  (make-string epad-len ascii-space)
                  scrollbar-right-border))))

(defun sml-modeline-create-line-numbers-indicator (wstart wend scrollbar-indicator-length scrollbar-left-border scrollbar-right-border)
  "Create line-numbers-based scrollbar indicator.
Arguments WSTART and WEND are window positions.
SCROLLBAR-INDICATOR-LENGTH is the length available for the indicator.
SCROLLBAR-LEFT-BORDER and SCROLLBAR-RIGHT-BORDER are the border strings."
  (save-restriction
    (widen)
    (let* ((number-max (line-number-at-pos (point-max)))
           (number-beg (line-number-at-pos wstart))
           (number-end (line-number-at-pos wend))
           (start (floor (* (/ number-beg (float number-max)) scrollbar-indicator-length)))
           (end (floor (* (/ number-end (float number-max)) scrollbar-indicator-length)))
           (ascii-space 32)
           (string (concat "L"
                          (format "%02d" number-beg)
                          "-"
                          (format "%02d" number-end)))
           (scrollbar-indicator-length (max scrollbar-indicator-length (length string)))
           (bpad-len (floor (/ (- scrollbar-indicator-length (length string)) 2.0)))
           (epad-len (- scrollbar-indicator-length (length string) bpad-len))
           (pos-% (+ bpad-len (length string) -1)))
      (list start end pos-%
            (concat scrollbar-left-border
                    (make-string bpad-len ascii-space)
                    string
                    (make-string epad-len ascii-space)
                    scrollbar-right-border)))))

(defun sml-modeline-apply-faces (string start end scrollbar-left-border scrollbar-right-border)
  "Apply faces to the modeline string.
Arguments STRING is the string to modify, START and END are positions,
SCROLLBAR-LEFT-BORDER and SCROLLBAR-RIGHT-BORDER are the border strings."
  (when (= start sml-modeline-len) (setq start (1- start)))
  (setq start (+ start (length scrollbar-left-border)))
  (when (= start end) (setq end (1+ end)))
  (when (= end pos-%) (setq end (1+ end)))
  (put-text-property start end 'face 'sml-modeline-vis-face string)
  (when (and (= 0 (length scrollbar-left-border))
             (= 0 (length scrollbar-right-border)))
    (put-text-property 0 start 'face 'sml-modeline-end-face string)
    (put-text-property end sml-modeline-len 'face 'sml-modeline-end-face string))
  string)

(defun sml-modeline-create ()
  "Create a string to display a scrollbar-like indicator in the mode line.

The function does not take any arguments.
It returns a string that is intended to be displayed in the mode line."
  (let* ((wstart (window-start))
         (wend (window-end))
         (scrollbar-left-border (or (car sml-modeline-borders) ""))
         (scrollbar-right-border (or (cdr sml-modeline-borders) ""))
         (scrollbar-indicator-length (- sml-modeline-len
                                      (length scrollbar-left-border)
                                      (length scrollbar-right-border))))
    (if (not (or (< wend (save-restriction (widen) (point-max)))
                 (> wstart 1)))
        ""
      (let* ((indicator-result
              (cond
               ((eq sml-modeline-numbers 'percentage)
                (sml-modeline-create-percentage-indicator
                 wstart wend scrollbar-indicator-length
                 scrollbar-left-border scrollbar-right-border))
               ((eq sml-modeline-numbers 'line-numbers)
                (sml-modeline-create-line-numbers-indicator
                 wstart wend scrollbar-indicator-length
                 scrollbar-left-border scrollbar-right-border))))
             (start (nth 0 indicator-result))
             (end (nth 1 indicator-result))
             (pos-% (nth 2 indicator-result))
             (string (nth 3 indicator-result)))
        (sml-modeline-apply-faces string start end
                                 scrollbar-left-border scrollbar-right-border)))))

(defvar sml-modeline-old-car-mode-line-position nil)

;;;###autoload
(define-minor-mode sml-modeline-mode
  "Show buffer size and position like scrollbar in mode line.
You can customize this minor mode, see option `sml-modeline-mode'.

Note: If you turn this mode on then you probably want to turn off
option `scroll-bar-mode'."
  :global t
  :group 'sml-modeline
  (if sml-modeline-mode
      (progn
        (unless sml-modeline-old-car-mode-line-position
          (setq sml-modeline-old-car-mode-line-position (car mode-line-position)))
        (setcar mode-line-position '(:eval (list (sml-modeline-create)))))
    (setcar mode-line-position sml-modeline-old-car-mode-line-position)))


(provide 'sml-modeline)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; sml-modeline.el ends here
