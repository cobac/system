;; -*-mode:emacs-lisp; coding: utf-8;-*-'
;; emulate-mac-*-keyboard-modes for Aquamacs


;; Aquamacs Emacs is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; Aquamacs Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 59 Temple Place - Suite 330,
;; Boston, MA 02111-1307, USA.

;; (C) 2005, 2007, 2010, 2011, 2012 by David Reitter

;;
;;
;; This defines multiple global minor modes, each of which
;; emulates common keys of a keyboard layout.
;;
;; The bindings are defined in `emulate-mac-keyboard-mode-maps'.
;;
;; By default, the following minor modes are defined:
;;
;; emulate-mac-german-keyboard-mode
;; emulate-mac-french-keyboard-mode
;; emulate-mac-spanish-keyboard-mode
;; emulate-mac-italian-keyboard-mode
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Updates by github.com/cobac
;;
;; added ("\M-4" . "~") to spanish mode
;;
;; Keys are now translated via `key-translation-map', instead of being bound to
;; commands that replay the character as a keyboard macro.  This way they also
;; work as prefixes (e.g. evil's `]' motions) and in isearch.  `read-char' and
;; friends are advised to translate too, since they ignore that keymap (e.g.
;; evil-surround reads its delimiters with `read-char').
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar emulate-mac-keyboard-mode-maps nil
  "List of special key translation bindings for `emulate-mac-keyboard-mode'.
Each element of this list should be a cons (LANGUAGE . BINDINGS), where
LANGUAGE is a symbol named after the language associated with the keyboard
layout to be used, and BINDINGS is a list of bindings, each consisting of
a cons cell (KEY . RESULT), where KEY is a string or other keycode vector
denoting the key, and RESULT is a string or key code giving the text to be
inserted for the key.
Example:
 ((german . ((\"\\M-l\" . \"@\")
 	     (\"\\M-/\" . \"\\\\\"))))")

(setq emulate-mac-keyboard-mode-maps
      `((german . (("\M-l" . "@")
	                 ("\M-/" . "\\")
	                 ("\M-2" .  "“")
	                 ("\M-\"" . "”")
	                 ("\M-5" . "[")
	                 ("\M-6" . "]")
	                 ("\M-7" . "|")
	                 ("\M-8" . "{")
	                 ("\M-9" . "}")
	                 ("\M-n" . "~")
	                 ("\M-e" . "€") ;; euro symbol
                   ("\M-W" . "„")
                   ("\M-." . "…")
	                 ))
        (french . (([?\M-`] . "@")
	                 ("\M-$" . "€")
	                 ("\M-/" . "\\")
	                 ([?\M-£]  . "#") ;; was: "\M-£"
	                 ("\M-n" . "~")
	                 ("\M-L" . "|")
	                 ("\M-(" . "{")
	                 ("\M-5" . "[")
	                 ("\M-)" . "}")
	                 ([?\M-°] . "]")))
        (spanish . (([?\M-`] . "[")
                    ("\M-+" . "]")
                    ("\M-5" . "€")
                    ([?\M-´]  . "{")
                    ([?\M-ç]  . "}")
                    ([?\M-ñ] . "~")
                    ("\M-4" . "~")
                    ("\M-3" . "#")
                    ("\M-2" . "@")
                    ("\M-1" . "|")
                    ([?\M-º] . "\\")))
        (italian . (;;("\M-§" . "@")  ;; this seems to cause problems
		                ([?\M-¤]  . "@") ; wont work either
		                ("\M-(" . "{")
		                ("\M-4" . "[")
		                ("\M-)" . "}")
		                ("\M-7" . "]")
		                ("\M-\:" . "|")))
        (italian-pro .
		                 (([?\M-ò] . "@")
		                  ("\M-5" . "~")
		                  ([?\M-è] . "[") ;;  was ,(kbd "M-\217")
		                  ([?\M-é] . "{") ;;      ,(kbd "M-\216")
		                  ("\M-*" . "}")
		                  ("\M-+" . "]")
		                  ([?\M-à] . "#") ;;  was  ,(kbd "M-\210")
		                  ))
        (finnish . (("\M-2" . "@")
 		                ("\M-4" . "$")
 		                ("\M-/" . "\\")
                    ;;		(,[?\M-¨ 32] . "~") ;; won't work - prefix keybinding
		                (,[?\M-¨] . "~")
                    ;;		(,(quote [134219944]) . "~") ;; an alternative
 		                ("\M-7" . "|")
 		                ("\M-(" . "{")
 		                ("\M-8" . "[")
 		                ("\M-)" . "}")
 		                ("\M-9" . "]")))

        (swiss-german . (("\M-g" . "@")
	                       ("\M-/" . "\\")
	                       ("\M-3" . "#")
	                       ("\M-4" . "Ç")
	                       ("\M-5" . "[")
	                       ("\M-6" . "]")
	                       ("\M-7" . "|")
	                       ("\M-8" . "{")
	                       ("\M-9" . "}")
	                       ("\M-n" . "~")
	                       ("\M-s" . "ß")
	                       ("\M-o" . "ø")
	                       ("\M-O" . "Ø")
	                       ;; ("\M-a" . "å") ;; overlaps with Emacs default
	                       ;; ("\M-A" . "Å") ;; overlaps with Emacs default M-a
	                       ("\M-e" . "€") ;; euro symbol
	                       ))

        (swiss-french . (("\M-g" . "@")
	                       ("\M-/" . "\\")
	                       ("\M-3" . "#")
	                       ("\M-4" . "Ç")
	                       ("\M-5" . "[")
	                       ("\M-6" . "]")
	                       ("\M-7" . "|")
	                       ("\M-8" . "{")
	                       ("\M-9" . "}")
	                       ("\M-n" . "~")
	                       ("\M-s" . "ß")
	                       ("\M-o" . "ø")
	                       ("\M-O" . "Ø")
	                       ;; ("\M-a" . "å") ;; overlaps with Emacs default M-a
	                       ;; ("\M-A" . "Å") ;; overlaps with Emacs default M-a
	                       ("\M-e" . "€") ;; euro symbol
	                       ))
        (us . (     ("\M-3" . "£")
		                ("\M-@" . "€") ;; euro symbol
                    ("\M-;" . "…") ;; euro symbol
                    ("\M-W" . "„")
                    ("\M-[" . "“")
                    ("\M-{" . "”")
                    ("\M-]" . "‘")
                    ("\M-}" . "’")
                    ("\M-s" . "ß")
		                ("\M-6" . "§")))
        (british . (("\M-3" . "#")
		                ("\M-2" . "€") ;; euro symbol
		                ("\M-6" . "§")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar emkm-active-language nil
  "Language of the active `emulate-mac-<language>-keyboard-mode', or nil.")

(defun emkm-translate-event (event)
  "Return the translation of EVENT in `key-translation-map', or EVENT.
Only events that are not plain characters (e.g. M-+) are translated."
  (let ((translation (and (integerp event)
                          (not (characterp event))
                          (lookup-key key-translation-map (vector event)))))
    (if (and (vectorp translation) (= (length translation) 1))
        (aref translation 0)
      event)))

(defconst emkm-read-functions '(read-char read-char-exclusive read-event)
  "Functions that read single events, ignoring `key-translation-map'.")

(defun emkm-install-translations (language)
  "Translate the keys of LANGUAGE in `emulate-mac-keyboard-mode-maps'."
  (dolist (binding (cdr (assq language emulate-mac-keyboard-mode-maps)))
    (define-key key-translation-map (car binding)
                (string-to-vector (cdr binding))))
  (dolist (fn emkm-read-functions)
    (advice-add fn :filter-return #'emkm-translate-event)))

(defun emkm-uninstall-translations (language)
  "Undo `emkm-install-translations' for LANGUAGE."
  (dolist (binding (cdr (assq language emulate-mac-keyboard-mode-maps)))
    (define-key key-translation-map (car binding) nil t))
  (dolist (fn emkm-read-functions)
    (advice-remove fn #'emkm-translate-event)))

(defun emkm-name (lang &optional suf)
  (if suf
      (intern (format "emulate-mac-%s-keyboard-mode%s" lang suf))
    (intern (format "emulate-mac-%s-keyboard-mode" lang))))

(defun turn-off-emulate-mac-keyboard-modes (&optional except-language)
  "Turn off all emulate-mac-keyboard minor modes"
  (mapcar (lambda
	          (other-language)
	          (if (eq except-language other-language)
		            t
	            (funcall (emkm-name other-language) 0)))
	        (mapcar 'car emulate-mac-keyboard-mode-maps)))

(defvar aquamacs-emkm-saved-mac-option-key-modifier nil)

                                        ; (turn-off-emulate-mac-keyboard-modes)

(defun define-emulate-mac-keyboard-modes ()
  "Read `emulate-mac-keyboard-mode-maps' and define a minor mode
for each entry in this alist. The minor mode will translate the
keys specified there, and turn off all other keyboard emulation
minor modes."
  (dolist (language (mapcar 'car emulate-mac-keyboard-mode-maps))
    (eval
     `(define-minor-mode ,(emkm-name language)
        "Translates a number of typically used Mac key combinations
to their keyboard-specific equivalents in order to use the
Option key as Meta, while retaining access to commonly used
such as [, ], @, etc. This mode will set `mac-option-modifier'
to `meta'. Other mac keyboard emulation modes are turned off.
This mode has been defined from `emulate-mac-keyboard-mode-maps'
by the function `define-emulate-mac-keyboard-modes'."
        :global t
        :group 'Aquamacs
        (if ,(emkm-name language)
            (unless (eq emkm-active-language ',language)
              ;; disable competing modes
              (turn-off-emulate-mac-keyboard-modes ',language)
              (setq aquamacs-emkm-saved-mac-option-key-modifier mac-option-modifier)
              ;; Option key is Meta
              (setq mac-option-modifier 'meta)
              (emkm-install-translations ',language)
              (setq emkm-active-language ',language)
              (message ,(format "Emulating important Option key combinations of %s keyboard layout."
                                (capitalize (symbol-name language)))))
          (when (eq emkm-active-language ',language)
            (emkm-uninstall-translations ',language)
            (setq mac-option-modifier aquamacs-emkm-saved-mac-option-key-modifier)
            (setq emkm-active-language nil))))
     t))
  (mapc (lambda (language)
	        ;; define-key-after won't work - has issues.
	        (define-key menu-bar-option-key-menu (vector (list language))
	                    (eval `(menu-bar-make-mm-toggle
		                          ,(emkm-name language)
		                          ,(format "...Meta & %s"
			                                 (let ((str (symbol-name language)))
			                                   (if (> (length str) 3)
				                                     (capitalize str)
			                                     (upcase str))))
		                          "This mode binds commonly used Option key combinations
to their equivalents used on Mac OS X."
		                          (:enable t)
		                          ))))
	      (mapcar 'car emulate-mac-keyboard-mode-maps)))


;; Define entries for menu

(defvar menu-bar-option-key-menu (make-sparse-keymap "Option, Command, Meta keys"))


(defvar mac-option-modifier-enabled-value 'meta)
(defun  toggle-mac-option-modifier (&optional interactively)
  (interactive "p")
  (unless mac-option-modifier-enabled-value
    (setq mac-option-modifier-enabled-value 'meta))
  (setq mac-option-modifier
	      (if mac-option-modifier
	          (progn
	            (setq mac-option-modifier-enabled-value mac-option-modifier)
	            nil)
	        mac-option-modifier-enabled-value))
  (if interactively (customize-mark-as-set 'mac-option-modifier))
  (unless mac-option-modifier
    (turn-off-emulate-mac-keyboard-modes (quote ,language)))
  (message
   (format "Option key is %s%s"
	         (if mac-option-modifier
		           ""  "not ")
	         (upcase-initials
	          (symbol-name (or mac-option-modifier
			                       mac-option-modifier-enabled-value))))))

(defvar menu-bar-option-key-menu (make-sparse-keymap "Modifier Keys"))

(defun ns-modifier-setting-description (right general)
  (if (or (not right)
	        (and (eq right 'none) (eq ns-alternate-modifier 'none)))
      "is system's key modifier"
	  (format "set to %s"
		        (if (eq right 'none)
		            general right))))

(defun toggle-mac-right-option-modifier (&optional interactively)
  (interactive "p")
  (setq ns-right-alternate-modifier
	      (if (eq 'meta
		            (if (eq ns-right-alternate-modifier 'none)
		                ns-alternate-modifier ns-right-alternate-modifier))
	          'none
	        'meta))
  (if interactively (customize-mark-as-set 'ns-right-alternate-modifier))
  (message "Right Option %s."
	         (ns-modifier-setting-description ns-right-alternate-modifier ns-alternate-modifier)))

(defun toggle-mac-right-command-modifier (&optional interactively)
  (interactive "p")
  (setq ns-right-command-modifier
	      (if (eq 'meta
		            (if (eq ns-right-command-modifier 'none)
		                ns-command-modifier ns-right-command-modifier))
	          'none  ; same function as left command modifier
	        'meta))
  (if interactively (customize-mark-as-set 'ns-right-command-modifier))
  (message "Right Command %s." (ns-modifier-setting-description ns-right-command-modifier ns-command-modifier)))


(define-key menu-bar-option-key-menu [right-command]
            `(menu-item "Right Command is Meta"
                        toggle-mac-right-command-modifier
                        :visible (boundp 'mac-command-modifier)
                        :help "Toggle whether to let the Right Command key behave as Meta key,
do not let it produce special characters (passing the key to the system)."
                        :button (:toggle .
		                                     (eq 'meta
			                                       (or (if (eq ns-right-command-modifier 'none)
				                                             ns-command-modifier ns-right-command-modifier) 'none)))))

(define-key menu-bar-option-key-menu [right-option]
            `(menu-item "Right Option is Meta"
                        toggle-mac-right-option-modifier
                        :visible (boundp 'mac-option-modifier)
                        :help "Toggle whether to let the Right Option key behave as Meta key,
do not let it produce special characters (passing the key to the system)."
                        :button (:toggle .
		                                     (eq 'meta
			                                       (or (if (eq ns-right-alternate-modifier 'none)
				                                             ns-alternate-modifier ns-right-alternate-modifier) 'none)))))

(define-key menu-bar-option-key-menu [right-sep]
            '(menu-item "--"))

(define-emulate-mac-keyboard-modes)

(defun ns-alternate-modifier-true-value ()
  (if (eq mac-option-modifier 'none)
      nil
    mac-option-modifier))


(define-key menu-bar-option-key-menu [option-is-meta]
            `(menu-item
              (format  "Option is %s"
	                     (upcase-initials (symbol-name
			                                   (or (ns-alternate-modifier-true-value)
				                                     mac-option-modifier-enabled-value))))
              toggle-mac-option-modifier
              ;; not yet known.    :key-sequence [(,osxkeys-command-key \;)]
              :visible (boundp 'mac-option-modifier)
              :help "Toggle whether to let Option key behave as Emacs key,
do not let it produce special characters (passing the key to the system)."
              :button (:toggle . (and mac-option-modifier  (not emkm-active-language)))))

(define-key menu-bar-option-key-menu [option-to-system]
            `(menu-item "Option for composed characters   "
                        toggle-mac-option-modifier
                        ;; not yet known.    :key-sequence [(,osxkeys-command-key \;)]
                        :visible (boundp 'mac-option-modifier)
                        :help "Toggle whether to let Option key behave as Emacs key,
do not let it produce special characters (passing the key to the system)."
                        :button (:toggle . (not mac-option-modifier))))


(define-key-after menu-bar-options-menu [option-key-menu]
  `(menu-item "Option, Command, Meta keys" ,menu-bar-option-key-menu)
  'mule-separator)


;; doesn't work:
;; ;;;; Keyboard layout/language change events
;; (defun aquamacs-handle-language-change (event)
;;   "Set keyboard coding system to what is specified in EVENT."
;;   (interactive "e")
;;   (setq aquamacs-current-system-keyboard-layout (car (cadr event)))
;;   (mac-handle-language-change event))

;; (define-key special-event-map [language-change] 'aquamacs-handle-language-change)


(provide 'emulate-mac-keyboard-mode)
