;;; init-editing.el --- Editing configuration -*- lexical-binding: t -*-

;; Copyright © 2020, 2024-2026 Michael Shields
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;;     http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.

;;; Commentary:
;; Settings related to text editing, including indentation, selection, etc.

;;; Code:

;; Show match count in isearch
(setopt isearch-lazy-count t)

;; Avy mode for efficient navigation
(defun shields/avy-handler (char)
  "Terminate avy on RET."
  (if (eq char ?\C-m)
      (throw 'done 'exit)
    (avy-handler-default char)))

(use-package avy
  :bind
  ;; The left thumb is F22 in Bazecor, but that isn't recognized as a key event
  ;; by macOS Emacs, so we remap it to F19. This could be less dumb.
  ("<f19>" . avy-goto-char-timer)

  :custom
  ;; QGMLWY home row, ordered by finger strength, starting with the right
  ;; because the action key is on the left.
  (avy-keys '(?a ?n ?e ?t ?o ?s ?h ?d ?i ?r))

  (avy-background t)

  (avy-orders-alist '((avy-goto-char . avy-order-closest)
                      (avy-goto-char-2 . avy-order-closest)
                      (avy-goto-char-timer . avy-order-closest)
                      (avy-isearch . avy-order-closest)))

  (avy-handler-function #'shields/avy-handler)

  :custom-face
  (avy-goto-char-timer-face ((t (:inherit match))))
  (avy-lead-face ((t (:background "magenta" :foreground "white"))))
  (avy-lead-face-0 ((t (:inherit avy-lead-face :foreground "gray90"))))
  (avy-lead-face-2 ((t (:inherit avy-lead-face :foreground "gray85")))))

(use-package crux
  :bind
  (("C-k" . crux-smart-kill-line)
   ("s-o" . crux-smart-open-line)
   ("C-c d" . crux-duplicate-current-line-or-region)
   ("C-c e" . crux-eval-and-replace)))

(use-package goto-chg
  :bind
  (("s-." . goto-last-change)
   ("s-," . goto-last-change-reverse)))

;; Basic editing settings
(delete-selection-mode 1)
(setq-default indent-tabs-mode nil)
(setopt line-move-visual nil)
(setopt shift-select-mode nil)
;; Under delete-selection-mode, a region activated by C-x C-x would be replaced
;; by the next typed character.
(setopt exchange-point-and-mark-highlight-region nil)
(setopt mouse-yank-at-point t)
(setopt save-interprogram-paste-before-kill t)
(setopt kill-do-not-save-duplicates t)

(setopt search-nonincremental-instead nil)
(setopt set-mark-command-repeat-pop t)
(setopt reb-re-syntax 'string)

(add-hook 'prog-mode-hook #'kill-ring-deindent-mode)

(global-so-long-mode 1)

(use-package whole-line-or-region
  :config
  (whole-line-or-region-global-mode)
  (keymap-set whole-line-or-region-local-mode-map "<remap> <comment-dwim>" nil))

;; Enable subword-mode in programming modes
(add-hook 'prog-mode-hook #'subword-mode)

;; Try to have pointer follow cursor.  This doesn't currently work
;; (Emacs 26.3, macOS 10.15.4) because (frame-pointer-visible-p) often
;; returns t even when the pointer is clearly not visible.
;;
;; (defun shields/set-hidden-pointer-at-cursor ()
;;   "Place the pointer at the cursor when it is not being used.
;;
;; This commonly happens via `make-pointer-invisible' (t by default)."
;;   (when (not (frame-pointer-visible-p))
;;     (let ((pos (mouse-avoidance-point-position)))
;;       (message "set to " pos)
;;       (set-mouse-position (car pos) (cadr pos) (cddr pos)))))
;; (setq shields/set-hidden-pointer-at-cursor-timer
;;       (run-with-idle-timer 0.1 t #'shields/set-hidden-pointer-at-cursor))

(use-package aggressive-indent
  :hook (prog-mode . aggressive-indent-mode)
  :config
  (add-to-list 'aggressive-indent-excluded-modes 'go-ts-mode)
  (add-to-list 'aggressive-indent-excluded-modes 'python-ts-mode)
  (add-to-list 'aggressive-indent-excluded-modes 'terraform-mode)
  (global-aggressive-indent-mode 1))

;; Leave electric-indent enabled for modes that don't work well with
;; aggressive-indent.
(electric-indent-mode 1)

(kill-ring-deindent-mode t)

(use-package apheleia
  :config
  (apheleia-global-mode 1)
  ;; bun fmt takes its options from the repo's bunfig.toml, found from its
  ;; working directory upward, but reads .prettierignore only in that
  ;; directory. So it runs in the nearest directory with a .prettierignore, or
  ;; else in the buffer's, which is where apheleia runs formatters.
  (setf (alist-get 'bun-fmt apheleia-formatters)
        '("bun" "fmt" "--no-script"
          (when-let* ((dir (locate-dominating-file default-directory
                                                   ".prettierignore")))
            (list "--cwd" (expand-file-name dir)))
          "--stdin-filepath" filepath))
  ;; Replace black with ruff, gofmt with goimports, and Prettier with bun fmt.
  ;; Bun cannot format Ruby or Svelte, which need Prettier plugins.
  (dolist (el apheleia-mode-alist)
    (pcase (cdr el)
      ('black (setf (cdr el) 'ruff))
      ('gofmt (setf (cdr el) 'goimports))
      ((and (pred symbolp)
            (app symbol-name (pred (string-prefix-p "prettier")))
            (guard (not (memq (cdr el) '(prettier-ruby prettier-svelte)))))
       (setf (cdr el) 'bun-fmt)))))

(use-package editorconfig
  :config
  (editorconfig-mode 1))

(use-package expreg
  :bind (("C-=" . expreg-expand)
         ("C--" . expreg-contract)))

(setopt treesit-enabled-modes t)
(setopt treesit-font-lock-level 4)
;; provision.el installs every grammar; don't prompt mid-session, which blocks
;; the daemon.
(setopt treesit-auto-install-grammar 'never)

(setopt flymake-show-diagnostics-at-end-of-line nil)

(which-key-mode 1)
(which-key-setup-minibuffer)

;; atomic-chrome serves a browser extension, and only the Mac has a browser.
;; This is `when', not `:if', because straight installs a package before
;; use-package tests `:if'.
(when (eq system-type 'darwin)
  (defun shields/atomic-chrome-create-file-strategy (url extension)
    "Create atomic-chrome temp files in empty directories, so that tools are not
confused by other nearby files."
    (if extension
        (make-temp-file "atomic-chrome-" t)
      'buffer))

  (use-package atomic-chrome
    :demand t
    :straight (atomic-chrome
               :repo "KarimAziev/atomic-chrome"
               :type git
               :flavor nil
               :host github)
    :commands (atomic-chrome-start-server)
    :custom
    (atomic-chrome-buffer-open-style 'frame)
    (atomic-chrome-create-file-strategy #'shields/atomic-chrome-create-file-strategy)
    :config
    (atomic-chrome-start-server)))

;; Unsorted additions
;; Modern performance optimizations
(use-package gcmh
  :demand t
  :config
  (gcmh-mode 1))

;; Native compilation settings
(when (featurep 'native-compile)
  (setopt native-comp-async-report-warnings-errors 'silent)
  (setopt native-comp-jit-compilation t))

;; Increase process data chunks for better performance
(setopt read-process-output-max (* 4 1024 1024)) ; 4MiB

;; Skip RTL/bidi processing; we don't edit right-to-left text.
(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right)
(setopt bidi-inhibit-bpa t)

;; Defer fontification while typing for smoother input in large/treesit buffers.
(setopt redisplay-skip-fontification-on-input t)

;; Persist history over Emacs restarts
(use-package savehist
  :init
  (savehist-mode))

;; Don't block Emacs exit; that blocks automatic macOS upgrades.
(setopt confirm-kill-processes nil)

(provide 'init-editing)
;;; init-editing.el ends here
