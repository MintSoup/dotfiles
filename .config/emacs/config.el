;;; -*- lexical-binding: t -*-

(electric-pair-mode +1)

(setq recentf-max-menu-items 100
	  recentf-max-saved-items 100)

(recentf-mode +1)
(global-visual-line-mode +1)

(add-hook 'prog-mode-hook 'display-line-numbers-mode)
(add-hook 'conf-mode-hook 'display-line-numbers-mode)
(add-hook 'yaml-ts-mode-hook 'display-line-numbers-mode)
(add-hook 'Info-mode-hook 'visual-fill-column-mode)
(add-hook 'shell-mode-hook 'evil-normal-state)

(defun my-prog-nuke-trailing-whitespace ()
  (when (derived-mode-p 'prog-mode)
	(delete-trailing-whitespace)))

(add-hook 'before-save-hook 'my-prog-nuke-trailing-whitespace)

(setq make-backup-files nil)
(setq backup-directory-alist
	  `(("." . ,(concat user-emacs-directory "backups/"))))


(add-hook 'imenu-after-jump-hook
		  (lambda ()
			(evil-scroll-line-to-top (line-number-at-pos))))

(use-package lorem-ipsum
  :straight t)

(use-package fish-mode
  :straight t)

(winner-mode)

(defun indent-buffer ()
  "Call `indent-region' on the entire buffer."
  (interactive)
  (indent-region (point-min) (point-max) nil))

(defun tabify-buffer ()
  "Call `tabify' on the entire buffer."
  (interactive)
  (tabify (point-min) (point-max)))

(setq-default major-mode 'text-mode)


(with-eval-after-load 'tramp
  (setq tramp-default-method "ssh"
		;; To allow logging into non-standard
		;; systems, i.e. guix or nix where
		;; /bin/ls doesn't exist
		tramp-remote-path (append tramp-remote-path
								  '(tramp-own-remote-path))))

(setq sentence-end-double-space nil)


(use-package ztree
  :straight t)

(setq ediff-window-setup-function 'ediff-setup-windows-plain
	  ediff-split-window-function 'split-window-horizontally)

(setq epg-pinentry-mode 'loopback)

(setq gamegrid-glyph-height-mm 6.0)

(setq enable-recursive-minibuffers t)

(setq comint-input-ignoredups t)

(setq compilation-scroll-output t)
(add-hook 'compilation-filter-hook 'ansi-color-compilation-filter)


(use-package ace-window
  :straight t
  :config
  (ace-window-display-mode))

(use-package wgrep
  :straight t
  :config
  (general-define-key :keymaps 'grep-mode
					  :states 'normal
					  "i" 'wgrep-change-to-wgrep-mode)
  (general-define-key :keymaps 'wgrep-mode-map
					  :states 'normal
					  "i" 'evil-cp-insert))

(use-package dockerfile-mode
  :straight t)

(general-define-key
 :keymaps '(c-mode-map c++-mode-map java-mode-map)
 :states '(normal insert)
 "C-<return>" 'c-indent-new-comment-line)

(use-package mixed-pitch
  :straight t)

(setq treesit-enabled-modes '(rust-ts-mode))
(setq markdown-fontify-code-blocks-natively t)

(defun my/compilation-find-file-bazel-truename (orig marker filename directory &rest formats)
  "Open files reached through Bazel's execroot under their real path.
Inside Emacs, Bazel announces its execroot as the compilation directory, and
the execroot reaches the workspace through directory symlinks."
  (let ((find-file-visit-truename
         (or find-file-visit-truename
             (string-match-p "/execroot/" (expand-file-name filename directory)))))
    (apply orig marker filename directory formats)))

(advice-add 'compilation-find-file :around #'my/compilation-find-file-bazel-truename)

(defun my/compilation-reparse-on-finish (buffer _status)
  "Re-parse BUFFER once all output is in.
The `rust' error regexp spans the header line and the `-->' line below it.
When process output splits between the two, the header is parsed alone and
the `-->' line falls through to the `gnu' rule, which takes \"--> \" as part
of the file name."
  (with-current-buffer buffer
    (compilation--flush-parse (point-min) (point-max))
    (compilation--ensure-parse (point-max))))

(add-hook 'compilation-finish-functions #'my/compilation-reparse-on-finish)

(defun my/compilation-reparse-on-finish (buffer _status)
  "Re-parse BUFFER once all output is in.
The `rust' error regexp spans the header line and the `-->' line below it.
When process output splits between the two, the header is parsed alone and
the `-->' line falls through to the `gnu' rule, which takes \"--> \" as part
of the file name."
  (with-current-buffer buffer
    (compilation--flush-parse (point-min) (point-max))
    (compilation--ensure-parse (point-max))))

(add-hook 'compilation-finish-functions #'my/compilation-reparse-on-finish)
