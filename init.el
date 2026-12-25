(defconst sea-logo (expand-file-name
		    (if (display-graphic-p) "logo.png" "banner.txt")
		    sea-etc-dir)
  "Set logo. nil means official logo.")
;; (require 'init-package)
(require 'init-straight)
;; (require 'init-elpaca)

(require 'init-core)
(require 'init-utils)
(require 'init-yasnippet)

(require 'init-better-defaults)
(require 'init-projectile)
(require 'init-dired)

(require 'init-evil)
(require 'init-keybindings)
(require 'init-lookup)
(require 'init-ui)
(when (display-graphic-p)
  (require 'init-font))
(require 'init-modeline)
(require 'init-highlight)
(require 'init-vertico)
;; (require 'init-corfu)                  ; corfu 已被 lsp-bridge 的 acm 平替
(require 'init-navi)

(require 'init-pyim)

(require 'init-ai)
(require 'init-hydra)
(require 'init-folding)
(require 'init-flycheck)
(require 'init-vcs)
(require 'init-fanyi)

;; (require 'init-treemacs)
;; (require 'init-treesitter)
(require 'init-lsp-bridge)
;; (require 'init-lsp)
(require 'init-org)
;; (require 'init-py)
;; (require 'init-go)
;; (require 'init-rust)
;; (require 'init-web)


;; (setq custom-file (concat user-emacs-directory "custom.el"))
;; (load custom-file t t)
(dolist (dir (list sea-cache-dir sea-etc-dir))
  (unless (file-directory-p dir)
    (make-directory dir t)))
;; org-agenda-files 由 lisp/init-org.el 统一设置（todos.org + roam/ 目录）。
;; 不要在这里再加 org-agenda-files，否则会覆盖 init-org.el 里的设置。
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(custom-enabled-themes '(doom-one)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
