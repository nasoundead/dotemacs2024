;; Install straight.el
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 5))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
	(url-retrieve-synchronously
	 "https://raw.githubusercontent.com/raxod502/straight.el/develop/install.el"
	 'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; 首次安装时浅克隆，减小从 GitHub 拉取仓库的体积/时间（只影响之后新 clone 的仓库）
(setq straight-vc-git-default-clone-depth 1)

;; (straight-use-package
;;   '(blink-search :type git :host github :repo "manateelazycat/blink-search"))

(straight-use-package 'use-package)
(require 'use-package-core)
(require 'use-package-ensure)
(setq straight-use-package-by-default t)

(provide 'init-straight)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-straight.el ends here
