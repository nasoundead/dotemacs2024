;;; init-org.el
;;; Code:

(straight-use-package 'org)


(defconst sea-org-directory
  (expand-file-name "~/org/")
  "org dir")

(defconst sea-prettify-symbols-alist
  '(("lambda" . ?λ)
    ("<-"     . ?←)
    ("->"     . ?→)
    ("->>"    . ?↠)
    ("=>"     . ?⇒)
    ("map"    . ?↦)
    ("/="     . ?≠)
    ("!="     . ?≠)
    ("=="     . ?≡)
    ("<="     . ?≤)
    (">="     . ?≥)
    ("=<<"    . (?= (Br . Bl) ?≪))
    (">>="    . (?≫ (Br . Bl) ?=))
    ("<=<"    . ?↢)
    (">=>"    . ?↣)
    ("&&"     . ?∧)
    ("||"     . ?∨)
    ("not"    . ?¬))
  "sea-prettify-symbols-alist")

(defconst sea-prettify-org-symbols-alist
  '(
    ("#+BEGIN_SRC"    . ?⌜)
    ("#+END_SRC"      . ?⌞)
    ("#+begin_src"    . ?⌜)
    ("#+end_src"      . ?⌞)

    ("#+BEGIN_QUOTE"  . ?«)
    ("#+END_QUOTE"    . ?»)
    ("#+begin_quote"  . ?«)
    ("#+end_quote"    . ?»)

    ("#+begin_verse" . "ζ")
    ("#+end_verse" . "□")
    ("#+BEGIN_VERSE" . "ζ")
    ("#+END_VERSE" . "□")

    ("#+RESULTS:"     . ?💻)
    ("#+CAPTION:" . "✑")
    ("#+ATTR_LATEX" . "🄛"))
  "sea-prettify-org-symbols-alist")

(defconst load-language-alist
  '((emacs-lisp . t)
    (python     . t)
    (js         . t)
    (css        . t)
    (C          . t)
    (java       . t)
    (plantuml   . t)
    (shell      . t)
    (calc       . t)
    )
  "Alist of org ob languages.")
(use-package plantuml-mode
  :after org
  :init
  ;; Enable plantuml-mode for PlantUML files
  (add-to-list 'auto-mode-alist '("\\.plantuml\\'" . plantuml-mode))
  ;; Integration with org-mode
  (cl-pushnew '(plantuml . t) load-language-alist)
  (add-to-list 'org-src-lang-modes '("plantuml" . plantuml))

  :config
  (setq org-plantuml-jar-path (expand-file-name "plantuml.jar" sea-etc-dir))
  (defun sea/plantuml-install ()
    "手动下载 plantuml.jar 到 `org-plantuml-jar-path'。
注意：不要挂到 org-mode-hook 里；jar 缺失时打开任意 org 文件都会同步联网，
网络不通时会直接卡死 Emacs（启动时的 dashboard agenda 也会触发）。"
    (interactive)
    (if (file-exists-p org-plantuml-jar-path)
        (message "plantuml.jar 已存在：%s" org-plantuml-jar-path)
      (url-copy-file "https://sourceforge.net/projects/plantuml/files/plantuml.jar/download"
                     org-plantuml-jar-path)
      (message "plantuml.jar 下载完成：%s" org-plantuml-jar-path))))

(use-package org
  :bind (("C-c a" . org-agenda)
	 ("C-c b" . org-switchb)
	 ("C-c x" . org-capture)
	 :map org-mode-map
	 ("C-c C-e" . org-emphasize))
  :hook ((org-babel-after-execute org-mode) . org-redisplay-inline-images)
  :custom-face
  (org-document-title ((t (:weight bold :height 1.2 :underline nil))))
  (org-level-1 ((t (:weight bold :height 1.25))))
  (org-level-2 ((t (:weight bold :height 1.15))))
  (org-level-3 ((t (:weight bold :height 1.12))))
  (org-level-4 ((t (:weight bold :height 1.09))))
  (org-level-5 ((t (:weight bold :height 1.06))))
  (org-level-6 ((t (:weight bold :height 1.03))))
  (org-level-7 ((t (:weight bold))))
  (org-level-8 ((t (:weight bold))))
  :config
  ;; org 外观：折叠块、省略号、行内 LaTeX、引用/诗句着色、隐藏星号/标记符
  (setq org-hide-leading-stars t)
  (setq org-hide-emphasis-markers t)
  (setq org-hide-block-startup t)
  (setq org-ellipsis "▼")
  (setq org-highlight-latex-and-related '(native entities))
  (setq org-fontify-quote-and-verse-blocks t)
  ;; 确保正文跟随标题缩进的核心配置
  (setq org-startup-indented t)  ; 启动时自动启用缩进模式
  ;; 启动时自动显示内联图片
  (setq org-startup-with-inline-images t)
  (setq org-hide-leading-stars t)
  ;; 全局强制英文星期，杜绝中文编码问题
  (setq system-time-locale "C")
  ;; capture 模板（C-c x）；目标文件不存在时首次 capture 会自动创建
  (setq org-directory sea-org-directory)
  (setq org-capture-templates
        `(("i" "Idea" entry (file ,(expand-file-name "idea.org" sea-org-directory))
           "*  %^{Title} %?\n%U\n%a\n")
          ("t" "Todo" entry (file ,(expand-file-name "gtd.org" sea-org-directory))
           "* TODO %?\n%U\n%a\n" :clock-in t :clock-resume t)
          ("n" "Note" entry (file ,(expand-file-name "note.org" sea-org-directory))
           "* %? :NOTE:\n%U\n%a\n" :clock-in t :clock-resume t)
          ("j" "Journal" entry (file+olp+datetree ,(expand-file-name "journal.org" sea-org-directory))
           "*  %^{Title} %?\n%U\n%a\n" :clock-in t :clock-resume t)
          ("b" "Book" entry (file+olp+datetree ,(expand-file-name "book.org" sea-org-directory))
           "* Topic: %^{Description}  %^g %? Added: %U")))
  ;; 把 org-roam 笔记目录纳入 agenda，让笔记里的 TODO 出现在日程中。
  ;; 注意：目录条目不递归，将来若在 roam/ 下建子目录放笔记，需把子目录也加进来
  (setq org-agenda-files
        (append (list (expand-file-name "todos.org" sea-org-directory)
                      (expand-file-name "roam/" sea-org-directory))
                org-agenda-files))
  ;; org 文件保存时不再询问编码，强制定为 UTF-8
  (defun sea/org-force-utf-8 ()
    (when (derived-mode-p 'org-mode)
      (set-buffer-file-coding-system
       (if sys/winp 'utf-8-dos 'utf-8-unix))))
  (defun sea/org-table-copy-html-to-clipboard ()
    (interactive)
    (unless (org-at-table-p) (user-error "光标要放在表格里"))
    (let ((html (orgtbl-to-html (org-table-to-lisp) nil)))
      (kill-new html)
      (message "HTML表格复制完成，粘贴Excel")))
  (defun sea/org-paste-excel-as-table ()
    "把剪贴板里Excel复制的TSV直接转换成Org表格插入"
    (interactive)
    (let ((clip (current-kill 0 t)))
      (unless (stringp clip) (user-error "剪贴板里没有文本"))
      (let* ((tsv (replace-regexp-in-string "\r" "" clip))
	     (table (with-temp-buffer
		      (org-mode)
		      (insert tsv)
		      ;; (16) = 以 TAB 作为字段分隔符
		      (org-table-convert-region (point-min) (point-max) '(16))
		      (buffer-substring-no-properties (point-min) (point-max)))))
	(insert table)
	(org-table-align)
	(message "✅ Excel表格已经转为Org表格"))))
  ;; Markdown -> Org: 把剪贴板里的 Markdown（如 AI 回复）转成 Org 插入
  (defun sea/yank-markdown-as-org ()
    "Convert markdown from the clipboard to Org and insert at point."
    (interactive)
    (let ((md (current-kill 0 t))
	  (coding-system-for-read 'utf-8)
	  (coding-system-for-write 'utf-8)
	  result)
      (unless md (user-error "剪贴板里没有文本"))
      (setq result
	    (with-temp-buffer
	      (insert md)
	      (shell-command-on-region
	       (point-min) (point-max)
	       "pandoc -f markdown -t org --wrap=none"
	       nil t)
	      (buffer-string)))
      (insert result)))
  (define-key! org-mode-map
    "C-c C-y" #'sea/yank-markdown-as-org)
  ;; 只在保存前改编码；不要挂 org-mode-hook：
  ;; set-buffer-file-coding-system 会把 buffer 标记为 modified，
  ;; 导致打开任意 org 文件后退出/关闭时被提示保存。
  (add-hook 'before-save-hook #'sea/org-force-utf-8)
  ;; ui enhance
  (defun enhance-ui-for-orgmode ()
    "enhance ui for orgmode."
    (dolist (pair sea-prettify-org-symbols-alist)
      (add-to-list 'prettify-symbols-alist pair))
    (prettify-symbols-mode 1)
    (visual-line-mode 1))
  (add-hook 'org-mode-hook #'enhance-ui-for-orgmode)
  ;; 强制设置正文与标题的缩进关系（每级标题的正文额外缩进）
  (setq org-indent-indentation-per-level 2)  ; 每级缩进 2 空格
  (setq org-indent-text-line-function 'org-indent-text-line)  ; 正文缩进函数
  ;; 禁用可能干扰缩进的设置
  ;; (setq org-adapt-indentation t)
  (setq org-todo-keywords '((sequence "TODO(t)" "WORK(w)" "HANGUP(h)" "|" "DONE(d)" "CANCEL(c)"))
	org-todo-keyword-faces '(("HANGUP" . warning))
	org-log-done 'time)
  ;; Babel
  (setq org-confirm-babel-evaluate nil
	org-src-fontify-natively t
	org-src-tab-acts-natively t)
  (org-babel-do-load-languages 'org-babel-load-languages load-language-alist)
  ;; 隐藏 emphasis 标记符 (* / _ + = ~)，只显示样式
  ;; Make verbatim with highlight text background.
  (add-to-list 'org-emphasis-alist
	       '("=" (:foreground "#d82880" :underline (:color "#e860b0"))))
  ;; Make deletion(obsolote) text foreground with dark gray.
  (add-to-list 'org-emphasis-alist
	       '("+" (:foreground "dark gray"
				  :strike-through t)))
  ;; Make code style around with box.
  (add-to-list 'org-emphasis-alist
	       '("~" (:box (:line-width 1
					:color "grey75"
					:style released-button))))
  );org

;; Rich text clipboard
(use-package org-rich-yank
  :bind (:map org-mode-map
	  ("C-M-y" . org-rich-yank)))

;; (use-package valign
;;   :custom (valign-fancy-bar t)
;;   :hook (org-mode . valign-mode))

;; Prose look: variable-pitch for text, fixed-pitch for code/tables
(use-package mixed-pitch
  :ensure t
  :hook (org-mode . mixed-pitch-mode)
  :custom
  (mixed-pitch-set-height t)
  (mixed-pitch-variable-pitch-cursor 'box)
  :config
  (dolist (face '(org-date org-tag org-code org-verbatim org-block
			   org-link font-lock-comment-face))
    (add-to-list 'mixed-pitch-fixed-pitch-faces face)))

;; Table of contents
(use-package toc-org
  :hook (org-mode . toc-org-mode))

;; Auto-toggle Org LaTeX fragments
(use-package org-fragtog
  :diminish
  :hook (org-mode . org-fragtog-mode))

;; Preview
(use-package org-preview-html
  :diminish
  :bind (:map org-mode-map
	  ("C-c C-h" . org-preview-html-mode))
  :init (when (featurep 'xwidget-internal)
	  (setq org-preview-html-viewer 'xwidget)))

;; Presentation
(use-package org-tree-slide
  :diminish
  :functions (org-display-inline-images
	      org-remove-inline-images)
  :bind (:map org-mode-map
	  ("s-<f7>" . org-tree-slide-mode)
	  :map org-tree-slide-mode-map
	  ("<left>" . org-tree-slide-move-previous-tree)
	  ("<right>" . org-tree-slide-move-next-tree)
	  )
  :hook
  ((org-tree-slide-play . (lambda ()
			    (text-scale-increase 4)
			    (org-display-inline-images)
			    (read-only-mode 1)))
   (org-tree-slide-stop . (lambda ()
			    (text-scale-increase 0)
			    (org-remove-inline-images)
			    (read-only-mode -1))))
  :init
  (setq org-tree-slide-header nil
	org-tree-slide-slide-in-effect t
	org-tree-slide-heading-emphasis nil
	org-tree-slide-cursor-init t
	org-tree-slide-progress-bar t
	org-tree-slide-modeline-display 'outside
	org-tree-slide-skip-done nil
	org-tree-slide-skip-comments t
	org-tree-slide-skip-outline-level 3))
;; org-superstar
(use-package org-superstar
  :custom
  ;; org-superstar-headline-bullets-list '("Ⅰ" "Ⅱ" "Ⅲ" "Ⅳ" "Ⅴ" "Ⅵ")
  (org-superstar-headline-bullets-list '("◉" "○" "●" "◇" "▸" "▹"))
  ;; org-superstar-prettify-item-bullets nil
  :hook (org-mode . org-superstar-mode))

;; (straight-use-package 'org-modern)
;; (use-package org-modern
;;   :straight t
;;   :hook (org-mode . org-modern-mode)
;;   :custom
;;   (org-modern-heading-numbers t)
;;   (org-modern-star ["⦿" "⌾" "⊚" "🞅" "▸" "▹"])
;;   (org-modern-hide-stars t)
;;   )

;; LaTeX 公式预览：行内公式默认偏小，放大
(with-eval-after-load 'org
  (setq org-format-latex-options
	(plist-put org-format-latex-options :scale 2.0)))

(use-package org-roam
  :after org
  :commands (org-roam-refresh-all-files-encoding)
  :custom
  (org-roam-database-connector 'sqlite-builtin)
  (org-roam-dailies-directory "daily/") ;; 默认日记目录, 上一目录的相对路径
  (org-roam-db-gc-threshold most-positive-fixnum) ;; 提高性能
  (org-roam-directory "~/org/roam/") ; 设置 org-roam 目录
  (org-time-stamp-formats
   '("<%Y-%m-%d %a %H:%M>" . "<%Y-%m-%d %a %H:%M>"))
  ;; 自定义默认模板
  (org-roam-capture-templates
   '(("d" "default" plain "%?"
      :if-new
      (file+head "${slug}-%<%Y%m%d%H%M%S>.org"
		 "#+title: ${title}\n#+date: %(let ((system-time-locale \"C\")) (format-time-string \"[%Y-%m-%d %a %H:%M]\"))\n#+last_modified: \n\n")
      :immediate-finish t)))
  :bind
  (("C-c n f" . org-roam-node-find)
   ("C-c n i" . org-roam-node-insert)
   ("C-c n o" . org-id-get-create)
   ("C-c n t" . org-roam-tag-add)
   ("C-c n a" . org-roam-alias-add)
   ("C-c n l" . org-roam-buffer-toggle)
   ("C-c n c" . org-roam-capture)
   ("C-c n d" . org-roam-dailies-map)
   ("C-c n u" . org-roam-ui-mode))
  :config
  (org-roam-setup)
  ;;--------------------------
  ;; Handling file properties for ‘LAST_MODIFIED’
  ;;--------------------------
  (defun pv/org-find-time-file-property (property &optional anywhere)
    "Return the position of the time file PROPERTY if it exists.
      When ANYWHERE is non-nil, search beyond the preamble."
    (save-excursion
      (goto-char (point-min))
      (let ((first-heading
	     (save-excursion
	       (re-search-forward org-outline-regexp-bol nil t))))
	(when (re-search-forward (format "^#\\+%s:" property)
				 (if anywhere nil first-heading)
				 t)
	  (point)))))

  (defun pv/org-has-time-file-property-p (property &optional anywhere)
    "Return the position of time file PROPERTY if it is defined.
	As a special case, return -1 if the time file PROPERTY exists but
	is not defined."
    (when-let ((pos (pv/org-find-time-file-property property anywhere)))
      (save-excursion
	(goto-char pos)
	(if (and (looking-at-p " ")
		 (progn (forward-char)
			(org-at-timestamp-p 'lax)))
	    pos
	  -1))))
  (defun pv/org-set-time-file-property (property &optional anywhere pos)
    "Set the time file PROPERTY in the preamble.

	When ANYWHERE is non-nil, search beyond the preamble.

	If the position of the file PROPERTY has already been computed,
	it can be passed in POS."
    (when-let ((pos (or pos
			(pv/org-find-time-file-property property))))
      (save-excursion
	(goto-char pos)
	(if (looking-at-p " ")
	    (forward-char)
	  (insert " "))
	(delete-region (point) (line-end-position))
	(let* ((now (let ((system-time-locale "C"))
		      (format-time-string "[%Y-%m-%d %a %H:%M]"))))
	  (insert now)))))

  (defun pv/org-set-last-modified ()
    "Update the LAST_MODIFIED file property in the preamble."
    (when (derived-mode-p 'org-mode)
      (pv/org-set-time-file-property "last_modified")))

  (defun org-roam-refresh-all-files-encoding ()
    "Fix date fields in all Org-roam files."
    (interactive)
    (dolist (file (org-roam-list-files))
      (when (file-exists-p file)
	(with-current-buffer (find-file-noselect file)
	  (save-excursion
	    (goto-char (point-min))
	    (when (re-search-forward "^#\\+date:" nil t)
	      (delete-region (line-beginning-position) (line-end-position))
	      (let ((s (let ((system-time-locale "C"))
			 (format-time-string "[%Y-%m-%d %a %H:%M]"
					     (file-attribute-modification-time
					      (file-attributes file))))))
		(insert "#+date: " s)))
	    (goto-char (point-min))
	    (when (re-search-forward "^#\\+last_modified:" nil t)
	      (delete-region (line-beginning-position) (line-end-position))
	      (insert "#+last_modified: ")))
	  (set-buffer-file-coding-system 'utf-8)
	  (save-buffer)
	  (kill-buffer)))))
  (message "Org-roam encoding fix done")

  (add-hook 'org-mode-hook (lambda () (add-hook 'before-save-hook #'pv/org-set-last-modified nil t)))
  )


(use-package org-roam-ui
  :straight
  (:host github :repo "org-roam/org-roam-ui" :branch "main" :files ("*.el" "out"))
  :after org-roam
  :config
  (setq org-roam-ui-sync-theme nil
	org-roam-ui-follow t
	org-roam-ui-update-on-save t
	org-roam-ui-open-on-start t
	;; 匹配 mindre 亮色主题的配色，覆盖默认同步主题（默认同步非 doom 主题时颜色不协调）
	org-roam-ui-custom-theme
	'((bg . "#F5F5F5")
	  (bg-alt . "#f2f3f5")
	  (fg . "#2e3338")
	  (fg-alt . "#585c60")
	  (red . "#9E0000")
	  (orange . "#d47500")
	  (yellow . "#54433a")
	  (green . "#16524F")
	  (cyan . "#0071bc")
	  (blue . "#23457f")
	  (violet . "#5c3e99")
	  (magenta . "#a1427a"))))


(use-package org-download
  :after org
  :custom
  (org-download-method 'directory)
  (org-download-image-dir "images")
  (org-download-heading-lvl nil)
  (org-download-timestamp "%Y%m%d-%H%M%S_")
  ;; 小图保持原始尺寸，大图只缩小到 600px 以内（org-image-max-width 只缩不放）
  (org-image-actual-width t)
  (org-image-max-width 600)
  (org-download-annotate-function 'ignore)
  :init
  (when (eq system-type 'windows-nt)
    (setq org-download-screenshot-method "convert clipboard: %s"))
  ;; :bind
  ;; ("C-M-y" . org-download-screenshot)
  :bind (:map org-mode-map
	  ("<f2>" . org-download-clipboard))
  :config
  (require 'org-download)
  ;; org-download-clipboard 会无条件调用 org-id-get-create，
  ;; 给当前标题插一个 :PROPERTIES:/:ID: 抽屉。这里把它压掉。
  (defun sea/org-download-clipboard--no-id (orig &rest args)
    (cl-letf (((symbol-function #'org-id-get-create) #'ignore))
      (apply orig args)))
  (advice-add #'org-download-clipboard :around #'sea/org-download-clipboard--no-id))

;; Web page -> Org (requires pandoc for HTML->Org conversion)
(use-package org-web-tools
  :after org
  :bind (:map org-mode-map
	  ("C-c w r" . org-web-tools-read-url-as-org)
	  ("C-c w e" . org-web-tools-insert-web-page-as-entry)
	  ("C-c w l" . org-web-tools-insert-link-for-url)))

(use-package org-appear
  :hook (org-mode . org-appear-mode)
  :custom
  (org-appear-delay 0.1)
  :config
  (setq org-appear-autoemphasis t
	org-appear-autosubmarkers t
	org-appear-autoentities t
	org-appear-autolinks nil))



(use-package svg-tag-mode
  :demand t
  :hook (org-mode . svg-tag-mode)
  :config
  (defun mk/svg-checkbox-empty()
    (let* ((svg (svg-create 14 14)))
      (svg-rectangle svg 0 0 14 14 :fill 'white :rx 2 :stroke-width 2.5 :stroke-color 'black)
      (svg-image svg :ascent 'center)
      ))

  (defun mk/svg-checkbox-filled()
    (let* ((svg (svg-create 14 14)))
      (svg-rectangle svg 0 0 14 14 :fill "#FFFFFF" :rx 2)
      (svg-polygon svg '((5.5 . 11) (12 . 3.5) (11 . 2) (5.5 . 9) (1.5 . 5) (1 . 6.5))
		   :stroke-color 'black :stroke-width 1 :fill 'black)
      (svg-image svg :ascent 'center)
      ))
  (defun mk/svg-checkbox-toggle()
    (interactive)
    (save-excursion
      (let* ((start-pos (line-beginning-position))
	     (end-pos (line-end-position))
	     (text (buffer-substring-no-properties start-pos end-pos))
	     (case-fold-search t)  ; Let X and x be the same in search
	     )
	(beginning-of-line)
	(cond ((string-match-p "\\[X\\]" text)
	       (progn
		 (re-search-forward "\\[X\\]" end-pos)
		 (replace-match "[ ]")))
	      ((string-match-p "\\[ \\]" text)
	       (progn
		 (search-forward "[ ]" end-pos)
		 (replace-match "[X]")))
	      ))))

  (defun svg-progress-percent (value)
    (svg-image (svg-lib-concat
		(svg-lib-progress-bar (/ (string-to-number value) 100.0)
				      nil :margin 0 :stroke 2 :radius 3 :padding 2 :width 11)
		(svg-lib-tag (concat value "%")
			     nil :stroke 0 :margin 0)) :ascent 'center))

  (defun svg-progress-count (value)
    (let* ((seq (mapcar #'string-to-number (split-string value "/")))
	   (count (float (car seq)))
	   (total (float (cadr seq))))
      (svg-image (svg-lib-concat
		  (svg-lib-progress-bar (/ count total) nil
					:margin 0 :stroke 2 :radius 3 :padding 2 :width 11)
		  (svg-lib-tag value nil
			       :stroke 0 :margin 0)) :ascent 'center)))

  (defconst date-re "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}")
  (defconst time-re "[0-9]\\{2\\}:[0-9]\\{2\\}")
  (defconst day-re "[A-Za-z]\\{3\\}")
  (defconst day-time-re (format "\\(%s\\)? ?\\(%s\\)?" day-re time-re))

  (setq svg-tag-action-at-point 'edit)

  (setq svg-lib-icon-collections
	`(("bootstrap" .
	   "https://icons.getbootstrap.com/assets/icons/%s.svg")
	  ("simple" .
	   "https://raw.githubusercontent.com/simple-icons/simple-icons/develop/icons/%s.svg")
	  ("material" .
	   "https://raw.githubusercontent.com/Templarian/MaterialDesign/master/svg/%s.svg")
	  ("octicons" .
	   "https://raw.githubusercontent.com/primer/octicons/master/icons/%s-24.svg")
	  ("boxicons" .
	   "https://boxicons.com/static/img/svg/regular/bx-%s.svg")))

  (setq svg-tag-tags
	`(
	  ;; Task priority
	  ("\\[#[A-Z]\\]" . ( (lambda (tag)
				(svg-tag-make tag :face 'org-priority
					      :beg 2 :end -1 :margin 0))))

	  ;; Progress
	  ("\\(\\[[0-9]\\{1,3\\}%\\]\\)" . ((lambda (tag)
					      (svg-progress-percent (substring tag 1 -2)))))
	  ("\\(\\[[0-9]+/[0-9]+\\]\\)" . ((lambda (tag)
					    (svg-progress-count (substring tag 1 -1)))))

	  ;; Checkbox
	  ("\\[ \\]" . ((lambda (_tag) (mk/svg-checkbox-empty))
			(lambda () (interactive) (mk/svg-checkbox-toggle))
			"Click to toggle."
			))
	  ("\\(\\[[Xx]\\]\\)" . ((lambda (_tag) (mk/svg-checkbox-filled))
				 (lambda () (interactive) (mk/svg-checkbox-toggle))
				 "Click to toggle."))

	  ;; Active date (with or without day name, with or without time)
	  (,(format "\\(<%s>\\)" date-re) .
	   ((lambda (tag)
	      (svg-tag-make tag :beg 1 :end -1 :margin 0))))
	  (,(format "\\(<%s \\)%s>" date-re day-time-re) .
	   ((lambda (tag)
	      (svg-tag-make tag :beg 1 :inverse nil :crop-right t :margin 0))))
	  (,(format "<%s \\(%s>\\)" date-re day-time-re) .
	   ((lambda (tag)
	      (svg-tag-make tag :end -1 :inverse t :crop-left t :margin 0))))

	  ;; Inactive date  (with or without day name, with or without time)
	  (,(format "\\(\\[%s\\]\\)" date-re) .
	   ((lambda (tag)
	      (svg-tag-make tag :beg 1 :end -1 :margin 0 :face 'org-date))))
	  (,(format "\\(\\[%s \\)%s\\]" date-re day-time-re) .
	   ((lambda (tag)
	      (svg-tag-make tag :beg 1 :inverse nil :crop-right t :margin 0 :face 'org-date))))
	  (,(format "\\[%s \\(%s\\]\\)" date-re day-time-re) .
	   ((lambda (tag)
	      (svg-tag-make tag :end -1 :inverse t :crop-left t :margin 0 :face 'org-date))))

	  ;; Keywords
	  ("TODO" . ((lambda (tag) (svg-tag-make tag :height 0.8 :inverse t
						 :face 'org-todo :margin 0 :radius 5))))
	  ("WORK" . ((lambda (tag) (svg-tag-make tag :height 0.8
						 :face 'org-todo :margin 0 :radius 5))))
	  ("DONE" . ((lambda (tag) (svg-tag-make tag :height 0.8 :inverse t
						 :face 'org-done :margin 0 :radius 5))))

	  ("FIXME\\b" . ((lambda (tag) (svg-tag-make "FIXME" :face 'org-todo :inverse t :margin 0 :crop-right t))))

	  ;; beautify pagebreak in orgmode
	  ("\\\\pagebreak" . ((lambda (tag) (svg-lib-icon "file-break" nil :collection "bootstrap"
							  :stroke 0 :scale 1 :padding 0))))

	  ))
  )

(provide 'init-org)
