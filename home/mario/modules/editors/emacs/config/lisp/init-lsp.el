;;; init-lsp.el --- Language Server Protocol client -*- lexical-binding: t -*-

;;; Commentary:

;; Here the configuration for LSP-Mode.

;;; Code:

;;
;;; NOTE: These are taken from https://github.com/doomemacs/doomemacs/blob/master/modules/tools/lsp/config.el
(defvar archer-lsp--default-read-process-output-max nil)
(defvar archer-lsp--default-gcmh-high-cons-threshold nil)
(defvar archer-lsp--optimization-init-p nil)

(define-minor-mode archer-lsp-optimization-mode
  "Deploys universal GC and IPC optimizations for `lsp-mode' and `eglot'."
  :global t
  :init-value nil
  :group 'lsp
  (if (not archer-lsp-optimization-mode)
      (setq-default read-process-output-max archer-lsp--default-read-process-output-max
                    gcmh-high-cons-threshold archer-lsp--default-gcmh-high-cons-threshold
                    archer-lsp--optimization-init-p nil)
    ;; Only apply these settings once!
    (unless archer-lsp--optimization-init-p
      (setq archer-lsp--default-read-process-output-max (default-value 'read-process-output-max)
            archer-lsp--default-gcmh-high-cons-threshold (default-value 'gcmh-high-cons-threshold))
      (setq-default read-process-output-max (* 1024 1024))
      ;; REVIEW LSP causes a lot of allocations, with or without the native JSON
      ;;        library, so we up the GC threshold to stave off GC-induced
      ;;        slowdowns/freezes. Doom uses `gcmh' to enforce its GC strategy,
      ;;        so we modify its variables rather than `gc-cons-threshold'
      ;;        directly.
      (setq-default gcmh-high-cons-threshold (* 2 archer-lsp--default-gcmh-high-cons-threshold))
      (gcmh-set-high-threshold)
      (setq archer-lsp--optimization-init-p t))))

(defcustom archer-lsp-client 'eglot
  "Preferred lsp-client."
  :type 'symbol
  :group 'lsp)

;;
;;; LSP-MODE

(setup lsp-mode
  (:disable t)
  (:pkg t)
  (:autoload lsp)

  (:when-loaded
    ;; Function to enable corfu in lsp-mode
    (defun archer-lsp-mode-setup-completion ()
      (setf (alist-get 'styles (alist-get 'lsp-capf completion-category-defaults))
            '(orderless))) ;; Configure orderless

    ;; LSP completion with Corfu
    (when (corfu-mode)
      (setq lsp-completion-provider :none)
      (add-hook 'lsp-completion-mode-hook #'archer-lsp-mode-setup-completion)))

  (setopt lsp-keymap-prefix "C-c l"
          lsp-keep-workspace-alive nil
          lsp-auto-guess-root nil
          lsp-log-io nil
          lsp-restart 'auto-restart
          lsp-enable-symbol-highlighting t
          lsp-enable-on-type-formatting t
          lsp-signature-auto-activate nil
          lsp-signature-render-documentation t
          lsp-modeline-code-actions-enable nil
          lsp-modeline-diagnostics-enable nil
          lsp-headerline-breadcrumb-enable t
          lsp-semantic-tokens-enable nil
          lsp-eldoc-render-all t
          lsp-idle-delay 0.5
          lsp-enable-snippet t
          lsp-enable-folding nil
          lsp-enable-imenu t
          lsp-eldoc-hook '(lsp-hover))

  (:with-mode (c-mode c++-mode java-mode nix-mode rustic-mode cmake-mode terraform-mode)
    (:hook lsp-deferred))

  (:hook-into lsp-enable-which-key-integration))

(setup lsp-ui
  (:disable t)
  (:pkg t)
  (:autoload lsp-ui-mode)
  (:hook-into lsp-mode)
  (:load-after lsp)
  (:when-loaded
    (setopt lsp-ui-doc-enable t
            lsp-ui-doc-header t
            lsp-ui-doc-include-signature t
            lsp-ui-doc-border '(face-foreground 'default)
            lsp-ui-sideline-show-code-actions t
            lsp-ui-sideline-delay 0.05)))

(setup lsp-java
  (:disable t)
  (:pkg t)
  (:load-after lsp))

;;
;;; EGLOT

;; TODO: While this is working, I would like to try moving the "consumers"
;; in the dedicated section. For example, if I install modes I could manage
;; the programs and workspace configuration in that section.
(setup eglot
  ;; List of modes and servers
  (:when-loaded
    (add-to-list 'eglot-server-programs '((c++-mode c-mode c++-ts-mode c-ts-mode) "clangd"))
    (add-to-list 'eglot-server-programs '(terraform-mode . ("terraform-ls" "serve")))
    (add-to-list 'eglot-server-programs '((nix-mode nix-ts-mode) "nixd"))
    (add-to-list 'eglot-server-programs '((python-mode python-ts-mode) "basedpyright-langserver" "--stdio"))
    (add-to-list 'eglot-server-programs '(yaml-mode . ("yaml-language-server" "--stdio")))
    (add-to-list 'eglot-server-programs '(yaml-ts-mode . ("yaml-language-server" "--stdio")))

                                        ; NOTE: Consider moving this somewhere else, splitting the config in multiple parts
    (setq-default
     eglot-workspace-configuration
     '(:redhat (:telemetry (:enabled :json-false))
                                        ; NOTE: Also consider https://github.com/tepea-code/yaml-schema-router
               :yaml
               (:completion t
                            :hover t
                            :validate t
                            :format (:enable :json-false)
                            :schemaStore (:enable t)
                            :schemas (kubernetes ["k8s/**/*.yaml" "kubernetes/**/*.yaml" "manifests/**/*.yaml"])
                            :kubernetesCRDStore (:enable t)))))

  ;; This hook also runs when Eglot stops managing the buffer
  (defun archer-eglot-setup-capf ()
    "Use the combined completion while Eglot manages the buffer."
    (unless (fboundp 'archer-eglot-capf)
      (defalias 'archer-eglot-capf
        (cape-capf-super #'eglot-completion-at-point
                         #'yasnippet-capf
                         #'cape-file)))
    (if (eglot-managed-p)
        (progn
          (remove-hook 'completion-at-point-functions #'eglot-completion-at-point t)
          (add-hook 'completion-at-point-functions #'archer-eglot-capf nil t))
      (remove-hook 'completion-at-point-functions #'archer-eglot-capf t)))
  (:with-hook eglot-managed-mode-hook
    (:hook archer-eglot-setup-capf))

  ;; WIP: Test cache busting feature of cape
  (:with-after (cape)
    (advice-add 'eglot-completion-at-point :around #'cape-wrap-buster))

  ;; Hooks
  (:with-mode (c-mode c++-mode c-ts-mode c++-ts-mode java-mode nix-mode nix-ts-mode
                      python-mode python-ts-mode rustic-mode terraform-mode yaml-mode yaml-ts-mode)
    (:hook eglot-ensure)))

(setup eglot-java
  (:pkg t)
  (:load-after eglot)
  (:with-mode (java-mode)
    (:hook eglot-java-mode)))

(setup (:if-feature gcmh)
  (:with-hook (eglot-managed-mode-hook lsp-mode-hook)
    (:hook archer-lsp-optimization-mode)))

(provide 'init-lsp)
;;; init-lsp.el ends here
