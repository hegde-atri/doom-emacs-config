;;; -*- lexical-binding: t -*-
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(package-selected-packages '(org-fragtog vterm))
 '(safe-local-variable-values
   '((eval setq-local compile-command
      (concat "jcr " (shell-quote-argument (file-name-base buffer-file-name))))
     (eval add-hook 'after-save-hook #'org-md-export-to-markdown nil t))))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
