;; -*- lexical-binding: t; -*-

(use-package js
  :mode (("\\.[mc]?js\\'" . js-ts-mode)
         ("\\.jsx\\'" . js-ts-mode))
  :interpreter (("node" . js-ts-mode)
                ("zx" . js-ts-mode))
  :init
  (with-eval-after-load 'compile
    (add-to-list 'compilation-error-regexp-alist 'node-stack)
    (add-to-list 'compilation-error-regexp-alist-alist
                 '(node-stack "[ \t]+at \\(.* (\\(?:file://\\)?\\(/.+?\\):\\([0-9]+\\):\\([0-9]+\\))\\)" 2 3 4 2 1))

    (add-to-list 'compilation-error-regexp-alist 'node-stack-unamed)
    (add-to-list 'compilation-error-regexp-alist-alist
                 '(node-stack-unamed "[ \t]+at \\(\\(?:file://\\)?\\(/.+?\\):\\([0-9]+\\):\\([0-9]+\\)\\)" 2 3 4 2 1))

    ;; Java compilation error regexp conflicts with node-stack
    (add-to-list 'compilation-error-regexp-alist-alist
                 '(java nil))

    ;; Ada compilation error regexp conflicts with node-stack-unamed
    (add-to-list 'compilation-error-regexp-alist-alist
                 '(ada nil)))

  (with-eval-after-load 'flycheck
    (setopt flycheck-javascript-eslint-executable "eslint_d"))

  (with-eval-after-load 'apheleia
    (add-to-list 'apheleia-formatters '(eslint . ("eslint_d" "--stdin" "--fix-to-stdout" "--stdin-filename" filepath))))

  (with-eval-after-load 'restclient
    (add-to-list 'restclient-content-type-modes '("application/js" . js-ts-mode))))

(use-package typescript-ts-mode
  :mode ("\\.[mc]?ts\\'"
         ("\\.tsx\\'" . tsx-ts-mode))
  :hook (tsx-ts-mode . sgml-electric-tag-pair-mode))
