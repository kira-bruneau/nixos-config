;; -*- lexical-binding: t; -*-

(use-package json-ts-mode
  :mode "\\(\\.\\(jsonl?\\|mcmeta\\)\\|/\\(flake.lock\\|composer.lock\\)\\)\\'"
  :magic-fallback ("{" "\\[")
  :init
  (with-eval-after-load 'restclient
    (add-to-list 'restclient-content-type-modes '("application/json" . json-ts-mode))))
