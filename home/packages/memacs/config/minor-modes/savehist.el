;; -*- lexical-binding: t; -*-

(use-package savehist
  ;; To avoid history corruption, only enable save-histmode on a
  ;; successful init
  :hook after-successful-init)
