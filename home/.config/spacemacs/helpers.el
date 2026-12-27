;; -*- lexical-binding: nil -*-

(defconst jake/is-mac (eq system-type 'darwin))
(defconst jake/is-linux (eq system-type 'gnu/linux))
(defconst jake/is-cleo (member (getenv "CLEO") '("1" "true")))
