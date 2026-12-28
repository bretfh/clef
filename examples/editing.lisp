(in-package #:clef-user)

(define-command kill-line ()
  "Select to the end of the line, then cut to the clipboard."
  #+darwin (send-keys "s-S-<right>" "s-x")
  #-darwin (send-keys "S-<end>" "C-x"))

(define-mode emacs-editing "Move and edit in ordinary text fields."
  ("C-f" :right) ("C-b" :left)
  ("C-n" :down)  ("C-p" :up)
  ("C-a" #+darwin "s-<left>" #-darwin :home)
  ("C-e" #+darwin "s-<right>" #-darwin :end)
  ("C-d" :delete) ("C-h" :backspace)
  ("M-f" #+darwin "M-<right>" #-darwin "C-<right>")
  ("M-b" #+darwin "M-<left>" #-darwin "C-<left>")
  ("C-k" 'kill-line)
  ("C-y" #+darwin "s-v" #-darwin "C-v"))

(activate-when 'emacs-editing
  (except-applications "emacs" "org.gnu.Emacs" "foot" "kitty"
                       "com.apple.Terminal" "com.googlecode.iterm2"))

(define-mode firefox "Firefox navigation and tabs."
  ("C-s"     #+darwin "s-f" #-darwin "C-f")
  ("C-x C-f" #+darwin "s-l" #-darwin "C-l")
  ("C-x k"   #+darwin "s-w" #-darwin "C-w")
  ("C-x b"   "C-<tab>"))

(activate-when 'firefox (application-p "firefox" "org.mozilla.firefox"))
