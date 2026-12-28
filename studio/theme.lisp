(in-package #:keyway.studio)

;; Only the appearance preference is local to the client. Never read Lisp from it.
(defvar *palette-path*
  (merge-pathnames "clef/theme.txt"
    (let ((dir (uiop:getenv "XDG_STATE_HOME")))
      (if (and (plusp (length dir)) (uiop:absolute-pathname-p dir))
          (uiop:ensure-directory-pathname dir)
          (merge-pathnames ".local/state/" (user-homedir-pathname))))))

(defun load-palette ()
  (if (and *palette-path*
           (ignore-errors
             (with-open-file (in *palette-path* :if-does-not-exist nil)
               (and in (equal "light" (read-line in nil))))))
      :light :dark))

(defun save-palette (name)
  (when *palette-path*
    (ensure-directories-exist *palette-path*)
    (uiop:with-temporary-file (:stream out :pathname tmp :prefix ".appearance-"
                               :directory (uiop:pathname-directory-pathname *palette-path*))
      (write-line (string-downcase name) out)
      (finish-output out)
      (uiop:rename-file-overwriting-target tmp *palette-path*))))

(defparameter *styles*
 (ui:stylesheet
  '(".shell" :font-family "Adwaita Sans" :font-size 15 :background-color :base :color :text)
  '(".shell.dark"
    :--base "#1B1F2A" :--panel "#242938" :--bar "#242938" :--raised "#2B3141" :--key "#282E3D"
    :--edge "#444C60" :--text "#F2E8D5" :--subtle "#ABB4C8" :--accent "#FF8966"
    :--accent-bg "#403138" :--hot "#E4572E" :--action "#FF8966" :--on-action "#191F29"
    :--hover "#394357" :--press "#48546B" :--warn "#FFA382" :--link "#6AD3CA"
    :--dark "#171B24" :--outline "#FF916B" :--bound "#363646" :--teal "#6AD3CA")
  '(".shell.light"
    :--base "#F6F4EF" :--panel "#FFFEFA" :--bar "#FFFEFA" :--raised "#EAE9E5" :--key "#FFFFFF"
    :--edge "#CBD0D8" :--text "#1B1F2A" :--subtle "#505D71" :--accent "#AC3917"
    :--accent-bg "#FCE6DB" :--hot "#C74721" :--action "#B43D17" :--on-action "#FFFFFF"
    :--hover "#E4E9EF" :--press "#D6DFE7" :--warn "#A63616" :--link "#096961"
    :--dark "#EEEDE8" :--outline "#B13B16" :--bound "#FFEDE0" :--teal "#096961")
  '(".shell button, .shell field" :border-radius 6 :padding "0 6px" :font-weight "bold" :font-size 14)
  '(".mast, .side, .rail, .paper" :background-color :panel)
  '(".mast, .tabs" :border-bottom-width 1 :border-color :edge)
  '(".rail" :border-right-width 1 :border-color :edge)
  '(".side" :border-left-width 1 :border-color :edge)
  '(".footer" :background-color :dark :border-top-width 1 :border-color :edge)
  '(".filename, .eyebrow, .status, .section" :font-family "JetBrains Mono" :font-size 13 :text-overflow "ellipsis")
  '(".filename, .muted, .section" :color :subtle :text-overflow "ellipsis")
  '(".muted" :font-size 14)
  '(".section" :font-weight "bold")
  '(".status, .eyebrow" :color :teal :font-weight "bold")
  '(".title, .keytitle" :font-size 25 :font-weight "bold" :color :text :text-overflow "ellipsis")
  '(".shell .tool, .shell .tab, .shell .map" :background-color "transparent" :color :subtle)
  '(".shell .tab" :border-radius 0 :font-size 15)
  '(".shell .tab.current" :color :accent :border-bottom-width 3 :border-color :hot)
  '(".shell .map" :border-radius 0 :text-align "left" :padding "0 10px" :text-overflow "ellipsis" :color :text)
  '(".shell .map.current" :background-color :accent-bg :color :accent :border-left-width 4 :border-color :hot)
  '(".shell .switch, .shell .device, .shell .field, .shell .picker"
    :background-color :base :border-width 1 :border-color :edge
    :color :text :text-overflow "ellipsis")
  '(".shell .device" :background-color :bar)
  '(".shell .tool:disabled, .shell .switch:disabled" :color :subtle)
  '(".shell button.primary" :background-color :action :color :on-action)
  '(".shell button.primary:disabled" :background-color :raised :color :subtle)
  '(".shell .tab:hover, .shell .switch:hover, .shell .field:hover, .shell .tool:hover, .shell .map:hover" :background-color :hover :color :text)
  '(".shell button.primary:hover" :background-color :hot :color "#FFFFFF")
  '(".shell .cap" :background-color :key :border-width 1 :border-color :edge
    :border-radius 6 :padding 0 :font-family "JetBrains Mono" :font-size 18 :font-weight "normal"
    :text-align "center" :color :subtle)
  '(".shell .cap.special" :font-family "Adwaita Sans" :font-size 13)
  '(".shell .cap.tight" :font-size 14 :text-overflow "ellipsis")
  '(".shell .cap.special.tight" :font-size 10)
  '(".board" :position "relative" :overflow "hidden")
  '(".shell .zoom" :background-color :raised :color :text :padding 0 :font-size 14)
  '(".shell .zoom:hover" :background-color :hover :color :accent)
  '(".shell .zoom:disabled" :color :subtle)
  '(".pointer" :background-color :raised :border-radius "26px 26px 90px 90px")
  '(".local-key" :background-color :raised :color :subtle :border-radius 6 :text-align "center" :font-size 12)
  '(".shell .cap.bound" :background-color :bound :border-bottom-width 3 :border-bottom-color :hot :color :text)
  '(".letter, .mapping" :text-align "center" :font-weight "bold" :color :text :font-size 16)
  '(".mapping" :color :accent :font-family "Adwaita Sans" :font-size 11 :text-overflow "ellipsis")
  '(".tight .letter" :font-size 13)
  '(".tight .mapping" :font-size 10)
  '(".shell .cap.picked" :background-color :hot :border-width 2 :border-color :action :color "#FFFFFF")
  '(".picked .letter, .picked .mapping" :color "#FFFFFF")
  '(".shell .cap:hover" :border-width 2 :border-color :outline)
  '(".split" :position "relative")
  '(".faces" :position "absolute" :left 0 :top 0)
  '(".face" :text-align "center" :font-weight "bold" :font-size 14 :color "#132632" :text-overflow "ellipsis")
  '(".hold" :color :teal :font-size 13)
  '(".shell .cap.focused" :border-color :hot :border-width 2)))

(defparameter *clef-style*
  (ui:stylesheet *styles*
   '(".shell .source-line, .shell .code-line, .shell .prompt, .shell .operator"
     :font-family "JetBrains Mono" :font-size 14 :color :text :text-overflow "ellipsis")
   '(".shell .code-line" :color :teal)
   '(".shell .operator" :color :accent)
   '(".shell .prompt" :background-color :dark :font-weight "normal" :border-width 0)
   '(".shell .prompt:focus" :border-bottom-width 1 :border-color :teal)
   '(".shell .consolebar" :background-color :dark :border-top-width 1 :border-color :edge)
   '(".shell .logpane" :border-right-width 1 :border-color :edge)
   '(".shell .eventtitle" :font-size 15 :font-weight "bold" :color :accent)
   '(".shell .context" :background-color :base :border-radius 20 :padding "0 16px")
   '(".shell .active-mode, .shell .live" :color :accent :font-weight "bold" :font-size 16 :text-overflow "ellipsis")
   '(".shell .body" :color :text :font-size 15 :text-overflow "ellipsis")
   '(".shell .live" :text-align "center")
   '(".shell .device" :font-size 15 :font-weight "normal")
   '(".shell .mode-name" :color :text :font-size 16 :text-align "left" :text-overflow "ellipsis")
   '(".shell .mode-info" :color :subtle :font-size 13 :font-weight "normal" :text-align "left" :text-overflow "ellipsis")
   '(".shell .current .mode-name" :color :accent :font-weight "bold")
   '(".shell .mode-mark" :color :teal :font-size 15)
   '(".shell .map.current .mode-mark" :color :accent)
   '(".shell .filemenu" :background-color "transparent" :color :text :font-family "JetBrains Mono" :font-weight "normal" :text-overflow "ellipsis")
   '(".shell .nav" :color :subtle :background-color "transparent" :text-align "left" :padding "0 8px")
   '(".shell .nav:hover, .shell .nav.current, .shell .filemenu:hover" :background-color :raised :color :text)
   '(".shell .nav.current" :color :accent)
   '(".shell .device-dot" :font-size 16 :color :teal)
   '(".shell .device-frame" :border-radius 7 :border-width 1 :border-color :edge)
   '(".shell .device-frame .device" :border-width 0)
   '(".shell .definition .source-line, .shell .definition .operator, .shell .definition .code-line" :font-weight "normal" :text-align "left")
   '(".shell .definition" :background-color :dark :padding 10 :border-width 1 :border-color :edge :border-radius 6)
   '(".shell .definition:hover" :border-color :accent)
   '(".shell .previous" :font-family "JetBrains Mono" :text-overflow "ellipsis" :font-size 13 :font-weight "normal"
     :color :text :background-color :panel :text-align "left")
   '(".shell .previous:hover" :background-color :hover)
   '(".shell .hint" :font-size 14 :color :teal :text-align "left" :background-color "transparent")
   '(".shell .cap.inherited" :border-bottom-width 1 :border-color :edge)
   '(".shell .cap.inherited .letter" :color :subtle)
   '(".shell .cap .arrow" :color :accent :font-family "DejaVu Sans" :font-size 15 :text-align "center")
   '(".shell .cap.picked .arrow" :color "#FFFFFF")
   '(".shell .cap.signal" :background-color :hot :border-color :hot :color "#FFFFFF")
   '(".shell .cap.signal .letter, .shell .cap.signal .mapping, .shell .cap.signal .arrow" :color "#FFFFFF")))
