(in-package #:keyway)

#+darwin
(eval-when (:load-toplevel :execute)
  (sb-alien:load-shared-object "/System/Library/Frameworks/AppKit.framework/AppKit"))

(sb-alien:define-alien-routine ("objc_getClass" objc-class) sb-alien:unsigned-long
  (name sb-alien:c-string))
(sb-alien:define-alien-routine ("sel_registerName" objc-selector) sb-alien:unsigned-long
  (name sb-alien:c-string))
(sb-alien:define-alien-routine ("objc_msgSend" objc-get) sb-alien:unsigned-long
  (object sb-alien:unsigned-long) (selector sb-alien:unsigned-long))
(sb-alien:define-alien-routine ("objc_msgSend" objc-string) sb-alien:c-string
  (object sb-alien:unsigned-long) (selector sb-alien:unsigned-long))

(defun call-with-platform-focus (function)
  (let ((workspace (objc-class "NSWorkspace")) (pool (objc-class "NSAutoreleasePool"))
        (shared (objc-selector "sharedWorkspace")) (front (objc-selector "frontmostApplication"))
        (bundle (objc-selector "bundleIdentifier")) (utf8 (objc-selector "UTF8String"))
        (new (objc-selector "new")) (drain (objc-selector "drain")))
    (funcall function
             (lambda ()
               (let ((scope (objc-get pool new)))
                 (unwind-protect
                      (objc-string (objc-get (objc-get (objc-get workspace shared) front) bundle) utf8)
                   (objc-get scope drain)))))))
