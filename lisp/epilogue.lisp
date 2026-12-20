(in-package :sl)

#+SLIP/FINAL-BUNDLE
(progn
  ;;; Prevent further redefinition of global functions/macros from our base
  ;;; packages. Could be annoying for development, but let's see.
  (let ((sealed %:*sealed-packages*))
    (when sealed
      (setf (gethash (find-package :sl) sealed) t
            (gethash (find-package :%) sealed) t)))

  ;;; Enable warnings about constant redefinitions (we don't want them while
  ;;; compiling the bundle; redefinitions are going to happen, that's a known
  ;;; fact).
  (setf %:*constant-warnings* t))
