(defpackage #:clef.build
  (:use #:cl)
  (:import-from #:dagger #:->))
(in-package #:clef.build)

(dagger:defmodule clef)

(defun toolchain (image engine archive)
  (-> (dagger:container)
      (dagger:import-image image)
      (dagger:with-env-variable "PATH" "/bin")
      (dagger:with-env-variable "LGE_LOCAL" "1")
      (dagger:with-env-variable "CL_SOURCE_REGISTRY" "/clef/")
      (dagger:with-env-variable "HOME" "/tmp/home")
      (dagger:with-workdir "/lge")
      (dagger:with-directory "/lge" engine)
      (dagger:with-file "/lge/output/miser-cl/miser-v0.5.0.zip" archive)
      (dagger:with-exec
       '("/bin/sh" "-ec"
         "mkdir -p /tmp/home /clef
export GUIX_ENVIRONMENT=$(dirname \"$(readlink -f /bin)\")
export LD_LIBRARY_PATH=$GUIX_ENVIRONMENT/lib
sh native/miser/kit"))))

(defun check (source image engine archive)
  "Exercise Clef's actual navigation keymap without opening a device."
  (-> (toolchain image engine archive)
      (dagger:with-directory "/clef" source)
      (dagger:with-env-variable "LGE_LISP" "miser")
      (dagger:with-exec '("./lge" "lisp" "--script" "/clef/.dagger/check.lisp"))
      dagger:stdout))

(defun build (source image engine archive)
  "Compile Clef with the LGE Miser backend and export both Linux targets."
  (let ((built
          (-> (toolchain image engine archive)
              (dagger:with-directory "/clef" source)
              (dagger:with-exec
               '("/bin/sh" "-ec"
                 "export GUIX_ENVIRONMENT=$(dirname \"$(readlink -f /bin)\")
export LD_LIBRARY_PATH=$GUIX_ENVIRONMENT/lib
exec ./lge build /clef/clef.asd /dist --miser")))))
    (dagger:with-directory (dagger:empty-directory) "/" (dagger:subdirectory built "/dist")
                           :include '("clef-guix" "clef-linux-x86_64"))))

(let ((inputs '((source :directory) (image :file) (engine :directory) (archive :file))))
  (dagger:register 'check inputs :string)
  (dagger:register 'build inputs :directory))

(defun ci (source environment engine runtime)
  "Test the portable map under Miser and the running SBCL service and UI under LGE."
  (-> environment
      (dagger:with-directory "/lge" engine)
      (dagger:with-directory "/clef" source)
      (dagger:with-directory "/miser" runtime)
      (dagger:with-workdir "/clef")
      (dagger:with-env-variable "LGE" "/lge")
      (dagger:with-env-variable "SDL_VIDEO_DRIVER" "offscreen")
      (dagger:with-env-variable "SDL_AUDIO_DRIVER" "dummy")
      (dagger:with-exec '("/bin/sh" "-ec" "/miser/miser .dagger/check.lisp && exec tools/test-client"))
      dagger:stdout))

(dagger:register 'ci '((source :directory) (environment :container) (engine :directory)
                       (runtime :directory)) :string)
