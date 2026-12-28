;; LGE runs the packaging command on SBCL and saves the application with Miser.
(use-modules (gnu packages))
(specifications->manifest
 '("bash" "coreutils" "diffutils" "findutils" "grep" "sed" "gawk" "patchelf" "unzip" "patch"
   "sbcl" "sdl3" "pango" "libffi" "vulkan-loader" "font-dejavu"
   "glslang" "spirv-cross" "libsoup" "openssl"))
