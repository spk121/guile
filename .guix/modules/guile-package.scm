;;; Copyright © 2023-2026 Free Software Foundation, Inc.
;;;
;;; This file is part of GNU Guile.
;;;
;;; GNU Guile is free software; you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 3 of the License, or (at
;;; your option) any later version.
;;;
;;; GNU Guile is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with GNU Guile.  If not, see <http://www.gnu.org/licenses/>.

;; This file defines a Guix package.  It can be used to spawn an
;; interactive development environment:
;;
;;   guix shell
;;
;; Or it can be used to build Guile from a checkout in an isolated
;; environment:
;;
;;   guix build -f guix.scm
;;
;; Likewise, you may cross-compile it:
;;
;;   guix build -f guix.scm --target=x86_64-w64-mingw32
;;
;; … or perform a native build for another architecture, assuming
;; either offloading or transparent QEMU emulation is set up:
;;
;;   guix build -f guix.scm -s riscv64-linux

(define-module (guile-package)
  #:use-module (guix)
  #:use-module (guix git-download)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system trivial)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages bdw-gc)
  #:use-module (gnu packages compiler-tools)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages cross-base)
  #:use-module (gnu packages crypto)
  #:use-module (gnu packages gdb)
  #:use-module (gnu packages gettext)
  #:use-module (gnu packages gperf)
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages libunistring)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages multiprecision)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages readline)
  #:use-module (gnu packages tex)
  #:use-module (gnu packages texinfo)
  #:use-module (gnu packages version-control))

(define-public libunistring-mingw
  (package/inherit libunistring
    (arguments
     (substitute-keyword-arguments (package-arguments libunistring)
       ((#:phases phases #~%standard-phases)
        #~(modify-phases #$phases
            (add-after 'unpack 'patch-tests/nanosleep.c
              (lambda _
                (substitute* "tests/nanosleep.c"
                  (("# define WIN32_LEAN_AND_MEAN" all)
                   (string-append "#define nanosleep nanosleep_native\n" all)))))))))))

(define-public guile
  (let ((vcs-file? (or (git-predicate
                        (string-append (current-source-directory)
                                       "/../.."))
                       (const #t))))
    (package
      (name "guile")
      (version "3.0.99-git")
      (source (local-file "../.." "guile-checkout"
                          #:recursive? #t
                          #:select? vcs-file?))
      (build-system gnu-build-system)
      (arguments
       (list #:configure-flags
             #~'("--enable-mini-gmp"
                 #$@(if (target-x86-32?) ;<https://issues.guix.gnu.org/49368>
                        '("--disable-static" "CFLAGS=-g -O2 -fexcess-precision=standard")
                        '("--disable-static")) ;saves 3 MiB
                 #$@(if (target-mingw?)
                        (list "--without-64-calls"
                              "--disable-mini-gmp"
                              (string-append
                               "CFLAGS=-g -O2"
                               " -fexcess-precision=standard"
                               " -Wno-error=implicit-function-declaration"
                               " -Wno-error=incompatible-pointer-types"
                               " -Wno-error=int-conversion"
                               " -Wno-error=int-to-pointer-cast"
                               " -Wno-error=missing-prototypes"
                               " -Wno-error=unused-but-set-variable"))
                        '()))
             #:make-flags
             (if (target-mingw?)
               #~'("LDFLAGS=-Wc,-static-libgcc")
               #~'())
             #:modules `((ice-9 string-fun)
                         ,@%default-gnu-imported-modules)
             #:phases
             #~(modify-phases %standard-phases
                 (add-before 'bootstrap 'set-version
                   (lambda _
                     ;; Tell 'git-version-gen' what version this is, or it will
                     ;; just pick "UNKNOWN", making it unusable as a replacement
                     ;; for 'guile-3.0'.  XXX: This is inaccurate when using
                     ;; '--with-branch' but using (package-version this-package)
                     ;; wouldn't give us a valid version string.
                     (call-with-output-file ".tarball-version"
                       (lambda (port)
                         (display #$version port)))

                     ;; Set this one as well so 'version.test' passes.
                     (substitute* "GUILE-VERSION"
                       (("^GUILE_MICRO_VERSION=.*")
                        "GUILE_MICRO_VERSION=99\n"))))
                 (add-before 'configure 'pre-configure
                   (lambda* (#:key inputs #:allow-other-keys)
                     ;; Tell (ice-9 popen) the file name of Bash.
                     (let ((bash (false-if-exception
                                  (search-input-file inputs "/bin/sh"))))
                       (substitute* "module/ice-9/popen.scm"
                         ;; If bash is #f allow fallback for user to provide
                         ;; "bash" in PATH.  This happens when cross-building to
                         ;; MinGW for which we do not have Bash yet.
                         (("/bin/sh")
                          (or bash "/bin/sh"))))))
                 #$@(if (target-mingw?)
                   #~((add-after 'install 'wrap-executable
                      (lambda* (#:key inputs #:allow-other-keys)
                        (let* ((script-path (string-append
                                              #$output
                                              "/bin/run_guile.bat"))
                               (dll-paths-win
                                 (map (lambda (input)
                                        (let* ((unixpath-abs (cdr input))
                                               (winpath-abs
                                                 (string-replace-substring
                                                   unixpath-abs
                                                   "/"
                                                   "\\")))
                                          (string-append
                                            "%~dp0"
                                            "..\\"
                                            "..\\"
                                            "..\\"
                                            ".."
                                            winpath-abs
                                            "\\bin")))
                                      inputs))
                               (dll-string
                                 (string-join dll-paths-win ";")))
                          (call-with-output-file script-path
                            (lambda (port)
                              (format port (string-append
                                             "@echo off\n"
                                             "setlocal\n"
                                             "set \"PATH=~a;%PATH%\"\n"
                                             "set \"GUILE_LOAD_PATH="
                                             "%~~dp0..\\share\\guile\\3.0\"\n"
                                             "set \"GUILE_LOAD_COMPILED_PATH="
                                             "%~~dp0..\\lib\\guile\\3.0\\ccache\"\n"
                                             "\"%~~dp0\\guile.exe\"\n"
                                             "endlocal\n")
                                      dll-string)))))))
                   #~()))))

      (native-inputs
       (append (list autoconf
                     automake
                     libtool
                     gnu-gettext
                     flex
                     texinfo
                     texlive-scheme-basic         ;for "make pdf"
                     texlive-epsf
                     gperf
                     readline
                     lzip
                     tzdata             ;for tests

                     ;; Ensure we get a cross-pkg-config when needed.
                     pkg-config)

               ;; When cross-compiling, a native version of Guile itself
               ;; is needed.
               (if (%current-target-system)
                   (list this-package)
                   '())))
      (inputs
       (append (list gmp libffi)

               (if (target-mingw?)
                   '()
                   (list libxcrypt))          ;for the 'crypt' procedure

               ;; We need Bash when cross-compiling because some of the
               ;; scripts in bin/ refer to it.  Use 'bash-minimal' because
               ;; we don't need an interactive Bash with Readline and all.
               (if (target-mingw?)
                   (list gmp libiconv)
                   (list bash-minimal))))
      (propagated-inputs
       (cons (if (target-mingw?) libunistring-mingw libunistring)
             (list libgc)))

      (outputs '("out" "debug"))

      (native-search-paths
       (list (search-path-specification
              (variable "GUILE_LOAD_PATH")
              (files '("share/guile/site/3.0")))
             (search-path-specification
              (variable "GUILE_LOAD_COMPILED_PATH")
              (files '("lib/guile/3.0/site-ccache")))))
      (synopsis "Scheme implementation intended especially for extensions")
      (description
       "Guile is the GNU Ubiquitous Intelligent Language for Extensions, the
official extension language of the GNU system.  It is an implementation of
the Scheme language which can be easily embedded in other applications to
provide a convenient means of extending the functionality of the application
without requiring the source code to be rewritten.")
      (home-page "https://www.gnu.org/software/guile/")
      (license license:lgpl3+))))

(define (package-with-configure-flags p flags)
  "Return P with FLAGS as addition 'configure' flags."
  (package/inherit p
    (arguments
     (substitute-keyword-arguments (package-arguments p)
       ((#:configure-flags original-flags #~'())
        #~(append #$original-flags #$flags))))))

(define-public guile-without-threads
  (package
    (inherit (package-with-configure-flags guile
                                           #~'("--without-threads")))
    (name "guile-without-threads")))

(define-public guile-without-networking
  (package
    (inherit (package-with-configure-flags guile
                                           #~'("--disable-networking")))
    (name "guile-without-networking")))

(define-public guile-debug
  (package
    (inherit (package-with-configure-flags guile
                                           #~'("--enable-guile-debug")))
    (name "guile-debug")))

(define-public guile-strict-typing
  (package
    (inherit (package-with-configure-flags
              guile
              #~'("CPPFLAGS=-DSCM_DEBUG_TYPING_STRICTNESS=2")))
    (name "guile-strict-typing")))

(define-public x86_64-w64-mingw32-guile
  (let ((target "x86_64-w64-mingw32"))
    (package/inherit guile
      (name (string-append target "-guile"))

      ;; Force cross-compilation target for this package.
      (arguments
       (parameterize ((%current-target-system target))
         (append `(#:target ,target)

                 (substitute-keyword-arguments arguments
                   ((#:configure-flags flags #~'())
                    ;; Show the commands being run.
                    #~(cons "--disable-silent-rules" #$flags))
                   ((#:tests? _ #t)
                    ;; Disable tests: they cannot be executed when
                    ;; cross-compiling.
                    #f)))))

      ;; Set '%current-target-system' so that the conditionals that
      ;; appear in the original input fields work as expected.
      (inputs (parameterize ((%current-target-system target))
                inputs))
      (propagated-inputs
       (parameterize ((%current-target-system target))
         propagated-inputs))

      (native-inputs
       (modify-inputs native-inputs
         (append guile)                           ;the native Guile
         (replace "pkg-config"
           ;; Force use of the cross-pkg-config.
           (parameterize ((%current-target-system target))
             pkg-config))))

      ;; Cross-compilation is only guaranteed from x86_64-linux.
      (supported-systems '("x86_64-linux")))))

guile
