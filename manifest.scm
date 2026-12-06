;; Development environment for the CHIP-8 emulator on Guix System.
;;
;;   guix shell -m manifest.scm          # enter the environment
;;   make eggs                           # first time only: install the eggs
;;   make test / make run
;;
;; The project targets CHICKEN 5, while Guix now packages CHICKEN 6, so
;; CHICKEN 5 is defined here.  The first `guix shell` builds it from source
;; (a few minutes); afterwards it is cached in the store.
;;
;; Guix does not package the CHICKEN eggs this project needs (sdl2, bitstring,
;; srfi-151, ...), so they are installed with chicken-install into the
;; project-local repository .chicken/eggs-11 (see scripts/env.sh).

(use-modules (guix packages)
             (guix download)
             (guix gexp)
             (guix build-system gnu)
             ((guix licenses) #:prefix license:)
             (gnu packages))

;; Same recipe Guix used for CHICKEN 5.4.0 before the switch to CHICKEN 6.
(define chicken-5
  (package
    (name "chicken")
    (version "5.4.0")
    (source (origin
              (method url-fetch)
              (uri (string-append "https://code.call-cc.org/releases/"
                                  version "/chicken-" version ".tar.gz"))
              (sha256
               (base32
                "0pzcrnzkjw2sa44vy59wbygvlc3nva8zisprkdnvyrqi3jk4lp9w"))))
    (build-system gnu-build-system)
    (arguments
     (list
      ;; No `configure' script; run "make check" after "make install" as
      ;; prescribed by README.
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (delete 'check)
          (add-after 'install 'check
            (assoc-ref %standard-phases 'check)))
      #:make-flags
      #~(list "PLATFORM=linux"
              (string-append "PREFIX=" #$output)
              (string-append "VARDIR=" #$output "/var/lib"))
      ;; Parallel builds are not supported, as noted in README.
      #:parallel-build? #f))
    (native-search-paths
     (list (search-path-specification
            (variable "CHICKEN_REPOSITORY_PATH")
            ;; Binary version of CHICKEN 5.
            (files (list "var/lib/chicken/11")))))
    ;; csc and chicken-install need a C compiler at run time.
    (propagated-inputs (list (specification->package "gcc-toolchain")))
    (home-page "https://www.call-cc.org/")
    (synopsis "R5RS Scheme implementation that compiles native code via C")
    (description
     "CHICKEN is a compiler for the Scheme programming language.  CHICKEN
produces portable and efficient C, supports almost all of the R5RS Scheme
language standard, and includes many enhancements and extensions.")
    (license license:bsd-3)))

(packages->manifest
 (cons chicken-5
       (map specification->package
            (list
             ;; C toolchain used by csc/chicken-install to build eggs
             "gcc-toolchain"
             "make"
             "pkg-config"
             ;; SDL2 headers, libraries and sdl2-config, needed by the sdl2 egg
             "sdl2"
             ;; Basic tools so the environment also works with `guix shell --pure`
             "bash"
             "coreutils"
             "findutils"
             "grep"
             "sed"))))
