;; maak
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>
;; Copyright © FuncProgLinux <softwarelibre@urutau-ltd.org>

(define-module (maak maak)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 iconv)
  #:use-module (ice-9 match)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 string-fun)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:use-module (ice-9 getopt-long)
  #:use-module (maak dsl)
  #:use-module (maak shell)
  #:use-module (maak nix)
  #:use-module (maak guix)
  #:use-module (maak bundle)
  #:use-module (maak watch)
  #:use-module (maak cc)
  #:use-module (maak cargo)
  #:use-module (maak zig)
  #:use-module (maak python)
  #:use-module (maak frontend)
  #:use-module (maak maven)
  #:use-module (maak gradle)
  #:use-module (maak elisp)
  #:use-module (maak elixir)
  #:use-module (maak i18n)
  #:use-module (maak version)
  #:use-module (maak git)
  #:use-module (maak archive)
  #:use-module (maak container)
  #:use-module (maak niri)
  #:use-module (maak net)
  #:use-module (maak sift)
  #:use-module (maak veritas)
  #:use-module (maak release)
  #:re-export (log-message log-info
                           log-error
                           log-separator
                           bold-output
                           get-module-var
                           delete-file-recursively
                           rm-rf
                           manifest-shell
                           time-machine
                           time-machine-manifest-shell
                           program-shell
                           time-machine-program-shell
                           mkdir-p
                           cp
                           mv
                           quiet?
                           dry-run?
                           banner?
                           remkdir-p
                           maak-proc?
                           maak-task?
                           $
                           ~
                           syscall
                           cat
                           ;; ====== Programs and background jobs ======
                           run
                           run-pipeline
                           stage
                           stage?
                           pipeline-result?
                           pipeline-ok?
                           pipeline-outputs
                           pipeline-errors
                           job?
                           job-pid
                           job-command
                           job-done?
                           job-exit-code
                           wait-job

                           ;; ====== Errors ======
                           &maak-error
                           make-maak-error                           maak-error? 
                           maak-error-message
                           maak-error-hint
                           raise-maak-error
                           task-error
                           exception->message
                           ;; ====== Load paths ======
                           maak-load-path
                           add-load-path!
                           add-load-paths!
                           with-load-path
                           split-load-path
                           environment-load-paths
                           ;; ====== Pretty strings ======
                           string-lines
                           unlines
                           unwords
                           dedent-string
                           indent-string
                           text
                           ;; ====== Guix shells and containers ======
                           guix-shell
                           guix-container
                           guix-pack
                           ;; ====== Bundles ======
                           bundle
                           bundle-script
                           bundle-file-name
                           ;; ====== Watching ======
                           watch-files
                           watch-snapshot
                           watch-changed?
                           watch-tree
                           watch-interval
                           watch-relist
                           ;; ====== C and C++ ======
                           c-compiler
                           cxx-compiler
                           ar-command
                           pkg-config-command
                           compiler-for
                           object-file
                           compile-argv
                           compile
                           compile-objects
                           link-argv
                           link
                           static-library-argv
                           static-library
                           up-to-date?
                           environment-flags
                           pkg-config-argv
                           pkg-config
                           pkg-config-cflags
                           pkg-config-libs
                           pkg-config-exists?
                           pkg-config-version
                           ;; ====== Cargo and Rust ======
                           cargo-command
                           rustup-command
                           cargo-argv
                           cargo
                           cargo-output
                           cargo-metadata
                           cargo-package
                           cargo-package-version
                           cargo-package-names
                           cargo-binaries
                           cargo-target-directory
                           cargo-artifact-path
                           cargo-build
                           cargo-check
                           cargo-test
                           cargo-run
                           cargo-bench
                           cargo-fmt
                           cargo-clippy
                           cargo-doc
                           cargo-clean
                           cargo-fetch
                           cargo-update
                           cargo-publish
                           cargo-install
                           rustup-argv
                           rustup
                           rustup-output
                           rustup-active-toolchain
                           rustup-toolchains
                           rustup-install
                           rustup-target-add
                           rustup-component-add
                           ;; ====== Zig ======
                           zig-command
                           zig-argv
                           zig
                           zig-output
                           zig-build-argv
                           zig-build
                           zig-build-install
                           zig-build-test
                           zig-build-run
                           zig-build-uninstall
                           zig-build-clean
                           zig-build-steps
                           zig-build-exe
                           zig-build-lib
                           zig-build-obj
                           zig-test
                           zig-fmt
                           zig-fetch
                           zig-version
                           ;; ====== Python ======
                           uv-command
                           uvx-command
                           python-command
                           uv-argv
                           uv
                           uv-output
                           uv-version
                           uvx-argv
                           uvx
                           uv-init
                           uv-sync
                           uv-lock
                           uv-run
                           uv-add
                           uv-remove
                           uv-tree
                           uv-export
                           uv-build
                           uv-publish
                           uv-venv
                           uv-pip
                           uv-python
                           python-argv
                           python
                           python-output
                           python-version
                           python-module
                           pyproject-file
                           pyproject-data
                           python-project
                           python-project-name
                           python-project-version
                           python-requires-python
                           python-project-scripts
                           python-build-backend
                           python-test
                           python-lint
                           python-format
                           python-type-check
                           python-check
                           ;; ====== Frontend ======
                           package-manager
                           detect-package-manager
                           package-manager-kind
                           frontend-argv
                           frontend
                           frontend-output
                           frontend-install
                           frontend-ci
                           frontend-add
                           frontend-remove
                           frontend-run
                           frontend-exec
                           frontend-publish
                           frontend-build
                           frontend-test
                           frontend-lint
                           frontend-format
                           frontend-check
                           package-json-file
                           package-json
                           package-name
                           package-version
                           package-scripts
                           package-dependencies
                           package-dev-dependencies
                           ;; ====== Maven ======
                           maven-command
                           maven-wrapper?
                           maven-wrapper-command
                           maven-argv
                           maven
                           maven-output
                           maven-clean
                           maven-validate
                           maven-compile
                           maven-test
                           maven-package
                           maven-verify
                           maven-install
                           maven-deploy
                           maven-site
                           maven-dependency-tree
                           maven-effective-pom
                           ;; ====== Gradle ======
                           gradle-command
                           gradle-wrapper?
                           gradle-wrapper-command
                           gradle-argv
                           gradle
                           gradle-output
                           gradle-assemble
                           gradle-build
                           gradle-check
                           gradle-test
                           gradle-clean
                           gradle-run
                           gradle-tasks
                           gradle-dependencies
                           gradle-projects
                           gradle-publish
                           ;; ====== Emacs Lisp ======
                           emacs-command
                           emacs-batch-argv
                           emacs-batch
                           emacs-output
                           emacs-capture
                           elisp-quote
                           elisp-version
                           elisp-files
                           elisp-byte-compile
                           elisp-checkdoc
                           elisp-ert
                           elisp-header
                           elisp-package-version
                           elisp-package-requires
                           elisp-provides
                           elisp-feature
                           elisp-lexical-binding?
                           elisp-footer?
                           elisp-practices
                           elisp-practices-ok?
                           ;; ====== Elixir ======
                           mix-command
                           elixir-command
                           mix-argv
                           mix
                           mix-output
                           mix-cmd-argv
                           mix-test-argv
                           mix-test
                           mix-format-argv
                           mix-format
                           mix-release-argv
                           mix-release
                           mix-deps
                           mix-deps-get
                           mix-compile
                           mix-run
                           mix-clean
                           mix-version
                           elixir-version
                           mix-project-file
                           mix-lock-file
                           mix-project
                           mix-project-name
                           mix-project-version
                           mix-project-elixir
                           mix-project-umbrella?
                           mix-lock-versions
                           mix-lock-version
                           ;; ====== Guix values ======
                           guix-available?
                           guix-channels
                           guix-derivation
                           guix-build
                           guix-program
                           guix-derivation-at
                           guix-build-at
                           guix-program-at
                           ;; ====== Shell helpers ======
                           environment-assignments
                           decorate-command
                           elevation-command
                           detect-elevation-command
                           command-on-path?
                           shell-quote
                           which
                           command-exists?
                           require-command
                           capture
                           touch
                           ln-s
                           chmod-file
                           with-directory
                           cd
                           env-get
                           env-set!
                           env-unset!
                           with-env
                           with-env-vars
                           env-file-entries
                           load-env-file
                           home-dir
                           tmp-dir
                           read-file
                           write-file
                           install-file
                           install-directory
                           ;; ====== Nix helpers ======
                           nix-shell
                           nix-develop
                           nix-build
                           nix-flake-build
                           nix-flake-check
                           nix-run
                           ;; ====== i18n helpers ======
                           i18n-locale-dir
                           i18n-po-file
                           i18n-mo-file
                           i18n-pot-file
                           i18n-source-globs
                           i18n-extract
                           i18n-init
                           i18n-merge
                           i18n-compile
                           i18n-init-all
                           i18n-merge-all
                           i18n-compile-all
                           i18n-refresh
                           i18n-translator
                           i18n-language
                           ;; ====== Git ======
                           git
                           git-argv
                           git-output
                           git-init
                           git-clone
                           git-status
                           git-add
                           git-commit
                           git-tag
                           git-branch
                           git-switch
                           git-checkout
                           git-fetch
                           git-pull
                           git-push
                           git-log
                           git-diff
                           git-show
                           git-merge
                           git-rebase
                           git-reset
                           git-restore
                           git-stash
                           git-clean
                           git-cherry-pick
                           git-revert
                           git-remote
                           git-submodule
                           git-config
                           git-rev-parse
                           git-describe
                           git-current-branch
                           git-current-revision
                           git-describe-tag
                           git-remote-url
                           git-tags
                           git-remotes
                           git-dirty?
                           git-archive
                           git-archive-tar
                           git-archive-zip
                           ;; ====== Archives ======
                           tar-create
                           tar-extract
                           tar-list
                           tar-create-argv
                           tar-extract-argv
                           tar-list-argv
                           tar-compression-option
                           zip-create
                           zip-extract
                           zip-list
                           zip-create-argv
                           zip-extract-argv
                           zip-list-argv
                           ;; ====== Containers ======
                           container-engine
                           container-compose-command
                           detect-container-engine
                           detect-compose-command
                           container-available?
                           compose-available?
                           container-argv
                           container
                           container-output
                           container-run-argv
                           container-run
                           container-build-argv
                           container-build
                           container-ps-argv
                           container-ps
                           container-images-argv
                           container-images
                           container-stop-argv
                           container-stop
                           container-rm-argv
                           container-rm
                           container-exec-argv
                           container-exec
                           container-logs-argv
                           container-logs
                           container-pull-argv
                           container-pull
                           container-push-argv
                           container-push
                           container-tag-argv
                           container-tag
                           container-inspect-argv
                           container-inspect
                           compose-argv
                           run-compose
                           compose-output
                           compose-up-argv
                           compose-up
                           compose-down-argv
                           compose-down
                           compose-build-argv
                           compose-build
                           compose-logs-argv
                           compose-logs
                           compose-ps-argv
                           compose-ps
                           compose-exec-argv
                           compose-exec
                           compose-run-argv
                           compose-run
                           compose-pull-argv
                           compose-pull
                           compose-restart-argv
                           compose-restart
                           compose-config-argv
                           compose-config
                           ;; ====== niri ======
                           niri
                           niri-available?
                           niri-argv
                           niri-capture
                           niri-action
                           niri-action-argv
                           niri-version
                           niri-outputs
                           niri-workspaces
                           niri-windows
                           niri-layers
                           niri-keyboard-layouts
                           niri-focused-output
                           niri-focused-window
                           niri-pick-window
                           niri-pick-color
                           niri-overview-state
                           niri-casts
                           niri-request-error
                           niri-focus-workspace
                           niri-focus-workspace-previous
                           niri-focus-column
                           niri-focus-monitor
                           niri-focus-window
                           niri-focus-window-previous
                           niri-close-window
                           niri-fullscreen-window
                           niri-toggle-windowed-fullscreen
                           niri-toggle-overview
                           niri-spawn
                           niri-spawn-sh
                           niri-quit
                           niri-screenshot
                           niri-screenshot-screen
                           niri-screenshot-window
                           niri-power-off-monitors
                           niri-power-on-monitors
                           niri-move-window-to-workspace
                           niri-move-column-to-workspace
                           niri-move-window-to-monitor
                           niri-move-column-to-monitor
                           niri-set-window-width
                           niri-set-column-width
                           niri-set-workspace-name
                           niri-unset-workspace-name
                           niri-output
                           niri-output-argv
                           niri-output-on
                           niri-output-off
                           niri-output-mode
                           niri-output-scale
                           niri-output-transform
                           niri-output-position
                           ;; ====== Downloads ======
                           fetch-command
                           detect-fetch-command
                           fetch-available?
                           curl
                           curl-argv
                           curl-output
                           curl-get-argv
                           curl-get
                           curl-text-argv
                           curl-text
                           curl-head-argv
                           curl-head
                           curl-status-argv
                           curl-status
                           curl-post-argv
                           curl-post
                           curl-download-argv
                           curl-download
                           curl-upload-argv
                           curl-upload
                           wget
                           wget-argv
                           wget-output
                           wget-download-argv
                           wget-download
                           wget-mirror-argv
                           wget-mirror
                           wget-text-argv
                           wget-text
                           download
                           ;; ====== sift ======
                           sift-command
                           sift-files
                           sift-argv
                           sift
                           sift-status
                           sift-exit-meaning
                           sift-format
                           sift-check
                           sift-lint
                           sift-ci
                           ;; ====== Veritas ======
                           veritas-expression
                           veritas-env
                           veritas-test-argv
                           veritas-shell-command
                           veritas-test
                           ;; ====== Releases ======
                           release-config
                           release-config?
                           release-config-package-name
                           release-config-version-source
                           release-config-version-source-pattern
                           release-config-version-copies
                           release-config-changelog-file
                           release-config-changelog-level
                           release-config-debian-changelog-file
                           release-config-spec-file
                           release-config-release-gate
                           release-config-by-workflow?
                           release-config-version-paths
                           release-config-version-refresh
                           release-config-version-shape
                           release-version
                           release-rewrite
                           release-disagreements
                           release-stale-names
                           release-rename!
                           release-sync-copies!
                           release-refresh!
                           release-notes-text
                           release-changelog-heading
                           release-changelog-entry
                           release-changelog!
                           release-debian-entry
                           release-debian!
                           release-spec-entry
                           release-spec!
                           release-body
                           release-gate!
                           release-commit!
                           release-tag!
                           release-publish!
                           release-print-version
                           release-check-version
                           release-sync-version
                           release-cut
                           ;; ====== Version ======
                           maak-version
                           maak-version-string
                           maak-homepage
                           maak-license
                           print-version)
  #:export (resolve-maak-tasks list-tasks tasks-table
                              run-tasks run-tasks-parallel
                              run-task
                              format-task-doc available-task-names
                              unknown-task-error
                              task-metadata! task-meta task-depends
                              task-hidden? task-example task-order))

(define* (resolve-maak-tasks #:key (module-name '(maak)))
  "Return the runnable tasks of MODULE-NAME as `(NAME . VARIABLE)' pairs.

When the module declares exports, only those are considered; otherwise every
procedure the module defines counts as a task.  See the export rules in the
Tasks page of the documentation, docs/tasks.org."
  (let* ((mod (resolve-module module-name))
         (public-mod (module-public-interface mod))
         ;; Check if a public interface exists AND contains at least one export.
         (has-exports? (and public-mod
                            (not (null? (module-map (lambda (name var)
                                                      name) public-mod)))))
         ;; If it has exports, search only those. Otherwise, fall back to the whole module.
         (target-mod (if has-exports? public-mod mod))
         (tasks (filter (lambda (x)
                          (not (equal? #f x)))
                        (module-map (lambda (name var)
                                      (cond
                                        ((maak-task? var)
                                         (cons name var))
                                        (else #f))) target-mod))))
    tasks))

(define (task-name<? a b)
  "Order two tasks by name, so a listing or an error message is stable."
  (string<? (symbol->string (car a))
            (symbol->string (car b))))

(define (available-task-names)
  "Return the names of the tasks maak can currently run, sorted."
  (map (lambda (task)
         (symbol->string (car task)))
       (sort (resolve-maak-tasks) task-name<?)))

;; ====== What a task declares about itself ======
;;
;; A docstring says what a task does.  Three things about a task are not prose,
;; and they arrive as an ordinary call after the definition:
;;
;;   (define (deploy) "Ship it." (run (list "rsync" ...)))
;;   (task-metadata! deploy
;;                   #:depends '(build test)
;;                   #:example "maak deploy prod.example.com")
;;
;; The vocabulary is three fields -- what the task needs first, whether a
;; listing should offer it, and how one is invoked -- and it is deliberately
;; closed.  A vocabulary is a decision about what a task is; one that grows a
;; field for every need stops being one.  A fourth field is a change to this
;; file and an argument in the guide's Tasks page, not a key a project adds.
;;
;; The metadata lives on the procedure, which is what makes it a property of the
;; task rather than of its name: it dies with the task it describes, so a run
;; that loads a different Maak file cannot inherit it.

(define-record-type <task-meta>
  (make-task-meta depends hidden? example)
  task-meta?
  (depends task-meta-depends)
  (hidden? task-meta-hidden?)
  (example task-meta-example))

(define (task-depends-names depends)
  "Return DEPENDS as the task names it declares, as symbols."
  (unless (list? depends)
    (raise-maak-error
     (format #f "task-metadata!: #:depends takes a list of task names, got ~s"
             depends)
     #:hint "Write #:depends '(build fmt), naming the tasks this one needs first."))
  (map (lambda (name)
         (cond
           ((symbol? name) name)
           ((string? name) (string->symbol name))
           (else
            (raise-maak-error
             (format #f "task-metadata!: ~s does not name a task" name)
             #:hint "A dependency is a task name, written as a symbol or a string."))))
       depends))

(define* (task-metadata! task #:key (depends '()) (hidden? #f) (example #f))
  "Record what TASK declares about itself.

TASK is the procedure the task is defined as, so this call goes after the
definition, where the name is bound:

@example
(define (deploy) \"Ship it.\" (run (list \"rsync\" ...)))
(task-metadata! deploy
                #:depends '(build test)
                #:example \"maak deploy prod.example.com\")
@end example

DEPENDS names the tasks that must have finished before this one starts, as a
list of symbols or strings; a dependency says *when* a task may run, never
whether it does, because maak has no notion of up to date.  HIDDEN? keeps the
task out of the listings -- the human one and the machine-readable one an editor
reads -- while still letting it be run by name and needed by another task.
EXAMPLE is an invocation to show a reader, prose rather than a value.

The call returns TASK, so a file may write it inline.  A declaration that cannot
be honoured -- a dependency that is not a name, an example that is not a string,
metadata for something that is not a task -- is a maak error where it is
written, rather than a task that runs in the wrong order later."
  (unless (procedure? task)
    (raise-maak-error
     (format #f "task-metadata! expects the procedure a task is defined as, got ~s"
             task)
     #:hint "Write (task-metadata! deploy #:depends '(build)) after the definition of `deploy'."))
  (when (and example (not (string? example)))
    (raise-maak-error
     (format #f "task-metadata!: #:example takes the invocation as a string, got ~s"
             example)
     #:hint "Write #:example \"maak deploy prod.example.com\"."))
  (set-procedure-property!
   task 'maak-task-meta
   (make-task-meta (task-depends-names depends) (and hidden? #t) (and example example)))
  task)

(define (task-meta task)
  "Return what TASK declares about itself, or #f when it declares nothing."
  (and (procedure? task)
       (procedure-property task 'maak-task-meta)))

(define (task-depends task)
  "Return the names of the tasks TASK needs to have finished first, in order."
  (let ((meta (task-meta task)))
    (if meta (task-meta-depends meta) '())))

(define (task-hidden? task)
  "Return #t when TASK asks the listings to leave it out."
  (let ((meta (task-meta task)))
    (and meta (task-meta-hidden? meta) #t)))

(define (task-example task)
  "Return the invocation TASK holds up as an example, or the empty string."
  (let ((meta (task-meta task)))
    (if (and meta (task-meta-example meta)) (task-meta-example meta) "")))

;; ====== The listing a shell reads ======
;;
;; `--list=completion' prints one task a line: the name, a tab, and the first
;; line of the task's documentation.  That is what a completion menu has room
;; for -- zsh and fish show one line beside a candidate -- and it is why the
;; layout exists rather than the completion scripts parsing `--list' themselves.

(define (task-summary doc)
  "Return DOC as the one line a completion menu shows for a task.

The first line that is not blank is the summary: a docstring leads with what the
task does, and a menu shows that and nothing more.  Runs of whitespace become one
space, so a summary written inside an indented definition still reads as a line,
and a task with no docstring has no summary."
  (if (string=? doc "")
      ""
      (let ((line (find (lambda (candidate) (not (blank-line? candidate)))
                        (string-split doc #\newline))))
        (if line (string-join (string-tokenize line) " ") ""))))

;; ====== The order a run puts the tasks in ======
;;
;; A dependency orders a run and nothing else.  Nothing here asks whether a task
;; is up to date, and nothing is remembered between runs, which is what keeps
;; the ordering from becoming a cache by the back door: every task named, and
;; every task a named one needs, runs.

(define* (task-order tasks #:key (known (resolve-maak-tasks)))
  "Return TASKS as the list to run, with each task's dependencies before it.

A task named twice appears once, and a dependency that two tasks share runs once
before the first of them.  The order the tasks were given is kept otherwise, so
a run of several tasks still reads in the order it was written.

KNOWN is the `(NAME . VARIABLE)' alist the order is resolved against,
`resolve-maak-tasks' by default.  A dependency that names no task of the file,
and a dependency cycle, are maak errors: both leave a run that cannot honour
what the file says, and a silently shortened run is the kind of thing that only
shows up as a deploy that shipped half."
  (define (dependencies-of task)
    (let ((entry (assoc task known)))
      (unless entry
        (unknown-task-error task))
      (task-depends (variable-ref (cdr entry)))))
  (define (visit task seen path)
    ;; Return (ORDER . SEEN) for TASK and everything it needs, dependencies
    ;; first and each of them once.  PATH is the chain being visited, which is
    ;; how a cycle is told from a diamond.
    (cond
      ((memq task seen) (cons '() seen))
      ((memq task path)
       (raise-maak-error
        (format #f "dependency cycle: ~a"
                (string-join (map symbol->string (reverse (cons task path)))
                             " -> "))
        #:hint "Remove one of the dependencies; a task may not need itself, directly or through other tasks."))
      (else
       (let walk ((remaining (dependencies-of task)) (order '()) (seen seen))
         (if (null? remaining)
             (cons (append order (list task)) (cons task seen))
             (let ((sub (visit (car remaining) seen (cons task path))))
               (walk (cdr remaining) (append order (car sub)) (cdr sub))))))))
  (let walk ((remaining tasks) (order '()) (seen '()))
    (if (null? remaining)
        order
        (let ((sub (visit (car remaining) seen '())))
          (walk (cdr remaining) (append order (car sub)) (cdr sub))))))

(define* (format-task-doc name doc #:key (needs '()))
  "Return the lines that describe task NAME, given its docstring DOC.

A docstring that is one paragraph starts inline after the name, and every
continuation line aligns under the first word of the documentation, so a
docstring wrapped over several lines reads as one block:

@example
build: Compile the project.
       The result lands in ./target.
@end example

A docstring with a blank line in it is a set of paragraphs, and running text
would flatten that shape away, so it prints as a block instead: the name on its
own line and every line indented to the same column, with the blank lines left
blank.

Common leading indentation is removed first with `dedent-string', so a
docstring written inside an indented function still reads flush left.

NEEDS names the tasks this one requires to have finished first, and is printed
under the documentation as a line of its own, aligned to the same margin; a task
that needs nothing prints nothing extra."
  (let* ((label (string-append (bold-output name) ":"))
         (prefix (string-append name ": "))
         ;; The column the documentation aligns to: the visible length of the
         ;; name and its colon and space.  The ANSI codes `bold-output' adds
         ;; occupy no column, which is why the margin comes from PREFIX rather
         ;; than from LABEL.
         (margin (make-string (string-length prefix) #\space))
         (text (and (string? doc) (dedent-string doc)))
         (lines (if (and text (not (string=? text "")))
                    (string-split text #\newline)
                    '()))
         (indented (lambda (line)
                     ;; A blank line inside the documentation stays blank
                     ;; rather than being padded out to the margin.
                     (if (string=? line "") ""
                         (string-append margin line))))
         (needed (if (null? needs)
                     '()
                     (list (string-append margin "needs: "
                                          (string-join needs ", "))))))
    (append
     (cond
       ((null? lines)
        (list label))
       ((any blank-line? lines)
        (cons label (map indented lines)))
       (else
        (cons (string-append prefix (car lines))
              (map indented (cdr lines)))))
     needed)))

;; ====== The listing a person reads ======
;;
;; The table aligns every documentation line on one column rather than on each
;; task's own name, which is what makes a long list readable: the documentation
;; of `docs' and of `push-docker-latest' starts in the same place.  A name longer
;; than the column keeps a line of its own and its documentation moves under it,
;; so the column is a setting rather than a consequence of the longest name in
;; the file.
;;
;; The documentation itself is printed as it was written -- a docstring that
;; wraps is a docstring that wraps -- unless a width was asked for, in which case
;; each line is folded into the columns that are left over.  Folding by default
;; would reflow code samples and `Args:' tables that were laid out on purpose.

;; The widest a name may be before its documentation moves under it, and the
;; column the documentation is indented to: two spaces of lead, the name, two
;; spaces of separation.
(define %listing-name-width 24)
(define %listing-lead 2)
(define %listing-separation 2)

;; The narrowest a folded documentation line may be, so a width too small for
;; the widest name in the file still prints something readable.
(define %listing-minimum-doc-width 20)

(define (listing-entry task)
  "Return TASK as (NAME DOC NEEDS EXAMPLE), or #f when it is not to be listed."
  (let ((proc (variable-ref (cdr task))))
    (and (not (task-hidden? proc))
         (list (symbol->string (car task))
               (let ((doc (procedure-documentation proc)))
                 (if (string? doc) (dedent-string doc) ""))
               (map symbol->string (task-depends proc))
               (task-example proc)))))

(define (listing-entries tasks)
  "Return the entries of TASKS that a listing shows, in the order given."
  (filter-map listing-entry tasks))

(define (fold-line line width)
  "Return LINE as the lines it takes to fit WIDTH columns, or as itself.

Words are moved to the next line rather than split, so a URL or a long
identifier that does not fit still reads as one word, on a line of its own."
  (if (or (not width) (< (string-length line) width))
      (list line)
      (let loop ((words (string-tokenize line)) (current "") (lines '()))
        (cond
          ((null? words) (reverse (if (string=? current "") lines
                                      (cons current lines))))
          ((string=? current "") (loop (cdr words) (car words) lines))
          ((<= (+ 1 (string-length current) (string-length (car words))) width)
           (loop (cdr words) (string-append current " " (car words)) lines))
          (else (loop words "" (cons current lines)))))))

(define (listing-doc-lines doc doc-width)
  "Return DOC as the lines a listing prints, folded to DOC-WIDTH when given."
  (if (string=? doc "")
      '()
      (append-map (lambda (line)
                    (if (blank-line? line) (list "") (fold-line line doc-width)))
                  (string-split doc #\newline))))

(define* (format-task-entry entry #:key (name-width 0) (width #f) (long? #f))
  "Return ENTRY, a task's (NAME DOC NEEDS EXAMPLE), as the lines of a table row.

The name is emphasised and padded to NAME-WIDTH, and the documentation starts
after it; a name wider than the column keeps its own line.  WIDTH, when given,
is the widest line the entry may produce, which is what folds the documentation.
NEEDS and, with LONG?, EXAMPLE follow the documentation in the same column."
  (match entry
    ((name doc needs example)
     (let* ((margin (+ %listing-lead name-width %listing-separation))
            (doc-column (make-string margin #\space))
            (doc-width (and width (max %listing-minimum-doc-width
                                       (- width margin))))
            (doc-lines (listing-doc-lines doc doc-width))
            (fits? (<= (string-length name) name-width))
            (label (if fits?
                       (string-append (bold-output name)
                                      (make-string (- name-width
                                                      (string-length name))
                                                   #\space)
                                      (make-string %listing-separation #\space))
                       (bold-output name)))
            (indented (map (lambda (line)
                             (if (string=? line "")
                                 ""
                                 (string-append doc-column line)))
                           doc-lines))
            (trailing (append
                       (if (null? needs)
                           '()
                           (list (string-append doc-column "needs: "
                                                (string-join needs ", "))))
                       (if (and long? (not (string=? example "")))
                           (list (string-append doc-column "example: " example))
                           '())))
            (head (cond
                    ((null? doc-lines)
                     (list (string-append (make-string %listing-lead #\space)
                                          label)))
                    (fits?
                     (cons (string-append (make-string %listing-lead #\space)
                                          label (car doc-lines))
                           (cdr indented)))
                    (else
                     (cons (string-append (make-string %listing-lead #\space)
                                          label)
                           indented)))))
       (append head trailing)))))

(define* (tasks-table tasks #:key (width #f) (long? #f) (file #f))
  "Return TASKS as the aligned listing `maak --list' prints.

TASKS is the `(NAME . VARIABLE)' alist `resolve-maak-tasks' returns, so the
listing is read from the loaded file: its docstrings, what each task declares
and whether it asked to be left out.  WIDTH is the widest line the table may
produce, and FILE, when given, is named in the heading."
  (let* ((entries (listing-entries tasks))
         (names (map first entries))
         (name-width (if (null? names)
                         0
                         (min %listing-name-width
                              (apply max (map string-length names)))))
         (rows (append-map (lambda (entry)
                             (cons ""
                                   (format-task-entry entry
                                                      #:name-width name-width
                                                      #:width width
                                                      #:long? long?)))
                           entries))
         (heading (if file
                      (format #f "maak ~a — ~a task~a in ~a~%"
                              maak-version
                              (length entries)
                              (if (= 1 (length entries)) "" "s")
                              file)
                      "")))
    (string-append heading
                   (if (null? rows)
                       ""
                       (string-join (map string-trim-right rows) "\n"))
                   "\n")))

(define* (list-tasks #:key (as-is? #f) (style 'table) (width #f) (file #f))
  "List documentation for every maak task in the loaded file.

Tasks are sorted by name unless AS-IS? is #t.

STYLE is how the listing is laid out: `table' aligns every documentation line
on one column and is what `maak --list' prints, `names' prints one task name per
line for a script or a picker, `completion' prints a name, a tab and the first
line of the task's documentation for a shell to put in its menu, `long' is the
table with each task's example under it, and `plain' is the `name: documentation'
block the listing printed before the table, kept for a reader that has the shape
in a script already.
WIDTH, when given, is the widest line the listing may produce, which is what
folds a long docstring.  FILE, when given, is named in the heading.

A task that needs others to have finished first says so under its documentation,
and a task that asked to be left out of the listings with `task-metadata!' is
left out of all of them."
  (let* ((raw-tasks (resolve-maak-tasks))
         (tasks (if as-is? raw-tasks (sort raw-tasks task-name<?))))
    (display
     (case style
       ((names)
        (string-join (map first (listing-entries tasks)) "\n"))
       ((completion)
        (string-join
         (map (match-lambda
                ((name doc _needs _example)
                 (string-append name "\t" (task-summary doc))))
              (listing-entries tasks))
         "\n"))
       ((plain)
        (call-with-output-string
          (lambda (port)
            (for-each (match-lambda
                        ((name doc needs _example)
                         (newline port)
                         (display (string-join
                                   (format-task-doc name doc #:needs needs)
                                   "\n")
                                  port)))
                      (listing-entries tasks)))))
       ((long) (tasks-table tasks #:width width #:file file #:long? #t))
       (else (tasks-table tasks #:width width #:file file))))
    (newline)))

(define (unknown-task-error task)
  "Raise a maak error saying TASK is not runnable, listing the tasks that are."
  (let ((available (available-task-names)))
    (raise-maak-error
     (if (equal? 'default task)
         "Could not find a `default' task in this Maak file."
         (format #f "Unknown task: ~a" task))
     #:hint
     (if (null? available)
         "No runnable tasks are defined. Define a function, and export it if the module declares exports."
         (format #f "Available tasks: ~a" (string-join available ", "))))))

;; ====== The words a task was given ======
;;
;; A run names its tasks and passes the words that follow them on as arguments,
;; so a run that meant to name two tasks and wrote one of them as a word after
;; the other is not an error about tasks at all: the first task is handed the
;; second task's name.  Whether that is what happened is something only the
;; loaded Maak file can answer, so it is asked -- and only when a task has
;; already failed for being handed words it does not take.

(define (arguments-naming-tasks task-args tasks)
  "Return the words of TASK-ARGS that name one of TASKS, in the order given.

TASKS is the alist `resolve-maak-tasks' returns, so this asks the loaded Maak
file rather than a list of names: a word that merely looks like a task name is
not one, and a word that is one is answered for by the file itself."
  (filter (lambda (arg)
            (and (string? arg)
                 (assoc (string->symbol arg) tasks)))
          task-args))

(define (words-are-tasks-hint task named)
  "Return the hint for TASK, handed the task names in NAMED as arguments.

A task handed the name of another task has almost always been given a run that
wanted two tasks and wrote them the way a shell command takes words, without
the `--' that introduces a task list.  The hint therefore spells out the run
that was probably meant, in both of the spellings the command line accepts."
  (let* ((quoted (string-join (map (lambda (name) (format #f "`~a'" name))
                                   named)
                              ", "))
         (names (cons (symbol->string task) named))
         (as-list (string-join names ","))
         (as-words (string-join names " ")))
    (format #f
            "~a ~a a task of this Maak file, so ~a received ~a as an argument.  To run several tasks, name them in one comma separated list (`maak ~a') or one word each after `--' (`maak -- ~a'); a task's arguments are the words that follow its name."
            quoted
            (if (null? (cdr named)) "names" "name")
            task
            (if (null? (cdr named)) "it" "them")
            as-list
            as-words)))

(define (run-task-procedure task proc task-args tasks)
  "Run PROC for TASK with TASK-ARGS, naming any of them that are tasks.

A task handed more arguments than it takes fails with Guile's complaint about
arity, which says nothing about where the words came from and leaves a run that
meant to name two tasks reading like a broken task.  When one of the words is a
task of the same Maak file, the failure is raised again as a maak error whose
hint says how to write the run that was meant.  Everything else -- a task that
fails for its own reasons, a failure with no task names among its arguments --
is passed on exactly as it arrived."
  (catch #t
    (lambda () (apply proc task-args))
    (lambda (key . vals)
      (let ((named (and (eq? key 'wrong-number-of-args)
                        (arguments-naming-tasks task-args tasks))))
        (if (pair? named)
            (raise-maak-error (exception->message key vals)
                              #:hint (words-are-tasks-hint task named))
            (apply throw key vals))))))

(define* (run-tasks tasks
                    #:key (task-args '())
                    (keep-going? #f)
                    (on-failure #f))
  "Run TASKS sequentially, in the order given.

The tasks run in the order `task-order' settles: a task that declares
dependencies with `task-metadata!' runs after them, and a task named twice runs
once.  Every task must name a procedure the loaded Maak file makes visible;
otherwise a maak error lists the tasks that do exist.  TASK-ARGS are passed to
each task.  Returns the names of the tasks that failed, in the order they were
run -- the empty list when everything succeeded.

With KEEP-GOING? a task that fails stops nothing: the tasks after it still run.
ON-FAILURE is then called with the task name and the exception it raised, as
`(ON-FAILURE TASK KEY VALUE ...)', so the caller can report the failure where
it happened and decide what a run full of them means.  Without KEEP-GOING? the
first failure is raised as it always was, backtrace and all."
  (let loop ((remaining (task-order tasks))
             (failed '()))
    (cond
      ((null? remaining) (reverse failed))
      (else
       (let ((task (car remaining)))
         (if (not keep-going?)
             (begin
               (unless (get-module-var task)
                 (unknown-task-error task))
               (run-task task
                         #:task-args task-args)
               (loop (cdr remaining) failed))
             (let ((failure #f))
               (catch #t
                 (lambda ()
                   (unless (get-module-var task)
                     (unknown-task-error task))
                   (run-task task
                             #:task-args task-args))
                 (lambda (key . vals)
                   (set! failure (cons key vals))))
               (if failure
                   (begin
                     (when on-failure
                       ;; The key and its values go on as they arrived, so the
                       ;; callback can tell a maak error from anything else.
                       (apply on-failure task failure))
                     (loop (cdr remaining) (cons task failed)))
                   (loop (cdr remaining) failed)))))))))

(define* (run-task task
                   #:key (task-args '()))
  "Run TASK, a single Maak task, logging its documentation first.

Args:
  task: a symbol naming the task to run.
  task-args: the arguments to pass to the task procedure.

Returns the value of the task procedure.  Raises a maak error when TASK does
not name a runnable task, either because it is missing or because it exists but
is not visible as a task (see the export rules in the Tasks page,
docs/tasks.org)."
  (let* ((proc (get-module-var task))
         (proc-doc (and (maak-proc? proc) (procedure-documentation proc)))
         (valid-tasks (resolve-maak-tasks)))
    (cond
      ;; Ensure the procedure is valid AND exists in the exported tasks list.
      ((and (maak-proc? proc)
            (assoc task valid-tasks))
       (log-separator)
       (log-info "=> Running Maak task: ~a\n" task)
       (when (and (string? proc-doc)
                  (not (string=? proc-doc "")))
         (log-info "  ~a" proc-doc))
       (newline)
       (parameterize ((current-task task))
         (run-task-procedure task proc task-args valid-tasks)))
      (else (unknown-task-error task)))))

;; ====== Several tasks at once ======
;;
;; A run is sequential by default, which keeps the output in order and every
;; failure where it happened.  `run-tasks-parallel' is the opt-in: each task
;; gets a forked worker of its own and writes to a log file, and the parent
;; prints the logs in the order the tasks were named.  Forking rather than
;; threading is what makes the output separable: a worker's Scheme writes and
;; the output of every command it runs share one file, so no two tasks can
;; interleave their lines.

(define (parallel-task-log-path index)
  "Return a log file of this run's own for the task at INDEX."
  (format #f "~a/maak-task-~a-~a.log" (tmp-dir) (getpid) index))

(define (report-parallel-task-failure task key vals)
  "Print the failure of TASK from a forked worker, into that worker's log."
  (let ((error (find-maak-error key vals)))
    (if error
        (begin
          (format (current-error-port)
                  "\nmaak: error (task ~a): ~a\n"
                  task
                  (maak-error-message error))
          (when (maak-error-hint error)
            (format (current-error-port)
                    "        hint: ~a\n"
                    (maak-error-hint error))))
        (format (current-error-port)
                "\nmaak: error (task ~a): ~a\n"
                task
                (exception->message key vals)))))

(define* (fork-task-worker task task-args log-path)
  "Fork a worker that runs TASK, with its output going to LOG-PATH.

Returns the worker's pid in the parent; the child never returns.  Its exit
status is 0 when the task succeeded and 1 when it raised, so the parent can
report the failure next to the output that explains it."
  ;; Flush the parent's buffers first: the child inherits the ports and would
  ;; otherwise write the same text into its log.
  (force-output (current-output-port))
  (force-output (current-error-port))
  (let ((pid (primitive-fork)))
    (if (zero? pid)
        (let ((log (open-file log-path "w")))
          (dup2 (port->fdes log) 1)
          (dup2 (port->fdes log) 2)
          (parameterize ((current-output-port log)
                         (current-error-port log))
            (let ((code (catch #t
                          (lambda ()
                            (run-task task #:task-args task-args)
                            0)
                          (lambda (key . vals)
                            (report-parallel-task-failure task key vals)
                            1))))
              (force-output log)
              (close-port log)
              (primitive-exit code))))
        pid)))

(define (display-task-log path)
  "Print the captured output of a parallel task and remove its log file."
  (when (file-exists? path)
    (let ((text (call-with-input-file path get-string-all)))
      (unless (string=? text "")
        (display text)
        ;; Blocks sit next to each other, so one that does not end in a newline
        ;; gets one rather than joining the next task's first line.
        (unless (char=? (string-ref text (- (string-length text) 1))
                        #\newline)
          (newline)))
      (delete-file path))))

(define* (run-tasks-parallel tasks
                             #:key (task-args '()) (jobs 0))
  "Run TASKS concurrently and print their output in the order they were given.

TASKS is a list of symbols; TASK-ARGS are passed to each, as `run-tasks' does.
JOBS limits how many run at once: a positive number runs that many, and 0 (the
default) starts them all.

Each task runs in a forked worker, so a task sees the Maak file as it was
loaded and cannot change the environment of the tasks beside it.  A worker's
standard output and standard error, including the output of every command it
runs, go to a log of its own; the logs are printed as blocks, in the order
`task-order' settled, as soon as the next task in that order has finished.  That
is what keeps a parallel run readable: no two tasks interleave their lines.

A worker whose task declared dependencies starts only once they have finished,
so a run of `-j' still puts a task after the ones it needs; the tasks beside it
are unaffected, and a failure does not stop the run -- every task that can start
does.  A task named twice is started once, because `task-order' names it once.

Returns the names of the tasks that failed, in the order they were run.  A task
that cannot be found, or a dependency that names none, is an error before any
worker starts, so a mistyped name cannot leave half a run behind."
  (let* ((valid (resolve-maak-tasks))
         (order (task-order tasks #:known valid))
         (pending (let loop ((remaining order) (index 0) (acc '()))
                    (if (null? remaining)
                        (reverse acc)
                        (loop (cdr remaining)
                              (+ index 1)
                              (cons (list index
                                          (car remaining)
                                          (task-depends
                                           (variable-ref
                                            (cdr (assoc (car remaining) valid)))))
                                    acc)))))
         (count (length pending))
         (limit (if (and (exact-integer? jobs) (>= jobs 1))
                    jobs
                    count))
         (paths (make-vector count #f))
         (statuses (make-vector count #f))
         (running '())
         (done '())
         (next 0)
         (failed '())
         (startable? (lambda (entry)
                       ;; An entry is (INDEX TASK DEPENDENCIES); it may start
                       ;; once every task it needs has finished, whatever that
                       ;; task's exit status was.
                       (every (lambda (needed) (memq needed done))
                              (third entry))))
         (start! (lambda ()
                   (let start ()
                     (when (< (length running) limit)
                       (let ((ready (find startable? pending)))
                         (when ready
                           (let* ((index (first ready))
                                  (path (parallel-task-log-path index)))
                             (vector-set! paths index path)
                             (set! pending (delq ready pending))
                             (set! running
                                   (cons (cons (fork-task-worker (second ready)
                                                                 task-args
                                                                 path)
                                               index)
                                         running))
                             (start)))))))))
    (start!)
    (let wait ()
      (when (or (pair? pending) (pair? running))
        (let* ((result (waitpid -1 0))
               (pid (car result))
               (status (cdr result))
               (entry (assoc pid running)))
          (when entry
            (set! running (delete entry running))
            (let ((index (cdr entry)))
              (vector-set! statuses index status)
              ;; A finished task is what lets the ones needing it start.
              (set! done (cons (list-ref order index) done)))))
        ;; Print every block that is next in line and has finished.
        (let flush ()
          (when (and (< next count) (vector-ref statuses next))
            (let ((code (status:exit-val (vector-ref statuses next))))
              (unless (and code (zero? code))
                (set! failed (cons (list-ref order next) failed))))
            (display-task-log (vector-ref paths next))
            (set! next (+ next 1))
            (flush)))
        (start!)
        (wait)))
    (reverse failed)))
