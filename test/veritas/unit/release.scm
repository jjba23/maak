;; maak
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for `(maak release)': the configuration a repository writes, the
;; rewriting of a version into the copies that carry it, the notes a release
;; leaves in its changelogs, and the tasks a Maak file exports.
;;
;; The ritual was copied into every sibling repository's Maak file for as long
;; as it was a block rather than a module, and the copies drifted: one numbered
;; its versions in four parts, one staged its renamed badges before committing
;; and the others did not, one wrote Markdown subheadings where the rest wrote
;; Org ones.  The cases below are what keeps this one implementation from
;; becoming the next copy that disagrees with itself: the shape of a version,
;; the marker a changelog uses, and the staging of a renamed file are asserted
;; here rather than left to whichever repository happens to exercise them.
;;
;; Two rules keep the cases independent, because they share the process the
;; suite runs in:
;;
;; - anything written goes into a scratch directory of the case's own, made
;;   fresh and removed afterwards, never into a fixed path;
;; - a case that needs git gets a checkout made for it, with a name and an
;;   address configured in it, so the changelog entry it signs is the same on
;;   every machine and no case reads the committer the repository happens to
;;   have.
;;
;; Dates are the one value these cases cannot pin: a release stamps today's
;; date into the entry it writes, so the cases that write one assert the shape
;; of the line and the text after it rather than a date run against another
;; clock read.

;;; Code:

(define-module (veritas unit release)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (ice-9 format)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (maak dsl)
  #:use-module (maak shell)
  #:use-module (maak git)
  #:use-module (maak release)
  #:export (spec))

;; ---- A directory, and a checkout, of the case's own ------------------------

(define scratch-count 0)

(define (remove-directory dir)
  "Remove DIR quietly, whatever the cases left in it."
  (parameterize ((quiet? #t))
    (delete-file-recursively dir)))

(define (scratch-directory label)
  "Return an empty directory of this case's own for LABEL.

The name carries the process and a counter of the directories this suite has
asked for, so no two cases -- and no two runs sharing a TMPDIR -- name the same
path.  A path that is there anyway, because an earlier run was killed before it
could clean up, is removed rather than reused."
  (set! scratch-count (+ scratch-count 1))
  (let ((dir (format #f "~a/maak-test-release-~a-~a-~a"
                     (tmp-dir) label (getpid) scratch-count)))
    (when (file-exists? dir)
      (remove-directory dir))
    (mkdir-p dir)
    dir))

(define (in-scratch-directory label thunk)
  "Call THUNK with a fresh directory for LABEL, and remove it afterwards.

THUNK is handed the path and runs with the process working directory inside it.
The directory is removed whether THUNK returned or raised, so nothing this suite
writes outlives the case that wrote it."
  (let ((dir (scratch-directory label)))
    (dynamic-wind
     (lambda () #t)
     (lambda () (with-directory dir (lambda () (thunk dir))))
     (lambda () (remove-directory dir)))))

(define (git-quietly . arguments)
  "Run git with ARGUMENTS and none of the machine's own git configuration.

The global and system configuration are turned off for these calls so a machine
that signs every commit, or names its commits after somebody else, cannot
decide what a case here asserts.  The checkout's own configuration -- the name
and address `in-git-checkout' writes into it -- is still read."
  (run (cons "git" arguments)
       #:env '("GIT_CONFIG_NOSYSTEM=1" "GIT_CONFIG_GLOBAL=/dev/null")))

(define (in-git-checkout label thunk)
  "Call THUNK with a fresh checkout for LABEL holding one commit.

The committer is named here rather than inherited, so a changelog entry these
cases write says the same thing on a machine that has never configured git."
  (in-scratch-directory
   label
   (lambda (dir)
     (git-quietly "init" "--quiet")
     (git-quietly "config" "user.name" "Test")
     (git-quietly "config" "user.email" "test@example.com")
     ;; The checkout signs nothing, so a machine whose git signs every commit
     ;; or tag does not decide whether a case here can make one.
     (git-quietly "config" "commit.gpgsign" "false")
     (git-quietly "config" "tag.gpgSign" "false")
     (write-file "README" "a checkout\n")
     (git-quietly "add" "README")
     (git-quietly "commit" "--quiet" "-m" "init")
     (thunk dir))))

;; ---- Reading a value a case asked for --------------------------------------

(define (output-of thunk)
  "Return what THUNK prints to standard output."
  (let ((out (open-output-string)))
    (parameterize ((current-output-port out) (quiet? #f))
      (thunk))
    (get-output-string out)))

(define (error-of thunk)
  "Return the message of the `&maak-error' THUNK raises, or #f when it raises none."
  (catch #t
    (lambda () (thunk) #f)
    (lambda (key . args)
      (let ((error (find-maak-error key args)))
        (and error (maak-error-message error))))))

(define* (rel-config #:key (package-name "gagn") (version-shape #f)
                     (changelog-file #f) (changelog-level "*")
                     (version-copies '()) (version-paths '())
                     (version-source #f)
                     (version-source-pattern "")
                     (debian-changelog-file #f)
                     (spec-file #f))
  "Return a release configuration for PACKAGE-NAME with the other keywords.

It is what these cases build on: every keyword keeps the configuration's own
default, and VERSION-SHAPE is only passed on when a case names one, so a case
about something else does not pin a default it is not testing."
  (if version-shape
      (release-config #:package-name package-name
                      #:version-shape version-shape
                      #:changelog-file changelog-file
                      #:changelog-level changelog-level
                      #:version-copies version-copies
                      #:version-paths version-paths
                      #:version-source version-source
                      #:version-source-pattern version-source-pattern
                      #:debian-changelog-file debian-changelog-file
                      #:spec-file spec-file)
      (release-config #:package-name package-name
                      #:changelog-file changelog-file
                      #:changelog-level changelog-level
                      #:version-copies version-copies
                      #:version-paths version-paths
                      #:version-source version-source
                      #:version-source-pattern version-source-pattern
                      #:debian-changelog-file debian-changelog-file
                      #:spec-file spec-file)))

;; ====== What a configuration refuses ======

(define refusal-suite
  (suite "What a release configuration refuses"
         #:concurrent? #f
         #:shuffle? #f
         (test "a release with no package name is refused"
               (assert-error (lambda () (release-config))))
         (test "a package name that is not a string is refused"
               (assert-error (lambda () (release-config #:package-name 'gagn))))
         (test "an empty package name is refused"
               (assert-error (lambda () (release-config #:package-name ""))))
         (test "a version source with no pattern to find the version is refused"
               (assert-error (lambda ()
                               (release-config #:package-name "gagn"
                                               #:version-source "Cargo.toml"))))
         (test "a pattern with no version source to read it in is refused"
               (assert-error (lambda ()
                               (release-config
                                #:package-name "gagn"
                                #:version-source-pattern
                                "([0-9]+\\.[0-9]+\\.[0-9]+)"))))
         (test "a version pattern Guile cannot compile is refused"
               (assert-error (lambda ()
                               (release-config #:package-name "gagn"
                                               #:version-source "Cargo.toml"
                                               #:version-source-pattern "([0-9]+"))))
         (test "a copy whose pattern Guile cannot compile is refused"
               (assert-error (lambda ()
                               (rel-config
                                #:version-copies
                                (list (cons "man/gagn.1" "([0-9]+"))))))
         (test "a copy that is not a file and a pattern is refused"
               (assert-error (lambda ()
                               (rel-config #:version-copies (list "man/gagn.1")))))
         (test "a version shape Guile cannot compile is refused"
               (assert-error (lambda ()
                               (release-config #:package-name "gagn"
                                               #:version-shape "([0-9]+"))))
         (test "a gate that is not a list of task names is refused"
               (assert-error (lambda ()
                               (release-config #:package-name "gagn"
                                               #:release-gate "test"))))
         (test "a gate naming something that is not a task is refused"
               (assert-error (lambda ()
                               (release-config #:package-name "gagn"
                                               #:release-gate (list 'test)))))
         (test "a renamed path that is not a directory and prefix is refused"
               (assert-error (lambda ()
                               (rel-config #:version-paths (list "badges")))))
         (test "a refresh command that is not a list of words is refused"
               (assert-error (lambda ()
                               (release-config #:package-name "gagn"
                                               #:version-refresh "cargo update"))))))

(define readback-suite
  (suite "The configuration a repository writes"
         #:concurrent? #f
         #:shuffle? #f
         (test "the name a repository gives is the one it answers with"
               (assert-equal #:expect "gagn"
                             #:got (release-config-package-name
                                    (rel-config #:package-name "gagn"))))
         (test "the gate defaults to the test task"
               (assert-equal #:expect '("test")
                             #:got (release-config-release-gate
                                    (rel-config))))
         (test "a version is three numbers unless the repository says otherwise"
               (assert-equal #:expect "[0-9]+\\.[0-9]+\\.[0-9]+"
                             #:got (release-config-version-shape (rel-config))))
         (test "a repository may number its versions in four parts"
               (assert-equal #:expect "[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+"
                             #:got (release-config-version-shape
                                    (rel-config
                                     #:version-shape
                                     "[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+"))))
         (test "the release is opened on the forge unless a workflow publishes it"
               (assert-equal #:expect '(#f #t)
                             #:got (list (release-config-by-workflow?
                                          (rel-config))
                                         (release-config-by-workflow?
                                          (release-config
                                           #:package-name "gagn"
                                           #:release-by-workflow? #t)))))
         (test "a repository that keeps no version source says so"
               (assert-equal #:expect #f
                             #:got (release-config-version-source (rel-config))))))

;; ====== Writing a version into the words around it ======

(define (heading-of config text)
  "Return the release heading CONFIG's changelog level finds in TEXT, or #f."
  (let ((found (release-changelog-heading config text)))
    (and found (match:substring found 0))))

(define rewrite-suite
  (suite "Writing a version into the words around it"
         #:concurrent? #f
         #:shuffle? #f
         (test "only the version inside the match is replaced"
               (assert-equal
                #:expect "pkgver=1.2.3\n# the 0.0.1 in this comment stays\n"
                #:got (release-rewrite
                       (rel-config)
                       "pkgver=([0-9]+\\.[0-9]+\\.[0-9]+)"
                       "pkgver=1.0.0\n# the 0.0.1 in this comment stays\n"
                       "1.2.3")))
         (test "every copy the pattern matches is replaced"
               (assert-equal
                #:expect "Version: 1.2.3\nVersion: 1.2.3\n"
                #:got (release-rewrite
                       (rel-config)
                       "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)"
                       "Version: 1.0.0\nVersion: 0.9.0\n"
                       "1.2.3")))
         (test "a four-part version is replaced in all four parts"
               (assert-equal
                #:expect "version: 2.0.0.1\n"
                #:got (release-rewrite
                       (rel-config
                        #:version-shape "[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+")
                       "version: ([0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+)"
                       "version: 1.0.0.0\n"
                       "2.0.0.1")))
         (test "text a pattern does not match is left exactly as it was"
               (assert-equal #:expect "no version here\n"
                             #:got (release-rewrite
                                    (rel-config)
                                    "pkgver=([0-9]+\\.[0-9]+\\.[0-9]+)"
                                    "no version here\n"
                                    "1.2.3")))
         (test "a release heading is found at the start of a line"
               (assert-equal
                #:expect "** v1.2.3"
                #:got (heading-of (rel-config #:changelog-level "**")
                                  "* News\n\n** v1.2.3 (2026-01-01)\n\nbody\n")))
         (test "a heading the notes mention in a sentence is not a release heading"
               (assert-equal
                #:expect #f
                #:got (heading-of
                       (rel-config #:changelog-level "**")
                       "* News\n\nSee ** v1.2.3 (2026-01-01) for what changed.\n")))
         (test "a heading of another level is not a release heading"
               (assert-equal
                #:expect #f
                #:got (heading-of (rel-config #:changelog-level "**")
                                  "* v1.2.3 (2026-01-01)\n\nbody\n")))
         (test "a heading without the v is a release heading too"
               (assert-equal
                #:expect "** 1.2.3"
                #:got (heading-of (rel-config #:changelog-level "**")
                                  "** 1.2.3 (2026-01-01)\n")))))

;; ====== The words a release carries ======

(define notes-suite
  (suite "The words a release carries"
         #:concurrent? #f
         #:shuffle? #f
         (test "an Org changelog entry carries the level, the date and the change"
               (assert-equal
                #:expect "** v1.2.3 (2026-01-02)\n\n*** Changed\n\n- a sentence\n\n"
                #:got (release-changelog-entry (rel-config #:changelog-file "NEWS.org"
                                                           #:changelog-level "**")
                                              "1.2.3" "2026-01-02" "a sentence" "v")))
         (test "a Markdown changelog writes its subheading with a hash"
               (assert-equal
                #:expect "## 1.2.3 (2026-01-02)\n\n### Changed\n\n- a sentence\n\n"
                #:got (release-changelog-entry
                       (rel-config #:changelog-file "CHANGELOG.md"
                                   #:changelog-level "##")
                       "1.2.3" "2026-01-02" "a sentence" "")))
         (test "a note that wraps stays under its bullet"
               (assert-equal
                #:expect "** v1.2.3 (2026-01-02)\n\n*** Changed\n\n- first line\n  second line\n\n"
                #:got (release-changelog-entry
                       (rel-config #:changelog-file "NEWS.org"
                                   #:changelog-level "**")
                       "1.2.3" "2026-01-02" "first line\nsecond line" "v")))
         (test "the published body says where the notes were written"
               (assert-contains
                #:expect (release-body (rel-config #:changelog-file "NEWS.org")
                                       "1.2.3" "a sentence")
                #:got "the notes are the changelog's"))
         (test "a repository with no changelog says the tag is the record"
               (assert-contains
                #:expect (release-body (rel-config) "1.2.3" "a sentence")
                #:got "no tracked file carries the version"))
         (test "the published body names the package and the version it releases"
               (assert-contains
                #:expect (release-body (rel-config #:package-name "gagn")
                                       "1.2.3" "a sentence")
                #:got "gagn 1.2.3"))
         (test "notes nobody wrote say the version is what changed"
               (assert-equal #:expect "A version bump; nothing else changed."
                             #:got (release-notes-text #f)))
         (test "a sentence of notes is trimmed and kept"
               (assert-equal #:expect "a sentence"
                             #:got (release-notes-text "  a sentence\n")))
         (test "notes that name a file are read from it"
               (in-scratch-directory
                "notes-file"
                (lambda (dir)
                  (write-file "notes.org" "- fixed the thing\n- and another\n")
                  (assert-equal #:expect "- fixed the thing\n- and another"
                                #:got (release-notes-text "notes.org")))))
         (test "a Debian entry is signed by the committer and names the package"
               (assert-equal
                #:expect (string-append
                         "gagn (1.2.3-1) unstable; urgency=medium\n"
                         "\n  * a sentence\n\n"
                         " -- Test <test@example.com>  Mon, 05 Jan 2026 08:00:00 +0000\n\n")
                #:got (release-debian-entry
                       (rel-config #:package-name "gagn")
                       "gagn (1.0.0-1) unstable; urgency=medium\n\n"
                       "1.2.3" "Test <test@example.com>"
                       "Mon, 05 Jan 2026 08:00:00 +0000" "a sentence")))
         (test "an RPM entry is dated, signed and versioned"
               (assert-equal
                #:expect "\n* Mon Jan 05 2026 Test <test@example.com> - 1.2.3\n- a sentence"
                #:got (release-spec-entry "1.2.3" "Mon Jan 05 2026"
                                          "Test <test@example.com>" "a sentence")))))

;; ====== The copies a release writes ======

(define copy-suite
  (suite "The copies a release writes"
         #:concurrent? #f
         #:shuffle? #f
         (test "a copy that says another version is rewritten and named"
               (in-scratch-directory
                "sync-writes"
                (lambda (dir)
                  (write-file "spec.txt" "Version: 1.0.0\nName: gagn\n")
                  (let ((config (rel-config
                                 #:version-copies
                                 (list (cons "spec.txt"
                                             "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)")))))
                    (assert-equal
                     #:expect (list (list "spec.txt") "Version: 1.2.3\nName: gagn\n")
                     #:got (list (release-sync-copies! config "1.2.3")
                                 (read-file "spec.txt")))))))
         (test "a copy that already says the version is not written again"
               (in-scratch-directory
                "sync-idempotent"
                (lambda (dir)
                  (write-file "spec.txt" "Version: 1.0.0\n")
                  (let ((config (rel-config
                                 #:version-copies
                                 (list (cons "spec.txt"
                                             "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)")))))
                    (release-sync-copies! config "1.2.3")
                    (assert-equal #:expect '()
                                  #:got (release-sync-copies! config "1.2.3"))))))
         (test "a copy that is not in the working tree is left alone"
               (in-scratch-directory
                "sync-missing"
                (lambda (dir)
                  (write-file "spec.txt" "Version: 1.0.0\n")
                  (let ((config (rel-config
                                 #:version-copies
                                 (list (cons "spec.txt"
                                             "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)")
                                       (cons "absent.txt"
                                             "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)")))))
                    (assert-equal #:expect (list "spec.txt")
                                  #:got (release-sync-copies! config "1.2.3"))))))
         (test "a copy that says another version is reported with what it says"
               (in-scratch-directory
                "disagree-version"
                (lambda (dir)
                  (write-file "spec.txt" "Version: 0.9.0\n")
                  (let ((config (rel-config
                                 #:version-copies
                                 (list (cons "spec.txt"
                                             "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)")))))
                    (assert-equal #:expect (list (cons "spec.txt" "0.9.0"))
                                  #:got (release-disagreements config "1.2.3"))))))
         (test "a copy that is absent is reported as not in the tree"
               (in-scratch-directory
                "disagree-missing"
                (lambda (dir)
                  (let ((config (rel-config
                                 #:version-copies
                                 (list (cons "absent.txt"
                                             "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)")))))
                    (assert-equal
                     #:expect (list (cons "absent.txt" "is not in the working tree"))
                     #:got (release-disagreements config "1.2.3"))))))
         (test "a copy whose pattern matches nothing is reported"
               (in-scratch-directory
                "disagree-nomatch"
                (lambda (dir)
                  (write-file "spec.txt" "Name: gagn\n")
                  (let ((config (rel-config
                                 #:version-copies
                                 (list (cons "spec.txt"
                                             "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)")))))
                    (assert-equal
                     #:expect (list (cons "spec.txt"
                                          "has no version this task can find"))
                     #:got (release-disagreements config "1.2.3"))))))
         (test "a copy that says the version is not reported"
               (in-scratch-directory
                "disagree-agree"
                (lambda (dir)
                  (write-file "spec.txt" "Version: 1.2.3\n")
                  (let ((config (rel-config
                                 #:version-copies
                                 (list (cons "spec.txt"
                                             "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)")))))
                    (assert-equal #:expect '()
                                  #:got (release-disagreements config "1.2.3"))))))
         (test "a badge named for another version is stale"
               (in-scratch-directory
                "stale-names"
                (lambda (dir)
                  (write-file "badges/version-1.0.0.svg" "<svg/>")
                  (write-file "badges/other.svg" "<svg/>")
                  (assert-equal
                   #:expect (list "badges/version-1.0.0.svg")
                   #:got (release-stale-names
                          (rel-config #:version-paths
                                      (list (cons "badges" "version-")))
                          "1.2.3")))))
         (test "a badge named for the version is not stale"
               (in-scratch-directory
                "stale-current"
                (lambda (dir)
                  (write-file "badges/version-1.2.3.svg" "<svg/>")
                  (assert-equal
                   #:expect '()
                   #:got (release-stale-names
                          (rel-config #:version-paths
                                      (list (cons "badges" "version-")))
                          "1.2.3")))))
         (test "a repository that keeps no badge directory has none stale"
               (in-scratch-directory
                "stale-absent"
                (lambda (dir)
                  (assert-equal
                   #:expect '()
                   #:got (release-stale-names
                          (rel-config #:version-paths
                                      (list (cons "badges" "version-")))
                          "1.2.3")))))
         (test "a badge numbered in four parts is renamed in all four"
               (in-scratch-directory
                "rename-four-parts"
                (lambda (dir)
                  (write-file "badges/version-1.0.0.0.svg" "<svg/>")
                  (assert-equal
                   #:expect (list (cons "badges/version-1.0.0.0.svg"
                                        "badges/version-1.2.3.4.svg"))
                   #:got (release-rename!
                          (rel-config
                           #:version-shape "[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+"
                           #:version-paths (list (cons "badges" "version-")))
                          "1.2.3.4")))))
         (test "renaming a badge returns the pair and moves the file"
               (in-scratch-directory
                "rename-badge"
                (lambda (dir)
                  (write-file "badges/version-1.0.0.svg" "<svg/>")
                  (let ((renamed (release-rename!
                                  (rel-config #:version-paths
                                              (list (cons "badges" "version-")))
                                  "1.2.3")))
                    (assert-equal
                     #:expect (list (list (cons "badges/version-1.0.0.svg"
                                                "badges/version-1.2.3.svg"))
                                    #t)
                     #:got (list renamed
                                 (file-exists? "badges/version-1.2.3.svg")))))))
         (test "a changelog entry is written above the newest release"
               (in-scratch-directory
                "changelog-write"
                (lambda (dir)
                  (write-file "NEWS.org"
                              (string-append
                               "#+title: News\n\n"
                               "** v1.0.0 (2026-01-01)\n\n*** Changed\n\n- an older thing\n"))
                  (release-changelog!
                   (rel-config #:changelog-file "NEWS.org"
                               #:changelog-level "**")
                   "1.2.3" "a sentence")
                  (assert-equal
                   #:expect (format #f "** v1.2.3 (~a)\n\n*** Changed\n\n- a sentence\n\n"
                                   (string-trim-both (capture "date +%Y-%m-%d")))
                   #:got (substring (read-file "NEWS.org")
                                    (string-length "#+title: News\n\n")
                                    (+ (string-length "#+title: News\n\n")
                                       (string-length
                                        (format #f "** v1.2.3 (~a)\n\n*** Changed\n\n- a sentence\n\n"
                                                (string-trim-both
                                                 (capture "date +%Y-%m-%d"))))))))))
         (test "a release whose entry is already written leaves the notes alone"
               (in-scratch-directory
                "changelog-twice"
                (lambda (dir)
                  (write-file "NEWS.org"
                              "** v1.0.0 (2026-01-01)\n\n*** Changed\n\n- old\n")
                  (let ((config (rel-config #:changelog-file "NEWS.org"
                                            #:changelog-level "**")))
                    (release-changelog! config "1.2.3" "a sentence")
                    (assert-equal #:expect #f
                                  #:got (release-changelog!
                                         config "1.2.3" "a sentence"))))))
         (test "a changelog with no release heading is refused"
               (in-scratch-directory
                "changelog-noheading"
                (lambda (dir)
                  (write-file "NEWS.org" "#+title: News\n\nnothing yet\n")
                  (assert-contains
                   #:expect (error-of (lambda ()
                                        (release-changelog!
                                         (rel-config #:changelog-file "NEWS.org"
                                                     #:changelog-level "**")
                                         "1.2.3" "a sentence")))
                   #:got "no release heading"))))
         (test "a Debian changelog entry goes above the one before it"
               (in-git-checkout
                "debian-write"
                (lambda (dir)
                  (write-file "changelog"
                              "gagn (1.0.0-1) unstable; urgency=medium\n\n  * old\n")
                  (release-debian! (rel-config #:debian-changelog-file "changelog")
                                   "1.2.3" "a sentence")
                  (let ((text (read-file "changelog")))
                    (assert-true
                     (and (string-prefix?
                           "gagn (1.2.3-1) unstable; urgency=medium\n\n  * a sentence\n\n -- "
                           text)
                          (string-suffix?
                           "gagn (1.0.0-1) unstable; urgency=medium\n\n  * old\n"
                           text)))))))
         (test "an RPM changelog entry is written under the header"
               (in-git-checkout
                "spec-write"
                (lambda (dir)
                  (write-file "gagn.spec" "Name: gagn\n\n%changelog\n* old\n")
                  (release-spec! (rel-config #:spec-file "gagn.spec")
                                 "1.2.3" "a sentence")
                  (assert-true
                   (and (string-prefix? "Name: gagn\n\n%changelog\n"
                                        (read-file "gagn.spec"))
                        (string-contains (read-file "gagn.spec")
                                         "Test <test@example.com> - 1.2.3\n- a sentence")
                        #t)))))
         (test "a recipe with no %changelog header is left alone"
               (in-scratch-directory
                "spec-noheader"
                (lambda (dir)
                  (write-file "gagn.spec" "Name: gagn\n")
                  (assert-equal #:expect #f
                                #:got (release-spec!
                                       (rel-config #:spec-file "gagn.spec")
                                       "1.2.3" "a sentence")))))))

;; ====== What a release would run ======
;;
;; The steps after the copies -- the gate, the commit, the tag, the push and the
;; release on the forge -- are commands, so a case asks a dry run what it would
;; have run.  That is how the staging of a renamed badge and the order of the
;; ritual are held in place without a network or a forge: `--dry-run' prints
;; each command as `run' reaches it, in the order the ritual reaches it.

(define (dry-run-output thunk)
  "Return what THUNK prints in dry-run mode, without ANSI escapes."
  (let ((escape (integer->char 27)))
    (let loop ((chars (string->list
                       (parameterize ((dry-run? #t) (quiet? #f))
                         (with-output-to-string thunk))))
               (out '())
               (escaping? #f))
      (cond
       ((null? chars) (list->string (reverse out)))
       ((and escaping? (char=? (car chars) #\m)) (loop (cdr chars) out #f))
       (escaping? (loop (cdr chars) out #t))
       ((char=? (car chars) escape) (loop (cdr chars) out #t))
       (else (loop (cdr chars) (cons (car chars) out) #f))))))

(define (printed-before? text earlier later)
  "Return whether EARLIER and LATER both appear in TEXT, EARLIER first."
  (let ((a (string-contains text earlier))
        (b (string-contains text later)))
    (and a b (< a b) #t)))

(define (printed? text needle)
  "Return whether TEXT holds NEEDLE, as #t or #f."
  (and (string-contains text needle) #t))

(define command-suite
  (suite "What a release would run"
         #:concurrent? #f
         #:shuffle? #f
         (test "the gate runs every task the configuration names"
               (assert-true
                (printed?
                 (dry-run-output
                  (lambda ()
                    (release-gate! (release-config #:package-name "gagn"
                                                   #:release-gate '("check" "test")))))
                 "maak test")))
         (test "the gate runs its tasks in the order they are named"
               (assert-true
                (printed-before?
                 (dry-run-output
                  (lambda ()
                    (release-gate! (release-config #:package-name "gagn"
                                                   #:release-gate '("check" "test")))))
                 "maak check" "maak test")))
         (test "the commit stages the directory the badges live in"
               (in-scratch-directory
                "commit-stages-badges"
                (lambda (dir)
                  (write-file "badges/version-1.0.0.svg" "<svg/>")
                  (assert-true
                   (printed-before?
                    (dry-run-output
                     (lambda ()
                       (release-commit!
                        (rel-config #:version-paths (list (cons "badges" "version-")))
                        "1.2.3" "a sentence")))
                    "add --all badges" "commit --allow-empty")))))
         (test "a repository the tag workflow publishes opens no release on the forge"
               (assert-true
                (printed?
                 (dry-run-output
                  (lambda ()
                    (release-publish! (release-config #:package-name "gagn"
                                                      #:release-by-workflow? #t)
                                      "1.2.3" "a sentence")))
                 "the tag workflow publishes the release")))
         (test "a repository the tag workflow publishes pushes no gh release"
               (assert-equal
                #:expect #f
                #:got (let ((printed (dry-run-output
                                      (lambda ()
                                        (release-publish!
                                         (release-config
                                          #:package-name "gagn"
                                          #:release-by-workflow? #t)
                                         "1.2.3" "a sentence")))))
                        (and (string-contains printed "gh release") #t))))
         (test "a repository published from here opens the release on the forge"
               (assert-true
                (printed?
                 (dry-run-output
                  (lambda ()
                    (release-publish! (release-config #:package-name "gagn")
                                      "1.2.3" "a sentence")))
                 "gh release create v1.2.3 --title 'gagn 1.2.3'")))
         (test "the release body the forge is given carries the notes"
               (assert-true
                (printed?
                 (dry-run-output
                  (lambda ()
                    (release-publish! (release-config #:package-name "gagn")
                                      "1.2.3" "a sentence")))
                 "- a sentence")))))

;; ====== The tasks a Maak file exports ======

(define (checkout-config)
  "Return the configuration of a checkout whose version lives in VERSION."
  (release-config #:package-name "gagn"
                  #:version-source "VERSION"
                  #:version-source-pattern "([0-9]+\\.[0-9]+\\.[0-9]+)"
                  #:version-copies
                  (list (cons "spec.txt"
                              "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)"))))

(define version-suite
  (suite "Where a checkout's version is read"
         #:concurrent? #f
         #:shuffle? #f
         (test "the version is read from the source with the pattern given"
               (in-scratch-directory
                "version-source"
                (lambda (dir)
                  (write-file "Cargo.toml"
                              "[package]\nname = \"gagn\"\nversion = \"0.14.1\"\n")
                  (assert-equal
                   #:expect "0.14.1"
                   #:got (release-version
                          (rel-config
                           #:version-source "Cargo.toml"
                           #:version-source-pattern
                           "\\[package\\][^[]*version = \"([0-9]+\\.[0-9]+\\.[0-9]+)\""))))))
         (test "a repository that keeps no source is released as its newest tag says"
               (in-git-checkout
                "version-from-tag"
                (lambda (dir)
                  (git-quietly "tag" "v2.0.0")
                  (assert-equal #:expect "2.0.0"
                                #:got (release-version (rel-config))))))
         (test "a checkout that names no version says so"
               (in-git-checkout
                "version-nowhere"
                (lambda (dir)
                  (assert-contains
                   #:expect (error-of (lambda () (release-version (rel-config))))
                   #:got "this checkout names no version"))))
         (test "a newest tag that is not a version names none"
               (in-git-checkout
                "version-tag-no-number"
                (lambda (dir)
                  (git-quietly "tag" "latest")
                  (assert-contains
                   #:expect (error-of (lambda () (release-version (rel-config))))
                   #:got "names no version"))))
         (test "a directory that is not a checkout names no version either"
               (in-scratch-directory
                "version-not-a-checkout"
                (lambda (dir)
                  (assert-contains
                   #:expect (error-of (lambda () (release-version (rel-config))))
                   #:got "this checkout names no version"))))))

(define tasks-suite
  (suite "The tasks a Maak file exports"
         #:concurrent? #f
         #:shuffle? #f
         (test "the version task prints the package and the version it read"
               (in-scratch-directory
                "print-version"
                (lambda (dir)
                  (write-file "VERSION" "1.6.11\n")
                  (assert-equal
                   #:expect "gagn 1.6.11"
                   #:got (string-trim-both
                          (output-of (lambda ()
                                       (release-print-version
                                        (checkout-config)))))))))
         (test "the version check refuses a copy that disagrees"
               (in-scratch-directory
                "check-disagrees"
                (lambda (dir)
                  (write-file "VERSION" "1.6.11\n")
                  (write-file "spec.txt" "Version: 1.0.0\n")
                  (assert-contains
                   #:expect (error-of (lambda ()
                                        (release-check-version
                                         (checkout-config))))
                   #:got "disagree"))))
         (test "the version check passes and says the version when all agree"
               (in-scratch-directory
                "check-agrees"
                (lambda (dir)
                  (write-file "VERSION" "1.6.11\n")
                  (write-file "spec.txt" "Version: 1.6.11\n")
                  (assert-contains
                   #:expect (output-of (lambda ()
                                         (release-check-version
                                          (checkout-config))))
                   #:got "Every file that names the version says 1.6.11"))))
         (test "syncing the version writes the copy and no second time"
               (in-scratch-directory
                "sync-version"
                (lambda (dir)
                  (write-file "VERSION" "1.6.11\n")
                  (write-file "spec.txt" "Version: 1.0.0\n")
                  (release-sync-version (checkout-config))
                  (assert-equal
                   #:expect (list "Version: 1.6.11\n"
                                  "Every copy already says 1.6.11.")
                   #:got (list (read-file "spec.txt")
                               (string-trim-both
                                (output-of (lambda ()
                                             (release-sync-version
                                              (checkout-config))))))))))
         (test "a release of a dirty worktree is refused before anything is written"
               (in-git-checkout
                "dirty"
                (lambda (dir)
                  (write-file "VERSION" "1.2.3\n")
                  (assert-contains
                   #:expect (error-of (lambda ()
                                        (release-cut (checkout-config))))
                   #:got "worktree is not clean"))))
         (test "a version that is already a tag is refused rather than retagged"
               (in-git-checkout
                "tagged"
                (lambda (dir)
                  (write-file "VERSION" "1.2.3\n")
                  (write-file "spec.txt" "Version: 1.2.3\n")
                  (git-quietly "add" "VERSION" "spec.txt")
                  (git-quietly "commit" "--quiet" "-m" "release")
                  (git-quietly "tag" "v1.2.3")
                  (assert-contains
                   #:expect (error-of (lambda ()
                                        (release-cut (checkout-config))))
                   #:got "is already a tag"))))
         (test "a version that is already a tag leaves the version source alone"
               (in-git-checkout
                "tagged-source-untouched"
                (lambda (dir)
                  (write-file "VERSION" "1.2.3\n")
                  (write-file "spec.txt" "Version: 1.2.3\n")
                  (git-quietly "add" "VERSION" "spec.txt")
                  (git-quietly "commit" "--quiet" "-m" "release")
                  (git-quietly "tag" "v2.0.0")
                  (let ((message (error-of (lambda ()
                                             (release-cut (checkout-config)
                                                          "2.0.0")))))
                    (assert-equal #:expect (list #t "1.2.3\n")
                                  #:got (list (printed? (or message "") "is already a tag")
                                              (read-file "VERSION")))))))
         (test "a version that is not of the shape is refused"
               (in-git-checkout
                "bad-version"
                (lambda (dir)
                  (write-file "VERSION" "1.2.3\n")
                  (git-quietly "add" "VERSION")
                  (git-quietly "commit" "--quiet" "-m" "version")
                  (assert-contains
                   #:expect (error-of (lambda ()
                                        (release-cut (checkout-config) "next")))
                   #:got "does not look like a version"))))
         (test "a release of another checkout reads that checkout's version"
               (in-git-checkout
                "reads-version"
                (lambda (dir)
                  (write-file "VERSION" "2.0.0\n")
                  (assert-equal #:expect "gagn 2.0.0"
                                #:got (string-trim-both
                                       (output-of (lambda ()
                                                    (release-print-version
                                                     (checkout-config)))))))))
         (test "the release commit carries the badge the release renamed"
               (in-git-checkout
                "commit-badge"
                (lambda (dir)
                  (write-file "badges/version-1.0.0.svg" "<svg/>")
                  (git-quietly "add" "badges")
                  (git-quietly "commit" "--quiet" "-m" "badge")
                  (let ((config (release-config
                                 #:package-name "gagn"
                                 #:version-paths (list (cons "badges" "version-")))))
                    (release-rename! config "1.2.3")
                    (release-commit! config "1.2.3" "a sentence")
                    (assert-equal
                     #:expect (list #t #f)
                     #:got (list (printed?
                                  (git-output (list "show" "--name-only"
                                                    "--format=" "HEAD"))
                                  "badges/version-1.2.3.svg")
                                 (git-dirty?)))))))
         (test "a dry run of the whole ritual prints its steps in order"
               (in-git-checkout
                "dry-run-order"
                (lambda (dir)
                  (write-file "VERSION" "1.2.3\n")
                  (write-file "spec.txt" "Version: 1.0.0\n")
                  (write-file "NEWS.org"
                              "** v1.0.0 (2026-01-01)\n\n*** Changed\n\n- old\n")
                  (git-quietly "add" "VERSION" "spec.txt" "NEWS.org")
                  (git-quietly "commit" "--quiet" "-m" "release")
                  (let ((printed
                         (dry-run-output
                          (lambda ()
                            (release-cut
                             (release-config
                              #:package-name "gagn"
                              #:version-source "VERSION"
                              #:version-source-pattern "([0-9]+\\.[0-9]+\\.[0-9]+)"
                              #:version-copies
                              (list (cons "spec.txt"
                                          "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)"))
                              #:changelog-file "NEWS.org"
                              #:changelog-level "**"
                              #:release-gate '("check")
                              #:release-by-workflow? #t))))))
                    (assert-true
                     (and (printed-before? printed "maak check" "commit --allow-empty")
                          (printed-before? printed "commit --allow-empty" "tag --annotate")
                          (printed-before? printed "tag --annotate" "push origin")
                          #t))))))))

(define (spec)
  (veritas-run #:concurrent? #f
               #:shuffle? #f
               refusal-suite
               readback-suite
               rewrite-suite
               notes-suite
               copy-suite
               command-suite
               version-suite
               tasks-suite))
