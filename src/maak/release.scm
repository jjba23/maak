;; maak
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The release ritual every repository of this family keeps in its Maak file,
;; written once here instead of copied from one file to the next.
;;
;; The version is written by hand once, in the version source.  Every other
;; place that cannot read it carries a copy -- a spec, a recipe, a manual page,
;; a package nix file -- found by a regular expression rather than by a line
;; number, and only the captured span is ever rewritten, so each file keeps its
;; own wording, quoting and alignment.  A pattern that stops matching is
;; reported instead of silently checking nothing.
;;
;; What a repository keeps of that ritual in its own Maak file is the data: the
;; name it goes by, where the version is written, which files carry a copy and
;; what finds it there, which changelogs it keeps and which tasks have to pass
;; before the release commit is made.  That is a `release-config', a record
;; built with the keywords that name the same facts.  Everything else -- the
;; reading, the rewriting, the notes, the gate, the commit, the tag, the push,
;; the release on the forge -- lives here, and the four tasks a repository
;; exports are one call each into it:
;;
;;   (define maak-release
;;     (release-config #:package-name "maak"
;;                     #:version-source "src/maak/version.scm"
;;                     #:version-source-pattern "\"([0-9]+\\.[0-9]+\\.[0-9]+)\""
;;                     #:version-copies '(("man/maak.1" . "([0-9]+\\.[0-9]+\\.[0-9]+)"))
;;                     #:changelog-file "NEWS.org"
;;                     #:changelog-level "**"
;;                     #:release-gate '("test")))
;;
;;   (define (version)
;;     "Print the version this checkout would be released as."
;;     (release-print-version maak-release))
;;
;;   (define (version-check)
;;     "Check that every file that names the version names the same one."
;;     (release-check-version maak-release))
;;
;;   (define (sync-version)
;;     "Write the version source's version into every file that carries a copy."
;;     (release-sync-version maak-release))
;;
;;   (define* (release #:optional version notes)
;;     "Cut a release: the copies, the notes, the gate, the commit, the tag."
;;     (release-cut maak-release version notes))
;;
;; A project keeps a copy of the ritual in its own Maak file when it has to
;; start under a maak too old to carry this module, and then that copy is the
;; one that runs rather than this.  Nothing here reads a library's own version:
;; the version comes from the checkout's version source or from its newest tag,
;; so a release cut under an older maak still writes the checkout's number.
;;
;; The shape of a version is part of the configuration (`#:version-shape'),
;; because one project of the family numbers its releases in four parts.  Every
;; pattern below that names a version is built from it, so a project says once
;; what its versions look like.

;;; Code:

(define-module (maak release)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:use-module ((ice-9 ftw) #:select (scandir))
  #:use-module (maak dsl)
  #:use-module (maak shell)
  #:use-module (maak git)
  #:export (release-config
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
            ;; The version, read and written
            release-version
            release-rewrite
            release-disagreements
            release-stale-names
            release-rename!
            release-sync-copies!
            release-refresh!
            ;; The words a release carries
            release-notes-text
            release-changelog-heading
            release-changelog-entry
            release-changelog!
            release-debian-entry
            release-debian!
            release-spec-entry
            release-spec!
            release-body
            ;; The gate, the commit, the tag, the push, the release
            release-gate!
            release-commit!
            release-tag!
            release-publish!
            ;; The four tasks
            release-print-version
            release-check-version
            release-sync-version
            release-cut))

;; ====== What a repository says about itself ======

;; The regexp a version is made of when the repository names none: three
;; dot-separated numbers, the shape every release of this family has had.
(define default-version-shape
  "[0-9]+\\.[0-9]+\\.[0-9]+")

(define-record-type <release-config>
  (make-release-config package-name
                       version-source
                       version-source-pattern
                       version-copies
                       changelog-file
                       changelog-level
                       debian-changelog-file
                       spec-file
                       release-gate
                       release-by-workflow?
                       version-paths
                       version-refresh
                       version-shape)
  release-config?
  (package-name release-config-package-name)
  (version-source release-config-version-source)
  (version-source-pattern release-config-version-source-pattern)
  (version-copies release-config-version-copies)
  (changelog-file release-config-changelog-file)
  (changelog-level release-config-changelog-level)
  (debian-changelog-file release-config-debian-changelog-file)
  (spec-file release-config-spec-file)
  (release-gate release-config-release-gate)
  (release-by-workflow? release-config-by-workflow?)
  (version-paths release-config-version-paths)
  (version-refresh release-config-version-refresh)
  (version-shape release-config-version-shape))

;; ---- What the configuration refuses ---------------------------------------
;;
;; The checks live in the constructor rather than in the steps that read the
;; fields, so a Maak file is told about a pattern it mistyped while it loads
;; instead of halfway through a release, after the copies have been written.

(define (require-string value what)
  "Return VALUE when it is a non-empty string, else raise naming WHAT."
  (unless (and (string? value) (not (string=? value "")))
    (raise-maak-error
     (format #f "~a must be a non-empty string, got ~s" what value)
     #:hint "Write it as a string, such as \"NEWS.org\" or \"gagn\"."))
  value)

(define (require-pattern value what)
  "Return VALUE when it is a regexp this Guile can compile, else raise naming WHAT."
  (require-string value what)
  (unless (catch #t
            (lambda () (make-regexp value) #t)
            (lambda args #f))
    (raise-maak-error
     (format #f "~a is not a regular expression Guile can compile: ~s" what value)
     #:hint "Write a version pattern such as \"pkgver=([0-9]+\\\\.[0-9]+\\\\.[0-9]+)\"."))
  value)

(define (optional-file value what)
  "Return VALUE when it is #f or a non-empty string, else raise naming WHAT."
  (unless (or (not value) (and (string? value) (not (string=? value ""))))
    (raise-maak-error
     (format #f "~a must be #f or a non-empty string, got ~s" what value)
     #:hint "Name the file, or leave the keyword out for a repository that keeps none."))
  value)

(define (require-string-list value what)
  "Return VALUE when it is a list of strings, else raise naming WHAT."
  (unless (and (list? value) (every string? value))
    (raise-maak-error
     (format #f "~a must be a list of strings, got ~s" what value)
     #:hint "Write it as a list such as '(\"test\" \"check\")."))
  value)

(define (require-pair-list value what)
  "Return VALUE when it is a list of (NAME . TEXT) pairs of strings, else raise.

WHAT names the keyword in the message; TEXT is a regexp in some of these lists
and a literal prefix in another, so the pairs are checked here and the pattern
is compiled by `require-site-list' where a pattern is what it is."
  (unless (and (list? value)
               (every (lambda (entry)
                        (and (pair? entry)
                             (string? (car entry))
                             (string? (cdr entry))))
                      value))
    (raise-maak-error
     (format #f "~a must be a list of (name . text) pairs, got ~s" what value)
     #:hint "Write it as '(('badges' . 'version-')) or '(('man/maak.1' . '([0-9]+\\\\.[0-9]+\\\\.[0-9]+)'))."))
  (for-each (lambda (entry)
              (require-string (car entry) (format #f "the name of an entry of ~a" what)))
            value)
  value)

(define (require-site-list value what)
  "Return VALUE when it is a list of (FILE . PATTERN) pairs, else raise naming WHAT.

A site is a file that carries a copy of the version and the regexp that finds it
there, so both halves are strings and the pattern has to compile."
  (require-pair-list value what)
  (for-each (lambda (site)
              (require-pattern (cdr site)
                               (format #f "the pattern of entry ~s of ~a"
                                       (car site) what)))
            value)
  value)

(define* (release-config #:key
                         (package-name #f)
                         (version-source #f)
                         (version-source-pattern "")
                         (version-copies '())
                         (changelog-file #f)
                         (changelog-level "*")
                         (debian-changelog-file #f)
                         (spec-file #f)
                         (release-gate '("test"))
                         (release-by-workflow? #f)
                         (version-paths '())
                         (version-refresh '())
                         (version-shape default-version-shape))
  "Return the configuration of a release ritual.

PACKAGE-NAME is what the release is called in the commit, the tag's message and
the notes on the forge.

VERSION-SOURCE is the file the version is written by hand in, and
VERSION-SOURCE-PATTERN the regexp whose first group is the version there.  A
repository whose version lives in its tags leaves the source out, and then
`release' moves the version by tagging `release X.Y.Z'.

VERSION-COPIES is the list of files that carry a copy of the version, each with
the pattern that finds it, the first group being the version.  CHANGELOG-FILE,
DEBIAN-CHANGELOG-FILE and SPEC-FILE name the three notes a release can write;
each is #f for a repository that keeps none, and CHANGELOG-LEVEL is the level
its release headings are written at.

RELEASE-GATE is the tasks of the Maak file that have to pass before the release
is committed, RELEASE-BY-WORKFLOW? #t when the tag workflow publishes the
release itself rather than `release-publish!' opening it on the forge.

VERSION-PATHS lists the directories whose file names carry the version (a badge
that shows it), each as a directory and the prefix the name carries, and
`release-rename!' renames them.  VERSION-REFRESH is a command that regenerates a
file that records the version rather than carrying a copy of it, or the empty
list for a repository with no such file.

VERSION-SHAPE is the regexp a version is made of, three dot-separated numbers
unless the repository numbers its releases another way.

@example
(release-config #:package-name \"gagn\"
                #:version-source \"Cargo.toml\"
                #:version-source-pattern
                \"version = \\\"([0-9]+\\\\.[0-9]+\\\\.[0-9]+)\\\"\"
                #:changelog-file \"NEWS.org\"
                #:changelog-level \"**\")
@end example"
  (when (and (not version-source) (not (string=? version-source-pattern "")))
    (raise-maak-error
     "version-source-pattern is given without a version source to read it in"
     #:hint "Name #:version-source FILE, or leave the pattern out."))
  (when (and version-source (string=? version-source-pattern ""))
    (raise-maak-error
     "a version source needs the pattern that finds the version in it"
     #:hint "Write #:version-source-pattern, with the version as the first group."))
  (make-release-config
   (require-string package-name "the release's #:package-name")
   (optional-file version-source "the release's #:version-source")
   (if (string=? version-source-pattern "")
       version-source-pattern
       (require-pattern version-source-pattern
                        "the release's #:version-source-pattern"))
   (require-site-list version-copies "the release's #:version-copies")
   (optional-file changelog-file "the release's #:changelog-file")
   (require-string changelog-level "the release's #:changelog-level")
   (optional-file debian-changelog-file
                  "the release's #:debian-changelog-file")
   (optional-file spec-file "the release's #:spec-file")
   (require-string-list release-gate "the release's #:release-gate")
   (and release-by-workflow? #t)
   (require-pair-list version-paths "the release's #:version-paths")
   (require-string-list version-refresh "the release's #:version-refresh")
   (require-pattern version-shape "the release's #:version-shape")))

;; ====== Reading and writing a version ======

(define (file-text file)
  "Return the whole of FILE, or #f when the working tree does not keep it."
  (and file (file-exists? file) (read-file file)))

(define (captured pattern text)
  "Return the first group PATTERN finds in TEXT, or #f."
  (let ((found (and text
                    (not (string=? pattern ""))
                    (string-match pattern text))))
    (and found (match:substring found 1))))

(define (version-in version-shape)
  "Return the regexp that captures one version of VERSION-SHAPE."
  (~ "(~a)" version-shape))

(define (newest-tag)
  "Return the most recent tag reachable from HEAD, or the empty string.

A directory that is not a checkout has no tag to describe, which is the same
answer as a checkout that has never been tagged: either way there is no version
in the repository for the caller to read."
  (string-trim-both
   (git-output (list "describe" "--tags" "--abbrev=0") #:allow-failure? #t)))

(define (release-version config)
  "Return the version CONFIG's checkout would be released as.

The version source answers, and a repository that keeps none is released as
the newest tag says."
  (or (captured (release-config-version-source-pattern config)
                (file-text (release-config-version-source config)))
      (let ((tag (newest-tag)))
        (if (and tag (not (string=? tag "")))
            (let* ((shape (release-config-version-shape config))
                   (bare (if (string-prefix? "v" tag)
                             (substring tag 1)
                             tag))
                   (found (captured (version-in shape) bare)))
              (or found
                  (task-error "release: the newest tag (~a) names no version"
                              #:args (list tag)
                              #:hint "Name the version source, or tag a version.")))
            (task-error "release: this checkout names no version"
                        #:hint "Write one in the version source, or tag one.")))))

(define (release-rewrite config pattern text version)
  "Return TEXT with the version inside every match of PATTERN replaced by VERSION.

Only the version is replaced: the wording, quoting and alignment around it stay
the file's business."
  (regexp-substitute/global
   #f pattern text 'pre
   (lambda (match)
     (regexp-substitute/global #f (release-config-version-shape config)
                               (match:substring match 0)
                               'pre version 'post))
   'post))

(define (release-disagreements config version)
  "Return the copies that do not say VERSION, as (FILE . WHAT IT SAYS)."
  (let loop ((sites (release-config-version-copies config)) (found '()))
    (if (null? sites)
        (reverse found)
        (let* ((site (car sites))
               (file (car site))
               (text (file-text file))
               (said (captured (cdr site) text)))
          (cond ((not text)
                 (loop (cdr sites)
                       (cons (cons file "is not in the working tree") found)))
                ((not said)
                 (loop (cdr sites)
                       (cons (cons file "has no version this task can find")
                             found)))
                ((string=? said version) (loop (cdr sites) found))
                (else (loop (cdr sites) (cons (cons file said) found))))))))

;; ---- The files whose name carries the version -----------------------------

(define (directory-names dir)
  "Return the names in DIR, without `.` and `..`, or the empty list when absent.

A missing directory is not an error: a project that keeps no badge keeps no
directory either, and a checkout is allowed to be a source tarball."
  (if (file-exists? dir)
      (scandir dir (lambda (name) (not (member name '("." "..")))))
      '()))

(define (named-version config prefix)
  "Return the regexp a name that carries PREFIX and a version matches."
  (~ "^~a~a" (regexp-quote prefix) (version-in (release-config-version-shape config))))

(define (release-rename-in config dir prefix names version)
  "Rename the NAMES under DIR that carry PREFIX and another version."
  (let loop ((names names) (renamed '()))
    (if (null? names)
        renamed
        (let* ((name (car names))
               (found (string-match (named-version config prefix) name)))
          (if (and found (not (string=? (match:substring found 1) version)))
              (let* ((start (match:start found 1))
                     (end (match:end found 1))
                     (target (~ "~a~a~a"
                                (substring name 0 start)
                                version
                                (substring name end))))
                (mv (~ "~a/~a" dir name) (~ "~a/~a" dir target))
                (loop (cdr names)
                      (cons (cons (~ "~a/~a" dir name) (~ "~a/~a" dir target))
                            renamed)))
              (loop (cdr names) renamed))))))

(define (release-rename! config version)
  "Rename every file whose name carries another version, and return the pairs."
  (append-map (lambda (place)
                (release-rename-in config (car place) (cdr place)
                                   (directory-names (car place)) version))
              (release-config-version-paths config)))

(define (release-stale-in config dir prefix names version)
  "Return the NAMES under DIR whose PREFIX is followed by another version."
  (let loop ((names names) (stale '()))
    (if (null? names)
        stale
        (let* ((name (car names))
               (found (string-match (named-version config prefix) name)))
          (if (and found
                   (not (string=? (match:substring found 1) version)))
              (loop (cdr names) (cons (~ "~a/~a" dir name) stale))
              (loop (cdr names) stale))))))

(define (release-stale-names config version)
  "Return the files whose name carries a version other than VERSION."
  (append-map (lambda (place)
                (release-stale-in config (car place) (cdr place)
                                  (directory-names (car place)) version))
              (release-config-version-paths config)))

(define (release-sync-copies! config version)
  "Write VERSION into every copy, and return the files that changed."
  (let loop ((sites (release-config-version-copies config)) (changed '()))
    (if (null? sites)
        (reverse changed)
        (let* ((site (car sites))
               (file (car site))
               (text (file-text file)))
          (if (not text)
              (loop (cdr sites) changed)
              (let ((rewritten (release-rewrite config (cdr site) text version)))
                (if (string=? text rewritten)
                    (loop (cdr sites) changed)
                    (begin
                      (write-file file rewritten)
                      (loop (cdr sites) (cons file changed))))))))))

(define (release-refresh! config)
  "Regenerate the files that record the version rather than carry a copy."
  (let ((command (release-config-version-refresh config)))
    (unless (null? command)
      (run command #:verbose? #t))))

;; ====== The words a release carries ======

(define (release-indent text)
  "Return TEXT as the body of a bullet, its later lines indented."
  (let ((lines (string-split (string-trim-both text) #\newline)))
    (string-join
     (cons (car lines) (map (lambda (line) (~ "  ~a" line)) (cdr lines)))
     "\n")))

(define (release-day)
  "Return today's date as YYYY-MM-DD."
  (string-trim-both (capture "date +%Y-%m-%d")))

(define (release-stamp)
  "Return the date as a Debian changelog spells it."
  (string-trim-both (capture "date -R")))

(define (release-rpm-stamp)
  "Return the date as an RPM changelog spells it, in the C locale.

The recipe's dates are read in the C locale whatever the machine says, so
`rpm -q --changelog' reads the same everywhere."
  (string-trim-both (capture "LC_ALL=C date +'%a %b %d %Y'")))

(define (release-maintainer)
  "Return the name and address a changelog entry is signed with.

A checkout that has configured neither answers with an empty name and address
rather than failing here: `git commit' is what reports a committer git cannot
name, and `--dry-run' has to be able to print the entry it would have written."
  (~ "~a <~a>"
     (string-trim-both (git-output (list "config" "user.name")
                                   #:allow-failure? #t))
     (string-trim-both (git-output (list "config" "user.email")
                                   #:allow-failure? #t))))

(define (release-notes-text notes)
  "Return the release notes NOTES names, read from a file when it names one.

A NOTES that names a file in the tree is read, so a release can take its notes
from a prepared document; anything else is the sentence itself.  Notes nobody
wrote say that what changed was the version."
  (let ((notes (and notes (string-trim-both notes))))
    (cond ((not notes) "A version bump; nothing else changed.")
          ((file-exists? notes) (string-trim-both (read-file notes)))
          (else notes))))

(define (release-changelog-marker config)
  "Return the character a subheading is written with in CONFIG's changelog.

An Org file writes `*** Changed' where a Markdown one writes `### Changed', so
the marker follows the file's name rather than a keyword nobody would remember."
  (let ((file (release-config-changelog-file config)))
    (if (and file (string-suffix? ".md" file)) "#" "*")))

(define (release-changelog-heading config text)
  "Return the match of the first release heading in TEXT, or #f.

A release heading is `** v1.2.3' -- the level the configuration says its
releases are written at, and a version that may carry the `v' the file gives it.
It is found by walking the matches rather than by anchoring with `^', which this
regexp engine reads as the start of the whole string rather than of a line."
  (let ((pattern (~ "~a(v?)(~a)"
                    (regexp-quote (string-append
                                   (release-config-changelog-level config) " "))
                    (release-config-version-shape config))))
    (let loop ((offset 0))
      (let ((found (string-match pattern text offset)))
        (cond ((not found) #f)
              ((or (= (match:start found) 0)
                   (char=? (string-ref text (1- (match:start found))) #\newline))
               found)
              (else (loop (+ 1 (match:start found)))))))))

(define (release-changelog-entry config version date notes prefix)
  "Return the changelog entry for VERSION dated DATE with NOTES.

PREFIX is the `v' the file's existing release headings carry, or the empty
string, so a new entry is written the way the ones above it were."
  (let ((level (release-config-changelog-level config)))
    (~ "~a ~a~a (~a)\n\n~a~a Changed\n\n- ~a\n\n"
       level prefix version date
       level (release-changelog-marker config)
       (release-indent notes))))

(define (release-changelog! config version notes)
  "Write the entry for VERSION into the changelog, where the releases begin.

Returns the file when it changed, and #f when the repository keeps no notes or
the entry was already there."
  (let ((file (release-config-changelog-file config))
        (text (file-text (release-config-changelog-file config))))
    (if (not text)
        #f
        (let* ((level (release-config-changelog-level config))
               (heading (release-changelog-heading config text))
               (prefix (if heading (match:substring heading 1) ""))
               (wanted (~ "~a ~a~a" level prefix version))
               (entry (release-changelog-entry config version (release-day)
                                               notes prefix)))
          (cond
           ((string-contains text wanted) #f)
           ((not heading)
            (task-error "release: ~a has no release heading this task can find"
                        #:args (list file)
                        #:hint (~ "Write one as (~a v0.0.1 (2026-01-01))." level)))
           (else
            (write-file file (~ "~a~a~a"
                                (substring text 0 (match:start heading))
                                entry
                                (substring text (match:start heading))))
            file))))))

(define (release-debian-entry config text version maintainer stamp notes)
  "Return the Debian changelog entry for VERSION, for a changelog holding TEXT.

The package name is the one TEXT's first line names, and the configuration's
when the file names none."
  (~ "~a (~a-1) unstable; urgency=medium\n\n  * ~a\n\n -- ~a  ~a\n\n"
     (or (captured "^(\\S+) \\(" text) (release-config-package-name config))
     version (release-indent notes) maintainer stamp))

(define (release-debian! config version notes)
  "Write the Debian changelog entry for VERSION, signed and dated today."
  (let ((file (release-config-debian-changelog-file config))
        (text (file-text (release-config-debian-changelog-file config))))
    (and text
         (let ((entry (release-debian-entry config text version
                                            (release-maintainer)
                                            (release-stamp)
                                            notes)))
           (write-file file (~ "~a~a" entry text))
           file))))

(define (release-spec-entry version stamp maintainer notes)
  "Return the %changelog entry for VERSION, as an RPM spec spells it."
  (~ "\n* ~a ~a - ~a\n- ~a" stamp maintainer version (release-indent notes)))

(define (release-spec! config version notes)
  "Write the %changelog entry for VERSION into the distribution recipe."
  (let ((file (release-config-spec-file config))
        (text (file-text (release-config-spec-file config))))
    (and text
         (string-contains text "%changelog")
         (let* ((at (+ (string-contains text "%changelog")
                       (string-length "%changelog")))
                (entry (release-spec-entry version (release-rpm-stamp)
                                           (release-maintainer) notes)))
           (write-file file (~ "~a~a~a"
                               (substring text 0 at)
                               entry
                               (substring text at)))
           file))))

(define (release-body config version notes)
  "Return the body the release is published with.

A repository that keeps no notes file has none to point at, so the sentence
says what that checkout does instead of describing one it does not have."
  (~ "## Changed\n\n- ~a\n\n## Notes\n\n~a ~a: ~a\n"
     (release-indent notes)
     (release-config-package-name config)
     version
     (if (release-config-changelog-file config)
         "the notes are the changelog's, and the tag is on the commit that wrote them."
         "no tracked file carries the version, so the tag is the version and this release is its record.")))

;; ====== The gate, the commit, the tag, the push, the release ================

(define (release-gate! config)
  "Run every task the release has to pass, in the order they are named."
  (for-each (lambda (task) (run (list "maak" task) #:verbose? #t))
            (release-config-release-gate config)))

(define (release-commit! config version notes)
  "Commit the release VERSION, and return what was committed.

A repository whose version lives in the tag has nothing to write into the tree,
and the release commit is still the record the tag points at, so it is allowed
to be empty."
  (let ((message (~ "chore: Release v~a\n\nWrite ~a into the files that carry the version, and the notes\nthat say what the release is.\n\n~a"
                    version version notes)))
    ;; `git commit --all' stages tracked changes only, so a version badge that
    ;; the release renamed -- a new file where a tracked one was deleted --
    ;; would be left out of the commit; the directories that hold them are
    ;; named in version-paths, so they are staged on their own.
    (for-each (lambda (place)
                (when (file-exists? (car place))
                  (git (list "add" "--all" (car place)) #:verbose? #t)))
              (release-config-version-paths config))
    (git (list "commit" "--allow-empty" "--all" "-m" message) #:verbose? #t)
    message))

(define (release-tag! config version)
  "Tag the release commit, and return the tag."
  (let ((tag (~ "v~a" version)))
    (if (member tag (git-tags))
        (task-error "release: ~a is already a tag; bump the version first"
                    #:args (list tag)
                    #:hint "Write the next version into the version source.")
        (begin
          (git-tag tag #:message (~ "~a ~a" (release-config-package-name config)
                                    version))
          tag))))

(define (release-publish! config version notes)
  "Push the release, and open it on the forge unless the tag workflow does."
  (let* ((tag (~ "v~a" version))
         (branch (string-trim-both
                  (git-output (list "rev-parse" "--abbrev-ref" "HEAD")))))
    (git (list "push" "origin" branch) #:verbose? #t)
    (git (list "push" "origin" tag) #:verbose? #t)
    (if (release-config-by-workflow? config)
        (log-info "Tagged ~a; the tag workflow publishes the release." tag)
        (begin
          (run (list "gh" "release" "create" tag
                     "--title" (~ "~a ~a" (release-config-package-name config)
                                  version)
                     "--notes" (release-body config version notes))
               #:verbose? #t)
          (log-info "Released ~a ~a." (release-config-package-name config)
                    version)))))

;; ====== The four tasks ======================================================

(define (release-print-version config)
  "Print the version this checkout would be released as.

The body of a repository's `version' task."
  (log-info "~a ~a" (release-config-package-name config)
            (release-version config)))

(define (release-check-version config)
  "Check that every file that names the version names the same one.

This is the reading half of `release-sync-version', and what a pipeline runs: a
copy that drifted is a release that would ship two answers to what it is.  The
body of a repository's `version-check' task."
  (let* ((version (release-version config))
         (copies (release-config-version-copies config))
         (wrong (append (release-disagreements config version)
                        (map (lambda (file)
                               (cons file "is named for another version"))
                             (release-stale-names config version)))))
    (if (null? wrong)
        (log-info "Every file that names the version says ~a~a."
                  version
                  (if (null? copies)
                      ""
                      (~ " (~a file~a)"
                         (length copies)
                         (if (= 1 (length copies)) "" "s"))))
        (begin
          (for-each (lambda (each)
                      (log-error "~a says ~a" (car each) (cdr each)))
                    wrong)
          (task-error "version-check: ~a file(s) disagree with ~a"
                      #:args (list (length wrong) version)
                      #:hint "Run `maak sync-version' to write the copies.")))))

(define (release-sync-version config)
  "Write the version source's version into every file that carries a copy.

The body of a repository's `sync-version' task: the copies are rewritten, the
file that records the version rather than carrying a copy is regenerated, and
the files whose name carries the version are renamed."
  (let* ((version (release-version config))
         (changed (release-sync-copies! config version))
         (renamed (begin (release-refresh! config)
                         (release-rename! config version))))
    (when (null? changed)
      (log-info "Every copy already says ~a." version))
    (for-each (lambda (file) (log-info "Wrote ~a into ~a." version file))
              changed)
    (for-each (lambda (pair)
                (log-info "Renamed ~a to ~a." (car pair) (cdr pair)))
              renamed)))

(define (release-checked-version config version)
  "Return VERSION when it is of the shape CONFIG declares, else raise.

The shape is checked before anything in the tree is touched, so a version that
was mistyped is refused with the tree as it was."
  (unless (string-match (~ "^~a$" (release-config-version-shape config)) version)
    (task-error "release: ~a does not look like a version"
                #:args (list version)
                #:hint "Name one as X.Y.Z."))
  version)

(define (release-write-version! config version)
  "Write VERSION into the version source, and return VERSION.

A repository that keeps no version source -- one whose version lives in its
tags -- writes nothing.  The version is written before the copies are synced, so
the tree says one thing from then on."
  (let ((source (release-config-version-source config)))
    (when source
      (let ((text (file-text source)))
        (unless text
          (task-error "release: no ~a in the working tree" #:args (list source)))
        (write-file source (release-rewrite config
                                            (release-config-version-source-pattern config)
                                            text version)))))
  version)

(define* (release-cut config #:optional version notes)
  "Cut a release: the copies, the notes, the gate, the commit, the tag, the push.

The body of a repository's `release' task.  With VERSION, the version moves to
it first -- written into the version source -- and without one the version
already written is released.  NOTES is what the release says about itself: a
sentence, or the name of a file that holds it.  They go into the changelog, the
Debian changelog, the distribution recipe, and the release on the forge.

The worktree has to be clean before this runs, so that the release commit is
the release and not everything a reader had in progress.  A version whose tag
already exists is refused rather than retagged, and a release whose gate fails
is not committed at all."
  (when (git-dirty?)
    (task-error "release: the worktree is not clean"
                #:hint "Commit or stash what is in progress, then run it again."))
  (let* ((asked? (and version (not (string=? version ""))))
         (version (if asked?
                      (release-checked-version config version)
                      (release-version config)))
         (tag (~ "v~a" version))
         (notes (release-notes-text notes)))
    (when (member tag (git-tags))
      (task-error "release: ~a is already a tag; bump the version first"
                  #:args (list tag)
                  #:hint "Run `maak release X.Y.Z' with the next version."))
    (when asked?
      (release-write-version! config version))
    (log-info "Releasing ~a ~a." (release-config-package-name config) version)
    (release-sync-copies! config version)
    (release-refresh! config)
    (release-rename! config version)
    (release-changelog! config version notes)
    (release-debian! config version notes)
    (release-spec! config version notes)
    (let ((wrong (release-disagreements config version)))
      (unless (null? wrong)
        (for-each (lambda (each)
                    (log-error "~a says ~a" (car each) (cdr each)))
                  wrong)
        (task-error "release: the copies do not agree on ~a"
                    #:args (list version))))
    (release-gate! config)
    (release-commit! config version notes)
    (release-tag! config version)
    (release-publish! config version notes)))
