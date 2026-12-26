(in-package #:revision-backend-git)

;;; ---------------------------------------------------------------------------
;;; Remotes (#13): CLONE-REPOSITORY, FETCH-REMOTE, PUSH-REMOTE.
;;;
;;; Every command goes through %RUN-GIT-PROGRAM (fixed environment, fixed
;;; options, GIT-COMMAND-ERROR on a bad exit). Status comes from git's
;;; --porcelain flag column. :PROGRESS callbacks are fed from the captured
;;; stderr after git exits (buffered, not live), on the calling thread.
;;; ---------------------------------------------------------------------------

(defstruct (remote-update (:constructor %make-remote-update (ref old new status))
                          (:copier nil))
  "One ref a FETCH-REMOTE or PUSH-REMOTE changed (or, for push, left up to
date). REF: full ref name (the local ref for fetch, the remote's destination
ref for push). OLD: full id before, NIL when the ref did not exist. NEW: full
id after, NIL when deleted. STATUS: :NEW :FAST-FORWARD :FORCED :DELETED or
:UP-TO-DATE."
  (ref "" :type string :read-only t)
  (old nil :type (or null string) :read-only t)
  (new nil :type (or null string) :read-only t)
  (status :new :type (member :new :fast-forward :forced :deleted :up-to-date)
          :read-only t))

(defmethod print-object ((u remote-update) stream)
  (print-unreadable-object (u stream :type t)
    (format stream "~a ~(~a~)" (remote-update-ref u) (remote-update-status u))))

(define-condition push-rejected (rev:revision-error)
  ((remote :initarg :remote :reader push-rejected-remote :initform nil)
   (ref :initarg :ref :reader push-rejected-ref :initform nil)
   (reason :initarg :reason :reader push-rejected-reason :initform nil))
  (:report (lambda (c s)
             (format s "push to ~a rejected ~a (~a)"
                     (push-rejected-remote c) (push-rejected-ref c)
                     (push-rejected-reason c))))
  (:documentation "PUSH-REMOTE: the remote rejected a ref. REMOTE is the remote
as given, REF the full destination ref (the first rejected one), REASON git's
text in parentheses (e.g. \"non-fast-forward\", \"stale info\"). The rejected
refs keep their ids on the remote; refs git accepted in the same push are
updated. A REVISION-PROTOCOL:FORCE restart is offered when the store's
PERMIT-FORCE-P allows every rejected ref's destination as written."))

;;; ---- helpers ---------------------------------------------------------------

(defun %string-list-p (x)
  (and (listp x) (every #'stringp x)))

(defun %nonempty-string-list-p (x)
  (and (consp x) (%string-list-p x)))

(defun %zero-id-p (id)
  (every (lambda (ch) (char= ch #\0)) id))

(defun %id-or-nil (id)
  (unless (or (zerop (length id)) (%zero-id-p id)) id))

(defun %strip-cr (line)
  (string-right-trim '(#\Return) line))

(defun %parse-progress-line (line)
  "Pure: one stderr LINE `[remote: ]Phase: NN% (done/total)[, …]` → (values
phase done total), or NIL when LINE carries no `% (d/t)` counter."
  (let* ((line (string-trim '(#\Space #\Tab) line))
         (line (if (uiop:string-prefix-p "remote: " line) (subseq line 8) line))
         (pct (position #\% line))
         (colon (and pct (position #\: line :end pct :from-end t)))
         (open (and pct (position #\( line :start pct)))
         (slash (and open (position #\/ line :start open)))
         (close (and slash (position #\) line :start slash))))
    (when (and colon close
               (every (lambda (ch) (or (digit-char-p ch) (char= ch #\Space)))
                      (subseq line (1+ colon) pct))
               (every (lambda (ch) (char= ch #\Space)) (subseq line (1+ pct) open)))
      (let ((done (ignore-errors (parse-integer line :start (1+ open) :end slash)))
            (total (ignore-errors (parse-integer line :start (1+ slash) :end close)))
            (phase (string-trim '(#\Space) (subseq line 0 colon))))
        (when (and done total (plusp (length phase)))
          (values phase done total))))))

(defun %report-progress (stderr function)
  "Call FUNCTION (phase done total) for every progress line of STDERR (lines
end at CR or LF)."
  (when function
    (let ((start 0) (n (length stderr)))
      (loop
        (let ((end (or (position-if (lambda (ch) (member ch '(#\Return #\Newline)))
                                    stderr :start start)
                       n)))
          (when (< start end)
            (multiple-value-bind (phase done total)
                (%parse-progress-line (subseq stderr start end))
              (when phase (funcall function phase done total))))
          (when (>= end n) (return))
          (setf start (1+ end)))))))

(defun %progress-args (progress)
  (when progress (list "--progress")))

(defun %remote-run (program env directory args progress &key (ok '(0)))
  "%RUN-GIT-PROGRAM, then PROGRESS (NIL or a function) over its stderr →
(values stdout exit-code stderr). The one seam for a later streaming runner."
  (multiple-value-bind (out code err)
      (%run-git-program program env directory args :ok ok)
    (%report-progress err progress)
    (values out code err)))

(defun %porcelain-status (flag)
  "git's --porcelain flag character → status keyword (:REJECTED for `!`), or
NIL for an unknown flag."
  (case flag
    (#\* :new)
    (#\Space :fast-forward)
    ((#\+ #\t) :forced)
    (#\- :deleted)
    (#\= :up-to-date)
    (#\! :rejected)))

(defun %porcelain-error (line)
  (error 'rev:revision-error
         :message (format nil "unexpected git --porcelain line: ~s" line)))

(defun %parse-fetch-porcelain (stdout)
  "Pure: `git fetch --porcelain` STDOUT → list of REMOTE-UPDATE, refs git
changed only (`=` lines dropped). A rejected (`!`) or malformed line →
REVISION-ERROR."
  (loop for raw in (%lines stdout)
        for line = (%strip-cr raw)
        for status = (and (> (length line) 2) (%porcelain-status (char line 0)))
        for fields = (and status (%split-string (subseq line 2) #\Space))
        unless (zerop (length line))
          do (unless (and status (not (eq status :rejected)) (= 3 (length fields)))
               (%porcelain-error line))
          and unless (eq status :up-to-date)
                collect (destructuring-bind (old new ref) fields
                          (%make-remote-update ref (%id-or-nil old) (%id-or-nil new)
                                               status))))

(defun %parse-push-porcelain (stdout)
  "Pure: `git push --porcelain` STDOUT → list of (status from to reason), one
per ref line (`To …` and `Done` skipped). FROM is \"\" for a deletion (git
prints `(delete)` for a rejected one), REASON the text in the last
parentheses of the summary (NIL when none)."
  (loop for raw in (%lines stdout)
        for line = (%strip-cr raw)
        for tab = (position #\Tab line)
        when tab
          collect (let* ((status (and (= tab 1) (%porcelain-status (char line 0))))
                         (tab2 (position #\Tab line :start (1+ tab)))
                         (spec (subseq line (1+ tab) tab2))
                         (colon (position #\: spec :from-end t))
                         (summary (if tab2 (subseq line (1+ tab2)) ""))
                         (close (position #\) summary :from-end t))
                         (open (and close (position #\( summary :end close :from-end t))))
                    (unless (and status colon) (%porcelain-error line))
                    (list status
                          (let ((from (subseq spec 0 colon)))
                            (if (string= from "(delete)") "" from))
                          (subseq spec (1+ colon))
                          (if open
                              (subseq summary (1+ open) close)
                              (let ((s (string-trim '(#\Space) summary)))
                                (and (plusp (length s)) s)))))))

(defun %ls-remote (store remote url)
  "`git ls-remote -- URL` → EQUAL hash table full ref → id (peeled `^{}` lines
skipped). A failure names REMOTE: URL may hold a password."
  (let ((table (make-hash-table :test 'equal)))
    (multiple-value-bind (out code err)
        (%git store (list "ls-remote" "--" url) :ok '(0 128))
      (unless (eql code 0)
        (error 'git-command-error :command (list "ls-remote" "--" remote)
                                  :exit-code code :stderr err))
      (dolist (raw (%lines out) table)
        (let* ((line (%strip-cr raw))
               (tab (position #\Tab line)))
          (when tab
            (let ((ref (subseq line (1+ tab))))
              (unless (uiop:string-suffix-p ref "^{}")
                (setf (gethash ref table) (subseq line 0 tab))))))))))

(defun %push-urls (store remote)
  "Where a push to REMOTE goes: its push URLs, or (REMOTE) when that is the one
it fetches from, or a URL itself."
  (flet ((urls (&rest options)
           (multiple-value-bind (out code)
               (%git store (append '("remote" "get-url") options (list "--" remote))
                     :ok '(0 2 128))
             (when (eql code 0)
               (remove "" (mapcar #'%strip-cr (%lines out)) :test #'string=)))))
    (let ((push-urls (urls "--push" "--all")))
      (if (or (null push-urls) (equal push-urls (urls)))
          (list remote)
          (remove-duplicates push-urls :test #'string= :from-end t)))))

(defun %pushed-ids (store remote)
  "(values SEEN DIFFERING): the %LS-REMOTE table of the repository a push to
REMOTE goes to (the first of several), and the refs that do not have the same
id in all of them: no one lease holds for these."
  (destructuring-bind (seen &rest others)
      (mapcar (lambda (url) (%ls-remote store remote url)) (%push-urls store remote))
    (let ((differing '()))
      (dolist (other others)
        (flet ((compare (ref id)
                 (declare (ignore id))
                 (unless (equal (gethash ref seen) (gethash ref other))
                   (pushnew ref differing :test #'string=))))
          (maphash #'compare seen)
          (maphash #'compare other)))
      (values seen differing))))

(defun %unforced (refspec)
  "REFSPEC without its leading `+`s: git never forces it on its own."
  (string-left-trim "+" refspec))

(defun %refspec-destination (refspec)
  "The destination of the %UNFORCED REFSPEC as written: the text after the
last `:` (the whole when there is none)."
  (let ((colon (position #\: refspec :from-end t)))
    (if colon (subseq refspec (1+ colon)) refspec)))

(defun %deletion-p (refspec)
  "True when the %UNFORCED REFSPEC deletes its destination (`:DST`; a lone `:`
pushes the matching branches)."
  (and (> (length refspec) 1) (char= (char refspec 0) #\:)))

(defun %seen-ref (seen differing written)
  "The full ref in the %PUSHED-IDS SEEN or DIFFERING that WRITTEN names, or
WRITTEN."
  (or (find-if (lambda (full)
                 (or (nth-value 1 (gethash full seen))
                     (find full differing :test #'string=)))
               (mapcar (lambda (prefix) (concatenate 'string prefix written))
                       '("" "refs/" "refs/tags/" "refs/heads/")))
      written))

(defun %destination-matches-p (written full)
  (or (string= written full)
      (string= full (concatenate 'string "refs/heads/" written))
      (string= full (concatenate 'string "refs/tags/" written))))

(defun %forcible-p (store refspecs rejected)
  "True when PERMIT-FORCE-P allows every rejected entry: asked with the
destination as written in the %UNFORCED REFSPECS, or with the full ref when no
refspec names it (a pattern, `:`, HEAD, a configured mapping)."
  (every (lambda (entry)
           (let* ((to (third entry))
                  (written (remove-if-not (lambda (dst) (%destination-matches-p dst to))
                                          (mapcar #'%refspec-destination refspecs))))
             (some (lambda (dst) (rev:permit-force-p store dst))
                   (or written (list to)))))
         rejected))

(defun %pattern-matches-p (pattern full)
  "PATTERN (a ref name, at most one `*`) names the ref FULL."
  (let ((star (position #\* pattern)))
    (if star
        (and (>= (length full) (1- (length pattern)))
             (uiop:string-prefix-p (subseq pattern 0 star) full)
             (uiop:string-suffix-p full (subseq pattern (1+ star))))
        (%destination-matches-p pattern full))))

(defun %force-asked-p (forced entry)
  "True when one of the %UNFORCED refspecs FORCED (written with `+`) covers the
rejected ENTRY."
  (destructuring-bind (from to) (subseq entry 1 3)
    (some (lambda (spec)
            (or (string= spec ":")
                (%pattern-matches-p (%refspec-destination spec) to)
                (and (not (find #\: spec)) (%pattern-matches-p spec from))))
          forced)))

(defun %push-update (store seen entry)
  "REMOTE-UPDATE for one accepted %PARSE-PUSH-PORCELAIN ENTRY."
  (destructuring-bind (status from to reason) entry
    (declare (ignore reason))
    (%make-remote-update
     to (values (gethash to seen))
     (unless (or (eq status :deleted) (zerop (length from)))
       (or (%rev-parse-verify store (format nil "~a^{commit}" from))
           (%rev-parse-verify store from)))
     status)))

(defun %one-per-ref (entries)
  "ENTRIES with one per destination: git lists a ref once per push URL. A
rejection counts first, `up to date` last."
  (flet ((rank (entry)
           (case (first entry) (:rejected 0) (:up-to-date 2) (t 1))))
    (loop for ref in (remove-duplicates (mapcar #'third entries) :test #'string= :from-end t)
          collect (first (stable-sort (remove ref entries :key #'third :test-not #'string=)
                                      #'< :key #'rank)))))

(defun %push-once (store remote refspecs progress leases &key dry-run)
  "One `git push --porcelain` → list of %PARSE-PUSH-PORCELAIN entries. Exit 1
is accepted when a ref was rejected; without one (a source that matches
nothing, deleting an absent ref) it is a GIT-COMMAND-ERROR."
  (let ((args (append (list "push" "--porcelain")
                      ;; the pre-push hook runs once, for the real push
                      (when dry-run (list "--dry-run" "--no-verify"))
                      (%progress-args progress)
                      (mapcar (lambda (lease)
                                (format nil "--force-with-lease=~a" lease))
                              leases)
                      (list "--" remote)
                      refspecs)))
    (multiple-value-bind (out code err)
        (%remote-run (%git-store-program store) (%git-store-env store)
                     (%store-directory store) args progress :ok '(0 1))
      (let ((entries (%one-per-ref (%parse-push-porcelain out))))
        (unless (or (eql code 0) (find :rejected entries :key #'first))
          (error 'git-command-error :command args :exit-code code :stderr err))
        entries))))

(defun %push-mapping-p (store remote)
  "True when git maps a refspec without `:` through a push refspec configured
for REMOTE (`remote.REMOTE.push`, or the old $GIT_DIR/remotes/REMOTE file). A
`+` there forces."
  (or (eql 0 (nth-value 1 (%git store (list "config" "--get-all"
                                            (format nil "remote.~a.push" remote))
                                :ok '(0 1))))
      (and (notany (lambda (c) (find c "/\\:")) remote)
           (probe-file (merge-pathnames
                        (uiop:parse-native-namestring (concatenate 'string "remotes/" remote))
                        (git-store-common-dir store)))
           t)))

(defun %entry-refspec (entry)
  (format nil "~a:~a" (second entry) (third entry)))

(defun %explicit-refspecs (store remote refspecs)
  "REFSPECS, or, when a configured mapping would apply to one of them, the
`FROM:TO` pairs a dry run resolves them to (NIL: nothing to push)."
  (if (and (notevery (lambda (spec) (find #\: spec)) refspecs)
           (%push-mapping-p store remote))
      (mapcar #'%entry-refspec (%push-once store remote refspecs nil nil :dry-run t))
      refspecs))

(defun %lease (seen ref)
  "The --force-with-lease value for the full REF: the id SEEN, or absent."
  (format nil "~a:~a" ref (or (gethash ref seen) "")))

(defun %rejected-error (remote ref reason)
  (error 'push-rejected :remote remote :ref ref :reason (or reason "rejected")))

;;; ---- public ----------------------------------------------------------------

(defun clone-repository (url path &key bare branch depth (git *git-program*) env
                                       permit-force progress)
  "`git clone [--bare] [--branch BRANCH] [--depth DEPTH] -- URL PATH` → a
GIT-STORE on the new repository (MAKE-GIT-STORE with GIT, ENV and
PERMIT-FORCE). The git version check of MAKE-GIT-STORE runs before the clone
(VC-TOOL-VERSION-ERROR). PATH: a string or pathname naming an absent or empty
directory. A failed clone (a non-empty PATH, no repository at URL, an
unknown BRANCH) signals GIT-COMMAND-ERROR. PROGRESS: NIL or a function
(PHASE DONE TOTAL) called for every progress line git printed (PHASE without
its `remote: ` prefix, DONE and TOTAL integers); git then runs with
--progress. The calls happen after git exits, on the calling thread."
  (check-type url string)
  (check-type path (or string pathname))
  (check-type branch (or null string))
  (check-type depth (or null (integer 1)))
  (check-type git (or string pathname))
  (check-type permit-force (or boolean function))
  (check-type progress (or null function))
  (multiple-value-bind (program env) (%checked-git git env)
    (let ((dir (%directory-designator path)))
      (%remote-run program env nil
                   (append (list "clone")
                           (when bare (list "--bare"))
                           (when branch (list "--branch" branch))
                           (when depth (list "--depth" (princ-to-string depth)))
                           (%progress-args progress)
                           (list "--" url (%native-directory dir)))
                   progress)
      (make-git-store dir :git program :env env :permit-force permit-force))))

(defun fetch-remote (store &key (remote "origin") refspecs prune progress)
  "`git fetch --porcelain [--prune] -- REMOTE REFSPECS…` → fresh list of
REMOTE-UPDATE for the local refs git changed (REF the local ref; NIL when
everything was up to date). REFSPECS: list of git refspec strings, NIL for
the remote's configured ones. PRUNE: also delete remote-tracking refs the
remote no longer has (listed :DELETED). An unknown REMOTE or a failed fetch
signals GIT-COMMAND-ERROR. PROGRESS as in CLONE-REPOSITORY."
  (check-type store git-store)
  (check-type remote string)
  (check-type refspecs (satisfies %string-list-p))
  (check-type progress (or null function))
  (%parse-fetch-porcelain
   (%remote-run (%git-store-program store) (%git-store-env store)
                (%store-directory store)
                (append (list "fetch" "--porcelain")
                        (when prune (list "--prune"))
                        (%progress-args progress)
                        (list "--" remote)
                        refspecs)
                progress)))

(defun push-remote (store &key (remote "origin") refspecs progress)
  "`git push --porcelain -- REMOTE REFSPECS…` → fresh list of REMOTE-UPDATE,
one per ref git reported, up-to-date ones included (REF the remote's full
destination ref, OLD the id `git ls-remote` showed before the push where the
push goes to, the remote's push URL, NEW the full commit id of the source, NIL
for a deletion). REFSPECS: a non-empty list of git refspec strings (else
TYPE-ERROR).

Rewriting or deleting a remote ref needs PERMIT-FORCE-P, asked with the
destination DST as written in the refspec (the full ref when no refspec names
it: a pattern, `:`, HEAD, a configured mapping):

- A rejected ref signals PUSH-REJECTED; the remote keeps its id. Restart
  REVISION-PROTOCOL:FORCE, present only when every rejected ref is permitted,
  pushes the rejected refs again with --force-with-lease=REF:ID (ID the one
  seen by ls-remote) and returns the list with them :FORCED; a rejection on
  that retry signals PUSH-REJECTED again, without a restart.
- `+SRC:DST` is pushed without the `+`. Rejected and permitted, it is forced
  as FORCE does, with no condition; not permitted, it is PUSH-REJECTED. A `+`
  in the remote's configured push refspecs never forces.
- `:DST` not permitted signals PUSH-REJECTED before anything is pushed;
  permitted, it deletes with a lease on the id seen.

A remote with several push URLs gets the push at each; a ref is listed once,
OLD from the first. A ref with different ids there is not forced or deleted,
permitted or not: PUSH-REJECTED without a restart.

Other failures, a refspec that matches nothing included, signal
GIT-COMMAND-ERROR. PROGRESS as in CLONE-REPOSITORY."
  (check-type store git-store)
  (check-type remote string)
  (check-type refspecs (satisfies %nonempty-string-list-p))
  (check-type progress (or null function))
  (let* ((forced (mapcar #'%unforced
                         (remove-if-not (lambda (spec) (uiop:string-prefix-p "+" spec))
                                        refspecs)))
         (specs (mapcar #'%unforced refspecs))
         (written-deleted (mapcar #'%refspec-destination
                                  (remove-if-not #'%deletion-p specs))))
    (multiple-value-bind (seen differing) (%pushed-ids store remote)
      (flet ((differing-p (ref) (find ref differing :test #'string=))
             (lease (ref) (%lease seen ref))
             (refuse-differing (ref)
               (%rejected-error remote ref "the push URLs have different ids for it")))
        (let* ((deleted (mapcar (lambda (dst) (%seen-ref seen differing dst)) written-deleted))
               (pushed (progn
                         (loop for dst in written-deleted
                               for ref in deleted
                               unless (rev:permit-force-p store dst)
                                 do (%rejected-error remote ref "deletion not permitted")
                               when (differing-p ref)
                                 do (refuse-differing ref))
                         (%explicit-refspecs store remote specs)))
               (entries (when pushed
                          (%push-once store remote pushed progress (mapcar #'lease deleted))))
               (rejected (remove :rejected entries :key #'first :test-not #'eq))
               (permitted (and rejected (%forcible-p store specs rejected)))
               (unsettled (find-if #'differing-p rejected :key #'third)))
          (labels ((updates (entries)
                     (loop for e in entries
                           unless (eq (first e) :rejected)
                             collect (%push-update store seen e)))
                   (force ()
                     (let* ((again (%push-once store remote (mapcar #'%entry-refspec rejected)
                                               progress
                                               (mapcar (lambda (e) (lease (third e))) rejected)))
                            (still (find :rejected again :key #'first)))
                       (when still (%rejected-error remote (third still) (fourth still)))
                       (loop for e in entries
                             if (eq (first e) :rejected)
                               append (updates (remove (third e) again
                                                       :key #'third :test-not #'string=))
                             else
                               collect (%push-update store seen e)))))
            (cond ((null rejected) (updates entries))
                  ((and permitted unsettled) (refuse-differing (third unsettled)))
                  ((and permitted (every (lambda (e) (%force-asked-p forced e)) rejected))
                   (force))
                  (t (destructuring-bind (ref reason) (cddr (first rejected))
                       (restart-case (%rejected-error remote ref reason)
                         (rev:force ()
                           :test (lambda (c) (declare (ignore c)) permitted)
                           :report "Push the rejected refs again with --force-with-lease on the ids seen."
                           (force))))))))))))
