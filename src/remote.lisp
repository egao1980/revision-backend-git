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
(values stdout exit-code). The one seam for a later streaming runner."
  (multiple-value-bind (out code err)
      (%run-git-program program env directory args :ok ok)
    (%report-progress err progress)
    (values out code)))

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
per ref line (`To …` and `Done` skipped). FROM is \"\" for a deletion, REASON
the text in the last parentheses of the summary (NIL when none)."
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
                    (list status (subseq spec 0 colon) (subseq spec (1+ colon))
                          (if open
                              (subseq summary (1+ open) close)
                              (let ((s (string-trim '(#\Space) summary)))
                                (and (plusp (length s)) s)))))))

(defun %ls-remote (store remote)
  "`git ls-remote -- REMOTE` → EQUAL hash table full ref → id (peeled `^{}`
lines skipped)."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (raw (%lines (%git store (list "ls-remote" "--" remote))) table)
      (let* ((line (%strip-cr raw))
             (tab (position #\Tab line)))
        (when tab
          (let ((ref (subseq line (1+ tab))))
            (unless (uiop:string-suffix-p ref "^{}")
              (setf (gethash ref table) (subseq line 0 tab)))))))))

(defun %refspec-destination (refspec)
  "The destination of REFSPEC as written: leading `+` stripped, then the text
after the last `:` (the whole when there is none)."
  (let* ((spec (string-left-trim "+" refspec))
         (colon (position #\: spec :from-end t)))
    (if colon (subseq spec (1+ colon)) spec)))

(defun %destination-matches-p (written full)
  (or (string= written full)
      (string= full (concatenate 'string "refs/heads/" written))
      (string= full (concatenate 'string "refs/tags/" written))))

(defun %forcible-p (store refspecs rejected)
  "True when every rejected entry's full destination has a refspec in
REFSPECS whose written destination PERMIT-FORCE-P allows."
  (every (lambda (entry)
           (let ((to (third entry)))
             (some (lambda (spec)
                     (let ((dst (%refspec-destination spec)))
                       (and (%destination-matches-p dst to)
                            (rev:permit-force-p store dst))))
                   refspecs)))
         rejected))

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

(defun %push-once (store remote refspecs progress leases)
  "One `git push --porcelain` → list of %PARSE-PUSH-PORCELAIN entries. Exit
0 or 1 (some ref rejected) accepted."
  (%parse-push-porcelain
   (%remote-run (%git-store-program store) (%git-store-env store)
                (%store-directory store)
                (append (list "push" "--porcelain")
                        (%progress-args progress)
                        (mapcar (lambda (lease)
                                  (format nil "--force-with-lease=~a" lease))
                                leases)
                        (list "--" remote)
                        refspecs)
                progress :ok '(0 1))))

(defun %rejected-error (remote entry)
  (error 'push-rejected :remote remote :ref (third entry)
                        :reason (or (fourth entry) "rejected")))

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
destination ref, OLD the id `git ls-remote REMOTE` showed before the push,
NEW the full commit id of the source, NIL for a deletion). REFSPECS: a
non-empty list of git refspec strings (else TYPE-ERROR).

A rejected ref signals PUSH-REJECTED; the remote keeps its id. Restart
REVISION-PROTOCOL:FORCE, present only when (PERMIT-FORCE-P STORE DST) holds
for the destination DST as written in the refspec of every rejected ref,
pushes the rejected refs again with --force-with-lease=REF:ID (ID the one
seen by ls-remote) and returns the list with them :FORCED; a rejection on
that retry signals PUSH-REJECTED again, without a restart. Other failures
signal GIT-COMMAND-ERROR. PROGRESS as in CLONE-REPOSITORY."
  (check-type store git-store)
  (check-type remote string)
  (check-type refspecs (satisfies %nonempty-string-list-p))
  (check-type progress (or null function))
  (let* ((seen (%ls-remote store remote))
         (entries (%push-once store remote refspecs progress nil))
         (rejected (remove :rejected entries :key #'first :test-not #'eq)))
    (flet ((updates (entries)
             (loop for e in entries
                   unless (eq (first e) :rejected)
                     collect (%push-update store seen e))))
      (if (null rejected)
          (updates entries)
          (let ((forcible (%forcible-p store refspecs rejected)))
            (restart-case (error 'push-rejected :remote remote :ref (third (first rejected))
                                                :reason (or (fourth (first rejected)) "rejected"))
              (rev:force ()
                :test (lambda (c) (declare (ignore c)) forcible)
                :report "Push the rejected refs again with --force-with-lease on the ids seen."
                (let* ((again (%push-once
                               store remote
                               (mapcar (lambda (e) (format nil "~a:~a" (second e) (third e)))
                                       rejected)
                               progress
                               (mapcar (lambda (e)
                                         (format nil "~a:~a" (third e)
                                                 (or (gethash (third e) seen) "")))
                                       rejected)))
                       (still (find :rejected again :key #'first)))
                  (when still (%rejected-error remote still))
                  (loop for e in entries
                        if (eq (first e) :rejected)
                          append (updates (remove (third e) again
                                                  :key #'third :test-not #'string=))
                        else
                          collect (%push-update store seen e))))))))))
