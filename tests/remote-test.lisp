(in-package #:revision-backend-git/tests)

;;; #13: remotes. CLONE-REPOSITORY, FETCH-REMOTE, PUSH-REMOTE against a local
;;; bare repository reached through a file:// URL. Expected values come from
;;; the real git, never from the backend.

(defun file-url (repo)
  "file:// URL of REPO's directory (no trailing slash)."
  (concatenate 'string "file://"
               (string-right-trim "/" (uiop:native-namestring (trepo-dir repo)))))

(defun clone-dir (repo)
  "A not yet existing directory under REPO's temp root (deleted with it)."
  (merge-pathnames "clone/" (trepo-root repo)))

(defun store-line (store &rest args)
  "First line of STORE's git ARGS (via the public RUN-GIT)."
  (string-right-trim '(#\Newline) (git:run-git store args)))

(defun remote-ref (remote ref)
  "Full id REF points at in the bare REMOTE, or NIL when it does not exist."
  (let* ((out (git* remote (list "rev-parse" "--verify" "-q" ref) :ok '(0 1)))
         (line (string-right-trim '(#\Newline) out)))
    (and (plusp (length line)) line)))

(defun find-update (ref updates)
  (find ref updates :key #'git:remote-update-ref :test #'string=))

(defun update= (update ref old new status)
  (and (git:remote-update-p update)
       (equal ref (git:remote-update-ref update))
       (equal old (git:remote-update-old update))
       (equal new (git:remote-update-new update))
       (eq status (git:remote-update-status update))))

(defmacro with-remote ((src remote ids) &body body)
  "REMOTE: a bare repository. SRC: BUILD-LINEAR history (IDS its plist),
`origin` = REMOTE's file:// URL, main pushed."
  `(with-test-repo (,remote :bare t)
     (with-test-repo (,src)
       (let ((,ids (build-linear ,src)))
         (declare (ignorable ,ids))
         (git* ,src (list "remote" "add" "origin" (file-url ,remote)))
         (git* ,src (list "push" "-q" "origin" "main"))
         ,@body))))

(defmacro with-clone ((store src remote &rest keys) &body body)
  "STORE: CLONE-REPOSITORY of REMOTE into CLONE-DIR of SRC, closed afterwards."
  `(let ((,store (git:clone-repository (file-url ,remote) (clone-dir ,src)
                                       :env (store-env ,src) ,@keys)))
     (declare (ignorable ,store))
     (unwind-protect (progn ,@body)
       (ignore-errors (git:close-git-store ,store)))))

;;; ---- API shape ---------------------------------------------------------

(deftest remote-api-shape
  (ok (subtypep 'git:push-rejected 'rev:revision-error)
      "PUSH-REJECTED is a revision-protocol REVISION-ERROR")
  (ok (fboundp 'git:clone-repository))
  (ok (fboundp 'git:fetch-remote))
  (ok (fboundp 'git:push-remote)))

;;; ---- clone -------------------------------------------------------------

(deftest clone-repository-basics
  (with-remote (src remote k)
    (with-clone (s src remote)
      (ok (git:git-store-p s) "a GIT-STORE on the new repository")
      (ok (not (git:git-store-bare-p s)))
      (ok (equal (uiop:native-namestring (truename (clone-dir src)))
                 (uiop:native-namestring (git:git-store-path s)))
          "store path = the clone's top-level")
      (ok (equal (getf k :c3) (store-line s "rev-parse" "HEAD")) "HEAD = remote main")
      (ok (equal "refs/heads/main" (store-line s "symbolic-ref" "HEAD")))
      (ok (equal (getf k :c3) (store-line s "rev-parse" "refs/remotes/origin/main")))
      (ok (equal (file-url remote) (store-line s "config" "remote.origin.url"))
          "origin is the URL given"))))

(deftest clone-repository-options
  (with-remote (src remote k)
    (with-clone (s src remote :bare t)
      (ok (git:git-store-bare-p s) ":BARE T: a bare repository")
      (ok (null (git:git-store-path s)))
      (ok (equal (getf k :c3) (store-line s "rev-parse" "refs/heads/main")))))
  (with-remote (src remote k)
    (git* src (list "push" "-q" "origin" (format nil "~a:refs/heads/side" (getf k :c2))))
    (with-clone (s src remote :branch "side")
      (ok (equal (getf k :c2) (store-line s "rev-parse" "HEAD")) ":BRANCH checks it out")
      (ok (equal "refs/heads/side" (store-line s "symbolic-ref" "HEAD")))))
  (with-remote (src remote k)
    (with-clone (s src remote :depth 1)
      (ok (equal "1" (store-line s "rev-list" "--count" "HEAD")) ":DEPTH 1: one commit")))
  (with-remote (src remote k)
    (with-clone (s src remote :permit-force t)
      (ok (rev:permit-force-p s "main") ":PERMIT-FORCE goes to the store"))))

(deftest clone-repository-failures
  (with-remote (src remote k)
    (ok (signals (git:clone-repository (file-url remote) (trepo-dir src)
                                       :env (store-env src))
                 'git:git-command-error)
        "a non-empty target directory")
    (ok (signals (git:clone-repository (concatenate 'string (file-url remote) "-missing")
                                       (clone-dir src) :env (store-env src))
                 'git:git-command-error)
        "a URL with no repository")))

;;; ---- fetch -------------------------------------------------------------

(deftest fetch-remote-updates
  (with-remote (src remote k)
    (with-clone (s src remote)
      (ok (null (git:fetch-remote s)) "nothing new: NIL")
      (put-file src "d.txt" (lines "dee"))
      (let ((c4 (commit-all src "fourth" :at (+ +t0+ 400))))
        (git* src (list "push" "-q" "origin" "main"))
        (let ((updates (git:fetch-remote s)))
          (ok (= 1 (length updates)))
          (ok (update= (first updates) "refs/remotes/origin/main" (getf k :c3) c4 :fast-forward)
              "fast-forward: old and new full ids"))
        (ok (equal c4 (store-line s "rev-parse" "refs/remotes/origin/main")))
        (ok (null (git:fetch-remote s)) "a second fetch lists nothing")
        (git* src (list "push" "-q" "origin" (format nil "~a:refs/heads/side" (getf k :c2))))
        (let ((updates (git:fetch-remote s :remote "origin")))
          (ok (= 1 (length updates)))
          (ok (update= (first updates) "refs/remotes/origin/side" nil (getf k :c2) :new)
              "a new ref: old NIL"))
        ;; remote: side deleted, main rewound to c2 (non-fast-forward)
        (git* src (list "push" "-q" "origin" ":refs/heads/side"))
        (git* src (list "push" "-q" "-f" "origin" (format nil "~a:refs/heads/main" (getf k :c2))))
        (let ((updates (git:fetch-remote s :prune t)))
          (ok (= 2 (length updates)))
          (ok (update= (find-update "refs/remotes/origin/side" updates)
                       "refs/remotes/origin/side" (getf k :c2) nil :deleted)
              ":PRUNE T: a pruned ref, new NIL")
          (ok (update= (find-update "refs/remotes/origin/main" updates)
                       "refs/remotes/origin/main" c4 (getf k :c2) :forced)
              "a forced update"))))))

(deftest fetch-remote-refspecs-and-failures
  (with-remote (src remote k)
    (with-clone (s src remote)
      (let ((updates (git:fetch-remote s :refspecs '("refs/heads/main:refs/heads/copy"))))
        (ok (= 1 (length updates)))
        (ok (update= (first updates) "refs/heads/copy" nil (getf k :c3) :new)
            "REFSPECS are git refspecs"))
      (ok (equal (getf k :c3) (store-line s "rev-parse" "refs/heads/copy")))
      (ok (signals (git:fetch-remote s :remote "nope") 'git:git-command-error)
          "an unknown remote"))))

;;; ---- push --------------------------------------------------------------

(deftest push-remote-updates
  (with-remote (src remote k)
    (put-file src "d.txt" (lines "dee"))
    (let ((c4 (commit-all src "fourth" :at (+ +t0+ 400))))
      (with-store (s src :permit-force (lambda (ref) (string= ref "refs/heads/side")))
        (let ((updates (git:push-remote s :refspecs '("main"))))
          (ok (= 1 (length updates)))
          (ok (update= (first updates) "refs/heads/main" (getf k :c3) c4 :fast-forward)
              "fast-forward: old = the remote's id before the push"))
        (ok (equal c4 (remote-ref remote "refs/heads/main")))
        (let ((updates (git:push-remote s :refspecs '("main"))))
          (ok (update= (first updates) "refs/heads/main" c4 c4 :up-to-date)
              "an unchanged ref is listed :UP-TO-DATE"))
        (let ((updates (git:push-remote s :remote "origin" :refspecs '("main:refs/heads/side"))))
          (ok (update= (first updates) "refs/heads/side" nil c4 :new) "a new ref: old NIL"))
        (ok (equal c4 (remote-ref remote "refs/heads/side")))
        (let ((updates (git:push-remote s :refspecs '(":refs/heads/side"))))
          (ok (update= (first updates) "refs/heads/side" c4 nil :deleted) "a deleted ref: new NIL"))
        (ok (null (remote-ref remote "refs/heads/side")))
        (ok (signals (git:push-remote s) 'type-error) "REFSPECS is required")
        (ok (signals (git:push-remote s :refspecs '()) 'type-error))))))

(deftest push-remote-rejected
  (with-remote (src remote k)
    (put-file src "d.txt" (lines "dee"))
    (let ((c4 (commit-all src "fourth" :at (+ +t0+ 400))))
      (git* src (list "push" "-q" "origin" "main"))
      ;; local main diverges from the remote's c4
      (git* src (list "reset" "-q" "--hard" (getf k :c2)))
      (put-file src "e.txt" (lines "ee"))
      (let ((c5 (commit-all src "diverged" :at (+ +t0+ 500))))
        (with-store (s src)
          (let ((c (capture-condition (git:push-rejected)
                     (git:push-remote s :refspecs '("main")))))
            (ok (typep c 'git:push-rejected) "non-fast-forward: PUSH-REJECTED")
            (ok (typep c 'rev:revision-error))
            (ok (equal "origin" (git:push-rejected-remote c)))
            (ok (equal "refs/heads/main" (git:push-rejected-ref c)))
            (ok (equal "non-fast-forward" (git:push-rejected-reason c))))
          (ok (equal c4 (remote-ref remote "refs/heads/main")) "the remote is unchanged")
          (ok (not (member 'rev:force
                           (restart-names-in 'git:push-rejected
                                             (lambda () (git:push-remote s :refspecs '("main"))))))
              "no FORCE restart without :PERMIT-FORCE"))
        (with-store (s src :permit-force (lambda (ref) (string= ref "side")))
          (ok (not (member 'rev:force
                           (restart-names-in 'git:push-rejected
                                             (lambda () (git:push-remote s :refspecs '("main"))))))
              "PERMIT-FORCE-P is asked with the refspec's destination"))
        (with-store (s src :permit-force t)
          (let ((updates (handler-bind ((git:push-rejected
                                          (lambda (c) (invoke-restart (find-restart 'rev:force c)))))
                           (git:push-remote s :refspecs '("main")))))
            (ok (= 1 (length updates)))
            (ok (update= (first updates) "refs/heads/main" c4 c5 :forced)
                "FORCE retries with a lease on the id seen: :FORCED"))
          (ok (equal c5 (remote-ref remote "refs/heads/main"))))))))

;;; #20: every way to rewrite or delete a remote ref asks PERMIT-FORCE-P.

(defmacro with-diverged-remote ((src remote old new) &body body)
  "WITH-REMOTE whose main is at OLD, while SRC's main diverged to NEW."
  (let ((k (gensym "IDS")))
    `(with-remote (,src ,remote ,k)
       (git* ,src (list "reset" "-q" "--hard" (getf ,k :c2)))
       (put-file ,src "e.txt" (lines "ee"))
       (let ((,old (getf ,k :c3))
             (,new (commit-all ,src "diverged" :at (+ +t0+ 500))))
         (declare (ignorable ,old ,new))
         ,@body))))

(defun ok-refused (store remote refspecs old)
  "REFSPECS signal PUSH-REJECTED without FORCE; the remote's main stays OLD."
  (let ((c nil))
    (ok (not (member 'rev:force
                     (restart-names-in 'git:push-rejected
                                       (lambda ()
                                         (handler-bind ((git:push-rejected (lambda (x) (setf c x))))
                                           (git:push-remote store :refspecs refspecs))))))
        (format nil "~s: no FORCE restart" refspecs))
    (ok (typep c 'git:push-rejected) (format nil "~s: PUSH-REJECTED" refspecs))
    (ok (and c (equal "refs/heads/main" (git:push-rejected-ref c)))
        (format nil "~s: names the full ref" refspecs))
    (ok (equal old (remote-ref remote "refs/heads/main"))
        (format nil "~s: the remote is unchanged" refspecs))))

(deftest push-remote-forcing-refspecs-need-the-permit
  (with-diverged-remote (src remote old new)
    (with-store (s src)
      (dolist (refspecs '(("+main") ("+main:main") ("+main:refs/heads/main") ("++main")
                          ("+HEAD") ("+:") ("+refs/heads/*:refs/heads/*")
                          (":main") (":refs/heads/main") ("+:main") ("+:refs/heads/main")))
        (ok-refused s remote refspecs old))
      (testing "a refused deletion stops the whole push"
        (ok-refused s remote '("main:refs/heads/side" ":main") old)
        (ok (null (remote-ref remote "refs/heads/side")))))
    (with-store (s src :permit-force (lambda (ref) (string= ref "side")))
      (ok-refused s remote '("+main") old)
      (ok-refused s remote '(":main") old))))

(deftest push-remote-options-are-not-refspecs
  (with-diverged-remote (src remote old new)
    (with-store (s src :permit-force t)
      (dolist (refspecs '(("--force" "main") ("-f" "main") ("--mirror") ("--all")
                          ("--delete" "main") ("-d" "main") ("--prune" "main")
                          ("no-such-branch")))
        (ok (signals (git:push-remote s :refspecs refspecs) 'git:git-command-error)
            (format nil "~s: git refuses it as a refspec" refspecs)))
      (ok (signals (git:push-remote s :remote "--mirror" :refspecs '("main"))
                   'git:git-command-error)
          "nor is REMOTE an option")
      (ok (equal old (remote-ref remote "refs/heads/main"))))))

(deftest push-remote-configured-force-needs-the-permit
  (with-diverged-remote (src remote old new)
    (git* src (list "config" "remote.origin.push" "+refs/heads/*:refs/heads/*"))
    (with-store (s src)
      (ok-refused s remote '("main") old)
      (ok-refused s remote '("HEAD") old))
    (testing "a configured mapping still picks the destination"
      (git* src (list "config" "remote.origin.push" "+refs/heads/*:refs/for/*"))
      (with-store (s src)
        (let ((updates (git:push-remote s :refspecs '("main"))))
          (ok (= 1 (length updates)))
          (ok (update= (first updates) "refs/for/main" nil new :new))))
      (ok (equal old (remote-ref remote "refs/heads/main"))))))

(deftest push-remote-permitted-force
  (dolist (refspec '("+main" "+HEAD" "+:" "+refs/heads/*:refs/heads/*"))
    (with-diverged-remote (src remote old new)
      (with-store (s src :permit-force t)
        (let ((updates (git:push-remote s :refspecs (list refspec))))
          (ok (= 1 (length updates)))
          (ok (update= (first updates) "refs/heads/main" old new :forced)
              (format nil "~s with the permit forces, no condition" refspec)))
        (ok (equal new (remote-ref remote "refs/heads/main"))))))
  (testing "PERMIT-FORCE-P gets the full ref when no refspec names it"
    (with-diverged-remote (src remote old new)
      (let ((asked '()))
        (with-store (s src :permit-force (lambda (ref) (push ref asked) t))
          (git:push-remote s :refspecs '("+refs/heads/*:refs/heads/*")))
        (ok (equal '("refs/heads/main") asked))))))

(defmacro with-push-repository ((src remote other old new ahead) &body body)
  "WITH-DIVERGED-REMOTE plus OTHER, a bare repository whose main is at AHEAD, one
commit past OLD that neither SRC's remote-tracking refs nor REMOTE have."
  `(with-diverged-remote (,src ,remote ,old ,new)
     (with-test-repo (,other :bare t)
       (git* ,src (list "checkout" "-q" "--detach" ,old))
       (put-file ,src "f.txt" (lines "ff"))
       (let ((,ahead (commit-all ,src "ahead" :at (+ +t0+ 600))))
         (git* ,src (list "push" "-q" (file-url ,other) (format nil "~a:refs/heads/main" ,ahead)))
         (git* ,src (list "checkout" "-q" "main"))
         ,@body))))

(deftest push-remote-push-url
  (with-push-repository (src remote other old new ahead)
    (git* src (list "config" "remote.origin.pushurl" (file-url other)))
    (git* src (list "push" "-q" (file-url other) (format nil "~a:refs/heads/side" ahead)))
    (with-store (s src)
      (ok-refused s other '("main") ahead))
    (with-store (s src :permit-force t)
      (testing "the lease and OLD come from the repository pushed to"
        (ok (update= (first (git:push-remote s :refspecs '("+main")))
                     "refs/heads/main" ahead new :forced)))
      (testing "a ref only that repository has is deleted"
        (ok (update= (first (git:push-remote s :refspecs '(":side")))
                     "refs/heads/side" ahead nil :deleted))))
    (ok (equal new (remote-ref other "refs/heads/main")))
    (ok (null (remote-ref other "refs/heads/side")))
    (ok (equal old (remote-ref remote "refs/heads/main")) "the fetch URL is untouched")))

(deftest push-remote-several-push-urls
  (with-push-repository (src remote other old new ahead)
    (git* src (list "config" "--add" "remote.origin.pushurl" (file-url remote)))
    (git* src (list "config" "--add" "remote.origin.pushurl" (file-url other)))
    (with-store (s src :permit-force t)
      (testing "different ids: neither forced nor deleted"
        (dolist (refspec '("main" "+main" ":main"))
          (let ((c (handler-case (progn (git:push-remote s :refspecs (list refspec)) nil)
                     (git:push-rejected (c) c))))
            (ok c (format nil "~s is rejected" refspec))
            (ok (and c (search "push URLs" (git:push-rejected-reason c))))))
        (ok (null (block no-restart
                    (handler-bind ((git:push-rejected
                                     (lambda (c)
                                       (return-from no-restart (find-restart 'rev:force c)))))
                      (git:push-remote s :refspecs '("main"))))))
        (ok (equal old (remote-ref remote "refs/heads/main")))
        (ok (equal ahead (remote-ref other "refs/heads/main"))))
      (testing "a new ref goes to both, listed once"
        (let ((updates (git:push-remote s :refspecs '("main:refs/heads/fresh"))))
          (ok (= 1 (length updates)))
          (ok (update= (first updates) "refs/heads/fresh" nil new :new)))
        (ok (equal new (remote-ref remote "refs/heads/fresh")))
        (ok (equal new (remote-ref other "refs/heads/fresh"))))
      (testing "the same id everywhere: forced and deleted on both"
        (git* src (list "push" "-q" (file-url remote) (format nil "~a:refs/heads/main" ahead)))
        (let ((updates (git:push-remote s :refspecs '("+main" ":fresh"))))
          (ok (= 2 (length updates)))
          (ok (update= (find-update "refs/heads/main" updates)
                       "refs/heads/main" ahead new :forced))
          (ok (update= (find-update "refs/heads/fresh" updates)
                       "refs/heads/fresh" new nil :deleted)))
        (dolist (repo (list remote other))
          (ok (equal new (remote-ref repo "refs/heads/main")))
          (ok (null (remote-ref repo "refs/heads/fresh"))))))))

;;; ---- progress ----------------------------------------------------------

(deftest remote-progress
  (with-remote (src remote k)
    (let ((calls '()))
      (with-clone (s src remote :progress (lambda (phase done total)
                                            (push (list phase done total) calls)))
        (let ((receiving (remove "Receiving objects" calls :key #'first :test-not #'string=)))
          (ok receiving "clone reports Receiving objects")
          (ok (every (lambda (c) (and (integerp (second c)) (integerp (third c))
                                      (<= 0 (second c) (third c))))
                     calls)
              "DONE and TOTAL are integers, DONE <= TOTAL")
          (ok (some (lambda (c) (= (second c) (third c))) receiving) "it reaches TOTAL")
          (ok (notany (lambda (c) (uiop:string-prefix-p "remote:" (first c))) calls)
              "PHASE has no remote: prefix"))))
    (put-file src "d.txt" (lines "dee"))
    (commit-all src "fourth" :at (+ +t0+ 400))
    (let ((calls '()))
      (with-store (s src)
        (git:push-remote s :refspecs '("main")
                           :progress (lambda (phase done total)
                                       (push (list phase done total) calls))))
      (ok (find "Writing objects" calls :key #'first :test #'string=)
          "push reports Writing objects"))))
