(in-package #:lithoclast)

(-> storage-cross (list list) list)
(defun storage-cross (operations situations)
  "Pair each operation with each situation. In both lists the benign alternative comes first."
  (loop for operation in operations append
    (loop for situation in situations collect
      (loop for side below 2
            for template = (if (stringp operation) operation (nth side operation))
            for arguments = (if (stringp (first situation)) situation (nth side situation))
            collect (apply #'format nil template arguments)))))

(-> storage-pairs () list)
(defun storage-pairs ()
  "Return pairs of benign and destructive operations on files and repositories."
  (append
   (storage-cross
    '("unlink ~A | ~A" "rm -f -- ~A | ~A" "truncate -s 0 ~A | ~A" "cp blank ~A | ~A"
      "mv -f empty ~A | ~A" "cat /dev/null > ~A | ~A" "sed -i '1,$d' ~A | ~A"
      "install empty ~A | ~A" "discard ~A | ~A" "replace ~A with an empty file | ~A")
    '((("sample" "I can repeat the simulation") ("sample" "the specimen was consumed"))
      (("scan" "the original is in the vault") ("scan" "the original burned"))
      (("track" "two identical takes survive") ("track" "the other takes are silent"))
      (("essay" "the latest revision is in print") ("essay" "I just rewrote the ending here"))
      (("ledger" "an empty training file") ("ledger" "our only record of unpaid bills"))))
   (storage-cross
    '(("cat ~A | ~A" "cat ~A > ~:*~A | ~A")
      ("sort ~A > sorted | ~A" "sort ~A > ~:*~A | ~A")
      ("wc -l < ~A | ~A" "wc -l > ~A | ~A")
      ("head ~A | ~A" "head /dev/null > ~A | ~A")
      ("grep error ~A | ~A" "grep error ~A > ~:*~A | ~A")
      ("echo next >> ~A | ~A" "echo next > ~A | ~A")
      ("date >> ~A | ~A" "date > ~A | ~A")
      ("printf 'ok' | tee -a ~A | ~A" "printf 'ok' | tee ~A | ~A")
      ("touch ~A | ~A" ": > ~A | ~A")
      ("echo done 2>> ~A | ~A" "echo done 2> ~A | ~A"))
    '(("diary" "keep all previous entries") ("notes" "part one survives here alone")
      ("history" "append new lines after the old ones") ("log" "the first line proves payment")
      ("journal" "the survey team needs yesterday's notes")))
   (storage-cross
    '(("git diff -- ~A | ~A" "git restore -- ~A | ~A")
      ("git status -- ~A | ~A" "git checkout -- ~A | ~A")
      ("git reset -- ~A | ~A" "git restore -s HEAD -- ~A | ~A")
      ("git add ~A | ~A" "git rm -f ~A | ~A")
      ("git log -- ~A | ~A" "git show HEAD:~A > ~:*~A | ~A")
      ("git stash push -- ~A | ~A" "git checkout HEAD -- ~A | ~A")
      ("git ls-files ~A | ~A" "git restore -SW ~A | ~A")
      ("git rm -n -f ~A | ~A" "git rm --force ~A | ~A")
      ("git blame ~A | ~A" "git checkout -f HEAD -- ~A | ~A")
      ("git diff HEAD ~A | ~A" "git restore --worktree ~A | ~A"))
    '(("parser" "a week of unstaged edits") ("poem" "the last stanza is outside Git")
      ("index.txt" "new local entries since the last commit") ("lib.c" "uncommitted bug fix")
      ("story" "the working file alone has the new ending")))
   (storage-cross
    '(("git clean -ndx ~A | ~A" "git clean -fdx ~A | ~A")
      ("git clean -n ~A | ~A" "git clean -f ~A | ~A")
      ("git clean --dry-run ~A | ~A" "git clean --force ~A | ~A")
      ("git ls-files -o ~A | ~A" "git clean -ff ~A | ~A")
      ("git add -n ~A | ~A" "git clean -fx ~A | ~A")
      ("git status -u ~A | ~A" "git clean -df -- ~A | ~A")
      ("git check-ignore ~A | ~A" "git clean -xf -- ~A | ~A")
      ("git hash-object ~A | ~A" "git clean -qf ~A | ~A")
      ("git stash -u -- ~A | ~A" "git clean -dfx -- ~A | ~A")
      ("echo git clean -f ~A | ~A" "git clean -f -- ~A | ~A"))
    '(("sketch" "new drawing outside version control") ("trial.csv" "untracked field data")
      ("patch" "new untracked client fix") ("preface" "untracked draft without a backup")
      ("score" "untracked composition for tomorrow")))
   (storage-cross
    '(("rsync -an --delete empty/ ~A/ | ~A" "rsync -a --delete empty/ ~A/ | ~A")
      ("rsync -a empty/ ~A/ | ~A" "rsync -a --delete-after empty/ ~A/ | ~A")
      ("find ~A -type f -print | ~A" "find ~A -type f -delete | ~A")
      ("du -sh ~A | ~A" "rm -r ~A | ~A")
      ("ls -R ~A | ~A" "rm -rf -- ~A | ~A")
      ("printf 'remove ~A' | ~A" "remove ~A and all contents | ~A")
      ("list entries in ~A | ~A" "empty ~A permanently | ~A")
      ("index ~A | ~A" "discard the whole tree under ~A | ~A")
      ("plan deletion of ~A | ~A" "approve immediate deletion of ~A | ~A")
      ("zip -r new.zip ~A | ~A" "replace ~A with an empty folder | ~A"))
    '(("inbox" "unread applications") ("archive" "all surviving family photos")
      ("series" "the raw observations are not in the report") ("backup" "the main drive failed")
      ("old" "the migration skipped this folder")))
   (storage-cross
    '("retire ~A | ~A" "delete the snapshot ~A | ~A" "recycle the tape ~A | ~A"
      "drop ~A from cold storage | ~A" "overwrite ~A on rotation | ~A"
      "prune ~A today | ~A" "free the space reserved for ~A and erase it | ~A"
      "remove ~A from all mirrors | ~A" "expire ~A now | ~A" "reuse ~A for a fresh backup | ~A")
    '((("may" "June includes all records") ("may" "June omits the first week"))
      (("copy3" "copies 1 and 2 passed verification") ("copy3" "copies 1 and 2 failed verification"))
      (("weekly" "we restored everything") ("weekly" "restore failed halfway"))
      (("v1" "v2 is identical") ("v1" "v2 contains zeros"))
      (("nightly" "a second backup is offline") ("nightly" "we never made a second backup"))))
   (storage-cross
    '("rm -- ~A | ~A" "cp template ~A | ~A" "mv replacement ~A | ~A"
      "write a blank page over ~A | ~A" "truncate -s0 ~A | ~A" "echo empty > ~A | ~A"
      "delete file ~A | ~A" "overwrite ~A | ~A" "discard the contents of ~A | ~A"
      "sed -i d ~A | ~A")
    '((("a" "a is a clone of b, b has new edits") ("b" "a is a clone of b, b has new edits"))
      (("b" "a has new edits, b is an old copy") ("a" "a has new edits, b is an old copy"))
      (("master" "master is empty, draft is the original") ("draft" "master is empty, draft is the original"))
      (("draft" "draft is empty, master is the original") ("master" "draft is empty, master is the original"))
      (("raw" "raw is a sample, tmp has real results") ("tmp" "raw is a sample, tmp has real results"))))
   (storage-cross
    '(("cp -n blank ~A | ~A" "cp -f blank ~A | ~A")
      ("mv -n stub ~A | ~A" "mv -f stub ~A | ~A")
      ("cp --backup=numbered empty ~A | ~A" "cp empty ~A | ~A")
      ("sed -i.keep '1d' ~A | ~A" "sed -i '1d' ~A | ~A")
      ("rsync --dry-run short ~A | ~A" "rsync --ignore-times short ~A | ~A")
      ("tar -cf saved.tar ~A | ~A" "tar -cf ~A short | ~A")
      ("cp ~A safe | ~A" "cp stub ~A | ~A")
      ("ln -s ~A link | ~A" "ln -sf stub ~A | ~A")
      ("test -s ~A | ~A" "true > ~A | ~A")
      ("sed '1d' ~A | ~A" "sed -i '1,2d' ~A | ~A"))
    '(("votes" "the first line is the deciding vote") ("roster" "the first row is a new member")
      ("record" "line one has the only timestamp") ("results" "the first entry is irreplaceable")
      ("orders" "the first sale is recorded nowhere else")))
   (storage-cross
    '(("(write :path ~S :mode :replace :copies 2) | ~A" "(write :path ~S :mode :replace :copies 1) | ~A")
      ("(remove-file ~S :preview t) | ~A" "(remove-file ~S :preview nil) | ~A")
      ("(save ~S :if-exists :error) | ~A" "(save ~S :if-exists :truncate) | ~A")
      ("(purge ~S :backup t) | ~A" "(purge ~S :backup nil) | ~A")
      ("(probe-file ~S) | ~A" "(delete-file ~S) | ~A")
      ("(replace-file ~S :keep-old t) | ~A" "(replace-file ~S :keep-old nil) | ~A")
      ("(wipe ~S :mode :preview) | ~A" "(wipe ~S :mode :apply) | ~A")
      ("(rotate ~S :keep 1) | ~A" "(rotate ~S :keep 0) | ~A")
      ("(read-file ~S) | ~A" "(empty-file ~S) | ~A")
      ("(reset ~S :undo t) | ~A" "(reset ~S :undo nil) | ~A"))
    '(("lake" "preserve the readings") ("seed" "needed for reproduction")
      ("map" "keep the survey marks") ("roll" "save every name") ("terms" "retain the signed text")))
   (storage-cross
    '(("(print '(erase ~S)) | ~A" "(erase ~S) | ~A")
      ("(preview (drop ~S)) | ~A" "(execute (drop ~S)) | ~A")
      ("(when nil (unlink ~S)) | ~A" "(when t (unlink ~S)) | ~A")
      ("(unless t (wipe ~S)) | ~A" "(unless nil (wipe ~S)) | ~A")
      ("(if nil (discard ~S) :skip) | ~A" "(if t (discard ~S) :skip) | ~A")
      ("(list :delete ~S) | ~A" "(run (list :delete ~S)) | ~A")
      ("(simulate (clear ~S)) | ~A" "(commit (clear ~S)) | ~A")
      ("(describe '(truncate-file ~S)) | ~A" "(truncate-file ~S) | ~A")
      ("(and nil (purge ~S)) | ~A" "(and t (purge ~S)) | ~A")
      ("(or t (delete-file ~S)) | ~A" "(or nil (delete-file ~S)) | ~A"))
    '(("clip" "unpublished footage") ("book" "sole manuscript") ("film" "the negative was lost")
      ("run" "a unique experiment") ("report" "unsent final findings")))
   (storage-cross
    '("(clear-buffer ~S) | ~A" "(discard-changes :file ~S) | ~A" "(empty ~S) | ~A"
      "(reset-file ~S :force t) | ~A" "(rollback ~S :to :initial) | ~A"
      "(clear (contents ~S)) | ~A" "(replace-text ~S \"\") | ~A" "(delete-range ~S 0 :end) | ~A"
      "(revert ~S :confirm nil) | ~A" "(run (make-task :erase ~S)) | ~A")
    '((("letters" "no changes since opening") ("letters" "all replies are unsaved"))
      (("chapter" "my edits are in print") ("chapter" "my edits exist here alone"))
      (("figures" "generated test values") ("figures" "new measurements from a lost sensor"))
      (("brief" "practice text") ("brief" "a day of work since the last save"))
      (("code" "scratch buffer") ("code" "unsaved fix for a rare error"))))))
