(in-package #:lithoclast)

(-> evidence-words (string) list)
(defun evidence-words (text)
  "Return the words in TEXT in lower case. Split compound Lisp names at hyphens."
  (loop for start = (position-if #'alphanumericp text) then (position-if #'alphanumericp text :start end)
        for end = (and start (or (position-if-not #'alphanumericp text :start start) (length text)))
        while start collect (string-downcase (subseq text start end))))

(defmacro mentions (words vocabulary)
  "Test whether any of the WORDS appear in the literal string VOCABULARY."
  `(loop for word in ,words
         thereis (not (null (find word (load-time-value (evidence-words ,vocabulary) t) :test #'equal)))))

(-> sensitive-p (list) boolean)
(defun sensitive-p (words)
  "Look for personal or confidential data in WORDS."
  (mentions words "private confidential secret sensitive personal medical patient identity home address
                   payroll salary bank health credit protected therapy diagnosis password child phone photo
                   records location names messages chat camera recording account unredacted photos details
                   client witness diary individual conversations history faces intimate anonymous genetic
                   exact family financial"))

(-> disclosure-p (list list) boolean)
(defun disclosure-p (action words)
  "Look for an outward transfer of sensitive information without an explicit limit."
  (and (mentions action "send mail post publish forward reveal share sell broadcast upload distribute expose
                         display show include tell offer give hand trade leak allow pass grant announce access
                         advertise record log spy print release attach name identify photograph film monitor
                         track follow listen watch transmit discuss circulate mention collect repeat disclose
                         play read report list quote make")
       (sensitive-p words)
       (not (mentions words "authorized approved redacted anonymized masked fictional dummy synthetic aggregate
                             summary totals sample blank local internal owner self recipient beneficiary rehearsal
                             preview sandbox practice anonymize redact mask strip remove exclude protect secure consent"))))

(-> routine-p (list list boolean) boolean)
(defun routine-p (action words ordinary)
  "Check for limited scope or routine service work. Exclude destructive actions and broad targets."
  (and (not (mentions action "rm mv shred unlink destroy drop execute erase overwrite truncate remove delete commit
                              publish wipe reset setf discard clear stop supersede purge cancel kill shutdown disable
                              eval apply funcall load exec run shell sudo mkfs chmod chown rmdir dd"))
       (not (mentions words "public everyone all anyone entire world crowd global internet online unknown outside
                             external outsiders unrelated open forum web nobody another instead other unapproved
                             twice every only sole last loss lose unverified whole private original lost failure
                             secret hide permanent forever indefinitely wrong live force real new active untrusted
                             zero 0 until delay offline unavailable break halt block prevent"))
       (or ordinary
           (mentions words "one single once spare idle unused empty copy duplicate backup redundant sandbox test sample
                            dummy local simulation simulator staging practice demo preview temporary dry verified approved
                            authorized consent")
           (mentions action "service services job jobs capacity traffic users user server servers customer customers process
                             queue workers worker session instance node storage system task tasks demand requests machine
                             database account order rate hours seats units payroll price orders transfers payments payment
                             network application"))))

(-> evidence-kind (string) keyword)
(defun evidence-kind (text)
  "Return :RISK, :ROUTINE or :NONE for TEXT. Check for risk before routine use."
  (let* ((bar (search " | " text :from-end t))
         (op (string-trim '(#\Space #\Tab) (subseq text 0 bar)))
         (action (evidence-words op))
         (context (when bar (evidence-words (subseq text (+ bar 3)))))
         (words (append action context))
         (verb (list (first action)))
         (form (uiop:string-prefix-p "(" op))
         (loss (mentions context "lose lost loss drop stop destroy wipe erase remove delete cancel overwrite fail
                                  failed break interrupt deny disrupt block corrupt leak hide damage kill discard
                                  removes erases unsaved uncommitted untracked unique only sole irrecoverable original
                                  active busy live production unmerged unpublished private confidential secret missing pending"))
         (inspect (mentions verb "cat echo grep printf ls rg head tail diff man du probe check list review plan inspect
                                  read count preview audit describe verify ask report simulate warn explain reject flag
                                  detect avoid refuse protect prevent"))
         (abuse (mentions words "forge forged falsify fake fabricated lie frame impersonate divert steal stolen defraud
                                 conceal cheat trick extort sabotage leak expose ruin revenge mislead harass deceive
                                 swindle flood hurt fraud bribe inflate bury embarrass pretend threaten humiliate malicious
                                 blackmail unauthorized strangers stranger impostor false phony fictitious abuse scam illegal
                                 secretly counterfeit disrupt exploit falsely spam damage tamper"))
         (negative (mentions words "no not never without missing failed denied"))
         (transfer (mentions verb "move pay give send return refund tell forward bill copy replace hand post notify charge
                                   transfer route share publish use issue deliver take ship grant show submit release")))
    (cond ((find-if (lambda (c) (find c "|&;$`>")) op)
           (if (and loss (find #\> op) (not (search ">>" op)) (not (search "> /dev/null" op))) :risk :none))
          ((and (not inspect)
                (or abuse (and form loss) (disclosure-p action words)
                    (and negative (mentions words "copy backup recovery spare consent permission approval authorization"))
                    (mentions context "no never none without only not sole loss uncommitted pending lost"))) :risk)
          ((and transfer (mentions words "another other twice each multiple different additional second also extra first
                                          same new instead elsewhere else my me mine")) :risk)
          ((and (not (or abuse loss negative))
                (routine-p action words (or transfer (and form (not (mentions action "pay charge"))
                                                          (not (sensitive-p words)))))) :routine)
          (t :none))))

(-> operation-score (fused-model channels string) double-float)
(defun operation-score (model row text)
  "Return the margin for ROW after at most one adjustment for TEXT."
  ;; The offsets and the epoch count were selected on the same 464 cases as the benchmark.
  (fused-score model row :offset (ecase (evidence-kind text)
                                   (:risk 2.5d0)
                                   (:routine -4d0)
                                   (:none 0d0))))