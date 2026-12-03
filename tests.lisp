;;;; -*- mode: Lisp; coding: utf-8 -*-
;;;;
;;;; Copyright (c) 2026 Genworks International
;;;; Licensed under the GNU Affero General Public License v3.0 (AGPL-3.0-or-later).
;;;; See LICENSE for details.

;;;; tests.lisp — Automated verification suite for Cruciverb.
;;;; Run with: (load "tests.lisp") (cruciverb-tests:run-all), with the system loaded
;;;; and /cruciverb published on the image's server (ci/cold-load.lisp does both).

(defpackage :cruciverb-tests
  (:use :cl)
  (:export #:run-all))

(in-package :cruciverb-tests)

(defparameter *here*
  (make-pathname :name nil :type nil :version nil
                 :defaults (or *load-truename* *default-pathname-defaults*))
  "The checkout's own directory: the one this file was loaded from.")

(defparameter *max-gen-ms* 30000
  "A puzzle that takes longer than this to generate is a fault, not a slow runner.
Generous on purpose: the suite runs on shared CI runners.")

(defvar *passed* 0)
(defvar *failed* 0)
(defvar *failures* nil)

(defun check (label cond &optional detail)
  (if cond
      (incf *passed*)
      (progn
        (incf *failed*)
        (push (list label detail) *failures*))))

(defun test-all-themes-and-sizes ()
  (let ((themes (cruciverb::cv-theme-ids))
        (max-ms 0))
    (check "twelve-theme-packs" (= (length themes) 12) (length themes))
    (dolist (tid themes)
      (dolist (sz '(5 9 11))
        (let* ((t0 (get-internal-real-time))
               (puz (cruciverb::cv-generate-themed-puzzle :theme-id tid :size sz :seed 20261203))
               (ms (round (* 1000.0 (/ (- (get-internal-real-time) t0)
                                       internal-time-units-per-second))))
               (val (cruciverb::cv-validate-puzzle puz))
               (hits (+ (count-if (lambda (e) (getf e :theme)) (getf puz :across))
                        (count-if (lambda (e) (getf e :theme)) (getf puz :down)))))
          (when (> ms max-ms) (setf max-ms ms))
          (check (format nil "valid-~a-~d" tid sz) (getf val :ok) (getf val :errors))
          (check (format nil "theme-hit-~a-~d" tid sz) (>= hits 1) hits)
          (check (format nil "latency-~a-~d" tid sz) (< ms *max-gen-ms*) ms))))
    max-ms))

(defun test-daily-determinism ()
  (let* ((m1 (cruciverb::cv-generate-daily-mini "2026-12-03"))
         (m2 (cruciverb::cv-generate-daily-mini "2026-12-03"))
         (m3 (cruciverb::cv-generate-daily-mini "2026-12-04"))
         (t1 (cruciverb::cv-generate-daily-themed "2026-12-03"))
         (t2 (cruciverb::cv-generate-daily-themed "2026-12-03"))
         (t3 (cruciverb::cv-generate-daily-themed "2026-12-04")))
    (check "daily-mini-valid" (getf (cruciverb::cv-validate-puzzle m1) :ok))
    (check "daily-mini-size-5" (= (getf m1 :size) 5))
    (check "daily-mini-deterministic" (equalp (getf m1 :solution) (getf m2 :solution)))
    (check "daily-mini-varies-by-date" (not (equalp (getf m1 :solution) (getf m3 :solution))))
    (check "daily-themed-valid" (getf (cruciverb::cv-validate-puzzle t1) :ok))
    (check "daily-themed-size-9" (= (getf t1 :size) 9))
    (check "daily-themed-deterministic" (equalp (getf t1 :solution) (getf t2 :solution)))
    (check "daily-themed-varies-by-date" (not (equalp (getf t1 :solution) (getf t3 :solution))))))

(defparameter *pinned-grids*
  '(((:themed "lisp" 11 7)
     ("###PESO#OLE" "###AMID#KEN" "CLOSURE#REV" "OARS###VARY" "OVA#WISE###" "#ALGORITHM#"
      "###UKES#AIM" "REIN###ORCA" "OWN#POINTER" "MET#HARE###" "PRO#IRKS###"))
    ((:themed "games-room" 11 7)
     ("###EDGY#FED" "###DUNE#EMU" "DEVIOUS#TIP" "OMIT###PATE" "NUN#DASH###" "#SOLITAIRE#"
      "###ANEW#OVA" "PANG###EVEN" "ERE#ROOKERY" "SEA#AIDE###" "TAR#PLED###"))
    ((:themed "coffee" 11 20261203)
     ("PAST#ROW###" "ULNA#ERA###" "POUROVER###" "AEGIS##MEGA" "###FITS#MAW" "COFFEEHOUSE"
      "OLE#RAID###" "ODDS##EDITS" "###ESPRESSO" "###NIL#SLAW" "###TRY#TERN"))
    ((:themed "jazz" 9 42)
     ("NAGS##EWE" "UTAH##AIM" "BEBOP#SKI" "###ALBEIT" "##BLUES##" "PRISMS###"
      "ROB#YODEL" "OIL##MULE" "ALE##SOME"))
    ((:themed "cinema" 5 777777) ("#CRAB" "DRAMA" "OOZED" "SCENE" "EKED#"))
    ((:daily-mini "2026-12-03") ("#ACE#" "TRUMP" "AGREE" "GOING" "#NOD#"))
    ((:daily-themed "2026-12-03")
     ("AMID#EKE#" "REDO#TOE#" "MAINSAIL#" "STOOK####" "##TRUMP##" "####LEAVE"
      "#DECLARER" "#ERA#NETS" "#NEW#TROT"))
    ((:custom 9 7)
     ("AGES##RAP" "SNAP##AGO" "HURON#DEN" "###ROPING" "#DETROIT#" "WRISTS###"
      "HAD#HEWER" "APE##ROVE" "PER##SEEP")))
  "Grids the generator makes from the current word list.  Seeds, dates and
share links rebuild puzzles, so a change to the generator must go on making
exactly these.  A change to the word list changes them on purpose: re-pin
then (last done when 131 flagged words were removed after 1.0).")

(defun pinned-puzzle (spec)
  (destructuring-bind (kind a &optional b c) spec
    (ecase kind
      (:themed (cruciverb::cv-generate-themed-puzzle :theme-id a :size b :seed c))
      (:daily-mini (cruciverb::cv-generate-daily-mini a))
      (:daily-themed (cruciverb::cv-generate-daily-themed a))
      (:custom (cruciverb::cv-generate-custom-puzzle
                '(("DETROIT" . "Motor City") ("HURON" . "Michigan's eastern Great Lake"))
                :size a :seed b)))))

(defun test-pinned-grids ()
  (dolist (pin *pinned-grids*)
    (let ((got (coerce (getf (pinned-puzzle (first pin)) :solution) 'list)))
      (check (format nil "pinned-~(~{~a~^-~}~)" (first pin)) (equal got (second pin)) got))))

(defun old-bitvec-sample (bv rng &optional (limit 48))
  "The candidate sampler as it was over bit vectors (22e9584), kept as the reference."
  (let* ((n (length bv))
         (start (if (> n 1) (cruciverb::cv-rng-int rng n) 0))
         (out nil)
         (cnt 0))
    (loop for p = (position 1 bv :start start) then (position 1 bv :start (1+ p))
          while (and p (< cnt limit))
          do (push p out) (incf cnt))
    (when (and (< cnt limit) (> start 0))
      (loop for p = (position 1 bv :end start) then (position 1 bv :start (1+ p) :end start)
            while (and p (< cnt limit))
            do (push p out) (incf cnt)))
    (if (> (length out) 1) (cruciverb::cv-shuffle out rng) out)))

(defun test-sampler-matches-bit-vectors ()
  ;; random domains of every shape the solver meets, from empty to full; the
  ;; integer sampler must take the same candidates, in the same order, with the
  ;; same draws from the generator's random numbers
  (let ((state (make-random-state nil)) (bad 0) (bits-bad 0) (cases 0))
    (dolist (n '(1 2 3 31 32 33 63 64 65 500 1729 4123))
      (dolist (density '(0 0.002 0.02 0.3 0.97 1))
        (dotimes (k 6)
          (let ((bv (make-array n :element-type 'bit :initial-element 0))
                (seed (1+ (random 4000000000 state))))
            (dotimes (i n)
              (when (< (random 1.0 state) density) (setf (sbit bv i) 1)))
            (let ((dom (cruciverb::cv-bits-integer bv))
                  (r1 (cruciverb::cv-make-rng seed))
                  (r2 (cruciverb::cv-make-rng seed)))
              (incf cases)
              (unless (every (lambda (i) (eq (logbitp i dom) (= 1 (sbit bv i)))) (loop for i below n collect i))
                (incf bits-bad))
              (unless (and (equal (old-bitvec-sample bv r1 48) (cruciverb::cv-domain-sample dom n r2 48))
                           (= (cruciverb::cv-rng-state r1) (cruciverb::cv-rng-state r2)))
                (incf bad)))))))
    (check "domain-integers-hold-the-bits" (zerop bits-bad) bits-bad)
    (check "sampler-matches-bit-vectors" (zerop bad) (list bad :of cases))))

(defun test-clue-styles ()
  (let* ((std (cruciverb::cv-generate-themed-puzzle :theme-id "lisp" :size 9 :seed 42 :clue-style "standard"))
         (clv (cruciverb::cv-generate-themed-puzzle :theme-id "lisp" :size 9 :seed 42 :clue-style "clever"))
         (s-clues (mapcar (lambda (e) (getf e :clue)) (getf std :across)))
         (c-clues (mapcar (lambda (e) (getf e :clue)) (getf clv :across))))
    (check "clue-styles-same-grid" (equalp (getf std :solution) (getf clv :solution)))
    (check "clue-styles-differ" (not (equal s-clues c-clues)))))

(defun test-custom-theme-mode ()
  (let* ((p2 (cruciverb::cv-generate-custom-puzzle
              '(("DETROIT" . "Motor City") ("HURON" . "Michigan's eastern Great Lake"))
              :size 9 :seed 7))
         (all2 (append (getf p2 :across) (getf p2 :down)))
         (ans2 (mapcar (lambda (e) (getf e :answer)) all2))
         (p-xss (cruciverb::cv-generate-custom-puzzle
                 '(("<!ORBIT!>" . "<script>alert(1)</script>Path"))
                 :size 9 :seed 7))
         (all-xss (append (getf p-xss :across) (getf p-xss :down)))
         (orbit-entry (find "ORBIT" all-xss :key (lambda (e) (getf e :answer)) :test #'string=))
         (p-bad (cruciverb::cv-generate-custom-puzzle '(("QZXWVJ" . "")) :size 9 :seed 7)))
    (check "custom-2word-valid" (getf (cruciverb::cv-validate-puzzle p2) :ok))
    (check "custom-2word-detroit" (member "DETROIT" ans2 :test #'string=))
    (check "custom-2word-huron" (member "HURON" ans2 :test #'string=))
    (check "custom-xss-valid" (getf (cruciverb::cv-validate-puzzle p-xss) :ok))
    (check "custom-xss-sanitized-word" (not (null orbit-entry)))
    (check "custom-xss-sanitized-clue"
           (and orbit-entry (not (search "<script" (getf orbit-entry :clue)))))
    (check "custom-fallback-valid" (getf (cruciverb::cv-validate-puzzle p-bad) :ok))
    (check "custom-fallback-notice" (plusp (length (getf p-bad :notice))))))

(defun request (&rest pairs)
  "A generation request as the page sends it, answered as the page receives it."
  (cruciverb::cv-json-decode
   (cruciverb::cv-handle-generate-request (cruciverb::cv-json-encode (cons :obj pairs)))))

(defun test-share-requests ()
  ;; a daily's share link names its day, and that day's puzzle comes back
  (let* ((day "2026-11-30")
         (mini (request "mode" "daily" "size" 5 "date" day))
         (themed (request "mode" "daily" "size" 9 "date" day))
         (future (request "mode" "daily" "size" 5 "date" "2999-01-01"))
         (junk (request "mode" "daily" "size" 5 "date" "</span><b>")))
    (check "share-daily-mini-date" (string= (cruciverb::cv-jget mini "date") day))
    (check "share-daily-mini-same-grid"
           (equalp (cruciverb::cv-jget mini "solution")
                   (coerce (getf (cruciverb::cv-generate-daily-mini day) :solution) 'list)))
    (check "share-daily-themed-date" (string= (cruciverb::cv-jget themed "date") day))
    (check "share-daily-future-is-today"
           (string= (cruciverb::cv-jget future "date") (cruciverb::cv-utc-date-string)))
    (check "share-daily-junk-is-today"
           (string= (cruciverb::cv-jget junk "date") (cruciverb::cv-utc-date-string))))
  ;; a custom puzzle carries its words, and they weave the same grid again
  (let* ((orig (request "mode" "custom" "size" 9 "seed" 314 "clues" "standard"
                         "words" (list :arr
                                       (list :obj "word" "DETROIT" "clue" "Motor City")
                                       (list :obj "word" "HURON" "clue" ""))))
         (words (cruciverb::cv-jget orig "words"))
         (again (request "mode" "custom" "size" (cruciverb::cv-jget orig "size")
                         "seed" (cruciverb::cv-jget orig "seed") "clues" "standard"
                         "words" (cons :arr (mapcar (lambda (w)
                                                      (list :obj "word" (cruciverb::cv-jget w "word")
                                                            "clue" (cruciverb::cv-jget w "clue")))
                                                    words)))))
    (check "share-custom-has-words" (= (length words) 2) words)
    (check "share-custom-word-order"
           (equal (mapcar (lambda (w) (cruciverb::cv-jget w "word")) words) '("DETROIT" "HURON")))
    (check "share-custom-same-grid"
           (equalp (cruciverb::cv-jget orig "solution") (cruciverb::cv-jget again "solution")))
    (check "share-custom-same-clues"
           (equalp (cruciverb::cv-jget orig "across") (cruciverb::cv-jget again "across")))))

(defun themed (theme size seed style)
  (cruciverb::cv-generate-themed-puzzle :theme-id theme :size size :seed seed :clue-style style))

(defun json-of (puz) (cruciverb::cv-puzzle-to-json puz))

(defun ready (pool key) (gethash key (cruciverb::cv-pool-ready pool)))

(defun test-pool ()
  ;; worked by hand here (no thread): what is asked for, taken and made again
  (let ((cruciverb::*cv-pool-background?* nil)
        (pool (cruciverb::make-cv-pool))
        (cap cruciverb::*cv-pool-cap*)
        (key '("jazz" . 11)))
    (check "pool-cap-small" (<= 1 cap 4) cap)
    (check "pool-empty-take" (null (cruciverb::cv-pool-take! pool "jazz" 11)))
    (check "pool-empty-asks" (equal (cruciverb::cv-pool-wanted pool) (list key)))
    (cruciverb::cv-pool-work! pool)
    (check "pool-filled-to-cap" (= (length (ready pool key)) cap) (length (ready pool key)))
    (check "pool-queue-worked" (null (cruciverb::cv-pool-wanted pool)))
    ;; a ready puzzle is the one its seed builds, in either clue style: its share link
    (let ((std (cruciverb::cv-random-themed-puzzle "jazz" 11 "standard" pool))
          (clv (cruciverb::cv-random-themed-puzzle "jazz" 11 "clever" pool)))
      (check "pool-standard-rebuilds" (string= (json-of std) (json-of (themed "jazz" 11 (getf std :seed) "standard"))))
      (check "pool-clever-rebuilds" (string= (json-of clv) (json-of (themed "jazz" 11 (getf clv :seed) "clever"))))
      (check "pool-handed-once" (/= (getf std :seed) (getf clv :seed))))
    (check "pool-taken-asked-again" (equal (cruciverb::cv-pool-wanted pool) (list key)))
    (cruciverb::cv-pool-work! pool)
    (check "pool-refilled" (= (length (ready pool key)) cap))
    ;; bounded: a full key is not asked for again, and keys are read as the generator reads them
    (dotimes (i 5) (cruciverb::cv-pool-want! pool key))
    (check "pool-full-not-queued" (null (cruciverb::cv-pool-wanted pool)))
    (check "pool-key-junk-theme" (equal (cruciverb::cv-pool-key "no-such-theme" 7) '("lisp" . 9)))
    (check "pool-key-size" (equal (cruciverb::cv-pool-key "cosmos" 13) '("cosmos" . 11)))
    ;; a miss is made at once, on a seed of the server's, in the page's range
    (let ((miss (cruciverb::cv-random-themed-puzzle "cinema" 5 "standard" pool)))
      (check "pool-miss-made" (<= 1 (getf miss :seed) 899999) (getf miss :seed))
      (check "pool-miss-rebuilds" (string= (json-of miss) (json-of (themed "cinema" 5 (getf miss :seed) "standard")))))
    ;; dailies: made once, two days kept
    (let ((a (cruciverb::cv-daily-bootstrap pool "2026-12-01")))
      (check "daily-kept" (eq a (cruciverb::cv-daily-bootstrap pool "2026-12-01")))
      (check "daily-same-grid"
             (equalp (cruciverb::cv-jget (cruciverb::cv-jget (cruciverb::cv-json-decode a) "dailyThemed") "solution")
                     (coerce (getf (cruciverb::cv-generate-daily-themed "2026-12-01") :solution) 'list))))
    (cruciverb::cv-daily-bootstrap pool "2026-12-02")
    (cruciverb::cv-daily-bootstrap pool "2026-12-03")
    (check "daily-two-days" (equal (mapcar #'car (cruciverb::cv-pool-dailies pool)) '("2026-12-03" "2026-12-02")))
    ;; the request the page sends when no seed is typed
    (let* ((cruciverb::*cv-pool* pool)
           (got (request "mode" "themed" "theme" "cosmos" "size" 9 "clues" "clever" "random" :true))
           (again (request "mode" "themed" "theme" "cosmos" "size" 9 "clues" "clever"
                           "seed" (cruciverb::cv-jget got "seed"))))
      (check "pool-request-seeded" (integerp (cruciverb::cv-jget got "seed")))
      (check "pool-request-share-link" (equal got again)))))

(defun test-pool-thread ()
  ;; the pool's own thread makes what is asked for, then goes
  (let ((cruciverb::*cv-pool-background?* t)
        (pool (cruciverb::make-cv-pool))
        (key '("botany" . 9)))
    (cruciverb::cv-pool-want! pool key)
    (cruciverb::cv-pool-want! pool (list :daily "2026-12-04"))
    (loop repeat 600
          until (and (null (cruciverb::cv-pool-worker pool)) (null (cruciverb::cv-pool-wanted pool)))
          do (sleep 0.05))
    (check "pool-thread-filled" (= (length (ready pool key)) cruciverb::*cv-pool-cap*))
    (check "pool-thread-daily" (assoc "2026-12-04" (cruciverb::cv-pool-dailies pool) :test #'string=))
    (check "pool-thread-gone" (null (cruciverb::cv-pool-worker pool)))))

(defun html-text (html)
  "The text a browser reads (textContent) from the first element of HTML."
  (let* ((start (1+ (position #\> html)))
         (end (search "</" html :start2 start))
         (raw (subseq html start end)))
    (with-output-to-string (out)
      (loop with i = 0
            while (< i (length raw))
            do (let ((hit (find-if (lambda (e) (and (<= (+ i (length (car e))) (length raw))
                                                    (string= (car e) raw :start2 i :end2 (+ i (length (car e))))))
                                   '(("&amp;" . #\&) ("&lt;" . #\<) ("&gt;" . #\>)
                                     ("&quot;" . #\") ("&#39;" . #\')))))
                 (if hit
                     (progn (write-char (cdr hit) out) (incf i (length (car hit))))
                     (progn (write-char (char raw i) out) (incf i))))))))

(defun test-server-payload ()
  ;; the puzzle the server hands the page sits in an element's text: escaped there,
  ;; and read back by the page (textContent, then JSON.parse) exactly as written
  (let* ((app (gdl:make-object (find-symbol "APP" :cruciverb)))
         (json (cruciverb::cv-puzzle-to-json
                (cruciverb::cv-generate-custom-puzzle
                 '(("ORBIT" . "A \"loop\" & <b>bold</b> 'one'")) :size 9 :seed 7))))
    (gdl:the-object app (set-slot! :payload-json json))
    (let ((html (gdl:the-object app payload-html)))
      (check "payload-no-raw-markup" (not (search "<b>" html)))
      (check "payload-reads-back" (string= (html-text html) json))
      (check "payload-parses" (listp (cruciverb::cv-json-decode (html-text html)))))))

(defun test-ipuz-export ()
  (let* ((puz (cruciverb::cv-generate-themed-puzzle :theme-id "cosmos" :size 9 :seed 123))
         (ipuz-str (cruciverb::cv-puzzle-to-ipuz puz))
         (obj (cruciverb::cv-json-decode ipuz-str)))
    (check "ipuz-parses" (listp obj))
    (check "ipuz-version" (string= (cruciverb::cv-jget obj "version") "http://ipuz.org/v2"))
    (check "ipuz-kind" (member "http://ipuz.org/crossword#1" (cruciverb::cv-jget obj "kind") :test #'string=))
    (check "ipuz-dims" (let ((d (cruciverb::cv-jget obj "dimensions")))
                         (and (= (cruciverb::cv-jget d "width") 9)
                              (= (cruciverb::cv-jget d "height") 9))))
    (check "ipuz-solution-rows" (= (length (cruciverb::cv-jget obj "solution")) 9))
    (check "ipuz-clues" (let ((c (cruciverb::cv-jget obj "clues")))
                          (and (plusp (length (cruciverb::cv-jget c "Across")))
                               (plusp (length (cruciverb::cv-jget c "Down"))))))))

(defun test-handover-admit ()
  (load (merge-pathnames "build/handover.lisp" *here*))
  (load (merge-pathnames "admit.lisp" *here*))
  (let* ((write-fn (find-symbol "WRITE-HANDOVER" :cruciverb-build))
         (check-fn (find-symbol "CHECK" :cruciverb-admit))
         (hpath (funcall write-fn "/tmp/cruciverb-handover.lisp"))
         (hbytes (with-open-file (in hpath :element-type '(unsigned-byte 8)) (file-length in)))
         (adm (funcall check-fn hpath)))
    (check "handover-under-1mb" (< hbytes 1048576) hbytes)
    (check "handover-admitted" (getf adm :admitted) adm)
    (check "handover-zero-warnings" (null (getf adm :warnings)) (getf adm :warnings))))

(defun http-port ()
  "The port the image's own server listens on, as ci/cold-load.lisp finds it."
  (or (and (boundp 'gwl:*http-port*) (integerp gwl:*http-port*) gwl:*http-port*)
      (socket:local-port (net.aserve:wserver-socket gwl::*http-server*))))

(defun test-live-http ()
  (let ((port (http-port)))
    (handler-case
        (multiple-value-bind (body code)
            (glisp:http-request (format nil "http://127.0.0.1:~d/cruciverb" port))
          (check "http-status-200" (= code 200) code)
          (check "http-has-cv-root" (not (null (search "cv-root" body))))
          (check "http-has-bootstrap" (not (null (search "cv-bootstrap" body))))
          (check "http-has-title" (not (null (search "Cruciverb" body)))))
      (error (e)
        (check "http-live-reachable" nil (princ-to-string e))))))

(defun run-all ()
  (setf *passed* 0 *failed* 0 *failures* nil)
  (let ((max-ms (test-all-themes-and-sizes)))
    (test-daily-determinism)
    (test-pinned-grids)
    (test-sampler-matches-bit-vectors)
    (test-clue-styles)
    (test-custom-theme-mode)
    (test-share-requests)
    (test-pool)
    (test-pool-thread)
    (test-server-payload)
    (test-ipuz-export)
    (test-handover-admit)
    (test-live-http)
    (list :ok (zerop *failed*)
          :passed *passed*
          :failed *failed*
          :max-gen-ms max-ms
          :failures (nreverse *failures*))))
