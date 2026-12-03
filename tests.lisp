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
    (test-clue-styles)
    (test-custom-theme-mode)
    (test-share-requests)
    (test-server-payload)
    (test-ipuz-export)
    (test-handover-admit)
    (test-live-http)
    (list :ok (zerop *failed*)
          :passed *passed*
          :failed *failed*
          :max-gen-ms max-ms
          :failures (nreverse *failures*))))
