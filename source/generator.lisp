;;;; Copyright (C) 2026 Genworks International
;;;;
;;;; This program is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU Affero General Public License as
;;;; published by the Free Software Foundation, either version 3 of the
;;;; License, or (at your option) any later version.  Distributed WITHOUT
;;;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;; source/generator.lisp -- Pure Common Lisp themed crossword CSP solver,
;;; validator, deterministic Daily generator, custom theme weaver, and
;;; .ipuz v2 JSON exporter.

(in-package :cruciverb)

;;; ---------------- Portable JSON Encoder & Minimal Parser ----------------

(defun cv-json-escape-string (s out)
  (write-char #\" out)
  (loop for ch across s
        for code = (char-code ch)
        do (cond
             ((char= ch #\") (write-string "\\\"" out))
             ((char= ch #\\) (write-string "\\\\" out))
             ((char= ch #\Newline) (write-string "\\n" out))
             ((char= ch #\Return) (write-string "\\r" out))
             ((char= ch #\Tab) (write-string "\\t" out))
             ((char= ch #\<) (write-string "\\u003c" out))
             ((char= ch #\>) (write-string "\\u003e" out))
             ((< code 32) (format out "\\u~4,'0x" code))
             (t (write-char ch out))))
  (write-char #\" out))

(defun cv-json-write (val out)
  (cond
    ((eq val :true) (write-string "true" out))
    ((eq val :false) (write-string "false" out))
    ((eq val :null) (write-string "null" out))
    ((null val) (write-string "null" out))
    ((eq val :empty-array) (write-string "[]" out))
    ((eq val :empty-object) (write-string "{}" out))
    ((stringp val) (cv-json-escape-string val out))
    ((integerp val) (format out "~d" val))
    ((floatp val) (format out "~f" val))
    ((and (consp val) (eq (car val) :obj))
     (write-char #\{ out)
     (loop for (k v) on (cdr val) by #'cddr
           for first = t then nil
           do (unless first (write-char #\, out))
              (cv-json-escape-string (if (stringp k) k (string-downcase (symbol-name k))) out)
              (write-char #\: out)
              (cv-json-write v out))
     (write-char #\} out))
    ((and (consp val) (eq (car val) :arr))
     (write-char #\[ out)
     (loop for item in (cdr val)
           for first = t then nil
           do (unless first (write-char #\, out))
              (cv-json-write item out))
     (write-char #\] out))
    ((vectorp val)
     (write-char #\[ out)
     (loop for i from 0 below (length val)
           do (when (plusp i) (write-char #\, out))
              (cv-json-write (aref val i) out))
     (write-char #\] out))
    ((listp val)
     (write-char #\[ out)
     (loop for item in val
           for first = t then nil
           do (unless first (write-char #\, out))
              (cv-json-write item out))
     (write-char #\] out))
    (t (cv-json-escape-string (princ-to-string val) out))))

(defun cv-json-encode (val)
  (with-output-to-string (out)
    (cv-json-write val out)))

(defun cv-json-decode (str)
  "Minimal safe JSON decoder returning plists (string keys), lists, strings, integers, booleans."
  (when (and (stringp str) (plusp (length str)))
    (let ((len (length str)) (pos 0))
      (labels
          ((skip-ws ()
             (loop while (and (< pos len)
                              (member (char str pos) '(#\Space #\Tab #\Newline #\Return)))
                   do (incf pos)))
           (parse-str ()
             (incf pos) ; skip opening quote
             (let ((out (make-string-output-stream)))
               (loop while (< pos len)
                     for ch = (char str pos)
                     do (incf pos)
                        (cond
                          ((char= ch #\") (return (get-output-stream-string out)))
                          ((and (char= ch #\\) (< pos len))
                           (let ((esc (char str pos)))
                             (incf pos)
                             (case esc
                               (#\" (write-char #\" out))
                               (#\\ (write-char #\\ out))
                               (#\/ (write-char #\/ out))
                               (#\n (write-char #\Newline out))
                               (#\r (write-char #\Return out))
                               (#\t (write-char #\Tab out))
                               (#\u (if (<= (+ pos 4) len)
                                         (let ((code (ignore-errors
                                                       (parse-integer str :start pos :end (+ pos 4) :radix 16))))
                                           (incf pos 4)
                                           (when (and code (>= code 32))
                                             (write-char (code-char code) out)))
                                         (return (get-output-stream-string out))))
                               (t (write-char esc out)))))
                          (t (write-char ch out)))
                     finally (return (get-output-stream-string out)))))
           (parse-num ()
             (let ((start pos))
               (when (and (< pos len) (char= (char str pos) #\-)) (incf pos))
               (loop while (and (< pos len) (digit-char-p (char str pos))) do (incf pos))
               (or (ignore-errors (parse-integer str :start start :end pos)) 0)))
           (parse-val ()
             (skip-ws)
             (when (>= pos len) (return-from parse-val nil))
             (let ((ch (char str pos)))
               (cond
                 ((char= ch #\") (parse-str))
                 ((char= ch #\{)
                  (incf pos)
                  (let ((alist nil))
                    (skip-ws)
                    (if (and (< pos len) (char= (char str pos) #\}))
                        (progn (incf pos) nil)
                        (loop
                          (skip-ws)
                          (unless (and (< pos len) (char= (char str pos) #\")) (return (nreverse alist)))
                          (let ((k (parse-str)))
                            (skip-ws)
                            (when (and (< pos len) (char= (char str pos) #\:)) (incf pos))
                            (let ((v (parse-val)))
                              (push (cons k v) alist)))
                          (skip-ws)
                          (cond
                            ((and (< pos len) (char= (char str pos) #\,)) (incf pos))
                            ((and (< pos len) (char= (char str pos) #\})) (incf pos) (return (nreverse alist)))
                            (t (return (nreverse alist))))))))
                 ((char= ch #\[)
                  (incf pos)
                  (let ((items nil))
                    (skip-ws)
                    (if (and (< pos len) (char= (char str pos) #\]))
                        (progn (incf pos) nil)
                        (loop
                          (push (parse-val) items)
                          (skip-ws)
                          (cond
                            ((and (< pos len) (char= (char str pos) #\,)) (incf pos))
                            ((and (< pos len) (char= (char str pos) #\])) (incf pos) (return (nreverse items)))
                            (t (return (nreverse items))))))))
                 ((or (char= ch #\-) (digit-char-p ch)) (parse-num))
                 ((and (<= (+ pos 4) len) (string= str "true" :start1 pos :end1 (+ pos 4)))
                  (incf pos 4) t)
                 ((and (<= (+ pos 5) len) (string= str "false" :start1 pos :end1 (+ pos 5)))
                  (incf pos 5) nil)
                 ((and (<= (+ pos 4) len) (string= str "null" :start1 pos :end1 (+ pos 4)))
                  (incf pos 4) nil)
                 (t nil)))))
        (ignore-errors (parse-val))))))

(defun cv-jget (alist key &optional default)
  (let ((pair (and (listp alist) (assoc key alist :test #'string-equal))))
    (if pair (cdr pair) default)))

;;; ---------------- Deterministic Seeded PRNG (Portable 32-bit Xorshift) ----------------

(defstruct (cv-rng (:constructor make-cv-rng (state)))
  (state 2463534242 :type (unsigned-byte 32)))

(defun cv-make-rng (seed)
  (let ((s (logand #xFFFFFFFF (if (integerp seed) seed 1))))
    (make-cv-rng (if (zerop s) 2463534242 s))))

(defun cv-rng-next (rng)
  (let ((x (cv-rng-state rng)))
    (declare (type (unsigned-byte 32) x))
    (setf x (logand #xFFFFFFFF (logxor x (logand #xFFFFFFFF (ash x 13)))))
    (setf x (logand #xFFFFFFFF (logxor x (ash x -17))))
    (setf x (logand #xFFFFFFFF (logxor x (logand #xFFFFFFFF (ash x 5)))))
    (setf (cv-rng-state rng) (if (zerop x) 2463534242 x))
    x))

(defun cv-rng-int (rng limit)
  (if (<= limit 1) 0 (mod (cv-rng-next rng) limit)))

(defun cv-shuffle (seq rng)
  "Return a fresh shuffled list copy of SEQ using RNG."
  (let* ((vec (coerce seq 'vector))
         (n (length vec)))
    (loop for i from (1- n) downto 1
          for j = (cv-rng-int rng (1+ i))
          do (rotatef (aref vec i) (aref vec j)))
    (coerce vec 'list)))

(defun cv-hash-string (s)
  (let ((h 2166136261))
    (loop for ch across s
          do (setf h (logand #xFFFFFFFF (* (logxor h (char-code ch)) 16777619))))
    (if (zerop h) 1 h)))

(defun cv-utc-date-string (&optional (ut (get-universal-time)))
  (multiple-value-bind (sec min hr day mon yr)
      (decode-universal-time ut 0)
    (declare (ignore sec min hr))
    (format nil "~4,'0d-~2,'0d-~2,'0d" yr mon day)))

(defun cv-daily-date (raw)
  "RAW when it is a YYYY-MM-DD date no later than today (UTC), else today's date."
  (let ((today (cv-utc-date-string)))
    (if (and (stringp raw)
             (= (length raw) 10)
             (char= (char raw 4) #\-)
             (char= (char raw 7) #\-)
             (every (lambda (i) (digit-char-p (char raw i))) '(0 1 2 3 5 6 8 9))
             (<= 1 (parse-integer raw :start 5 :end 7) 12)
             (<= 1 (parse-integer raw :start 8 :end 10) 31)
             (string<= raw today))
        raw
        today)))

(defun cv-daily-theme-for-date (date-str)
  (let* ((h (cv-hash-string (concatenate 'string "cruciverb-theme-" date-str)))
         (idx (mod h (length *cv-themes*))))
    (nth idx *cv-themes*)))

(defun cv-daily-seed-for-date (date-str size-key)
  (+ 10000 (mod (cv-hash-string (format nil "cruciverb-daily-~a-~a" date-str size-key)) 899999)))

;;; ---------------- Pre-indexed Bitmask Lexicon ----------------

;;; A set of a bucket's words is an integer whose bit I stands for word I: a
;;; domain is narrowed with logand and measured with logcount, which a Lisp
;;; does a machine word at a time.

(defstruct cv-len-bucket
  (length 0 :type fixnum)
  (words #() :type simple-vector)
  (pos-masks nil) ; 2D array (length 26) of integer: the words with that letter there
  (all-ones 0 :type integer)
  (word-to-idx nil)) ; hash-table word -> idx

(defun cv-bits-integer (bv)
  "The integer whose bit I is bit I of the bit vector BV."
  (declare (type simple-bit-vector bv))
  (let ((n (length bv)) (r 0))
    (loop for start from (* 32 (floor (max 0 (1- n)) 32)) downto 0 by 32
          do (let ((w 0))
               (dotimes (k (min 32 (- n start)))
                 (when (= 1 (sbit bv (+ start k)))
                   (setf w (logior w (ash 1 k)))))
               (setf r (logior (ash r 32) w))))
    r))

(defstruct cv-lexicon-index
  (buckets (make-hash-table :test #'eql)) ; length -> cv-len-bucket
  (clues (make-hash-table :test #'equal))) ; word -> (std . clever)

(defvar *cv-index* nil)

(defun cv-build-index ()
  (let ((by-len (make-hash-table :test #'eql))
        (clues (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal)))
    (flet ((add-entry (w std clever)
             (let ((cw (cv-clean-word w)))
               (when (and (>= (length cw) 3) (<= (length cw) 15))
                 (unless (gethash cw clues)
                   (setf (gethash cw clues) (cons std (or clever std))))
                 (unless (gethash cw seen)
                   (setf (gethash cw seen) t)
                   (push cw (gethash (length cw) by-len)))))))
      ;; Add general fill tables
      (dolist (tbl (list *cv-lexicon-3* *cv-lexicon-4* *cv-lexicon-5* *cv-lexicon-6* *cv-lexicon-6-mz* *cv-lexicon-7* *cv-lexicon-7-bz*))
        (dolist (e tbl)
          (add-entry (first e) (second e) (third e))))
      ;; Add theme entries (so they can also cross or fill naturally)
      (dolist (th *cv-themes*)
        (dolist (e (getf th :entries))
          (add-entry (first e) (second e) (third e)))
        (let ((rev (getf th :revealer)))
          (when rev (add-entry (first rev) (second rev) (second rev))))))
    (let ((idx (make-cv-lexicon-index :clues clues)))
      (maphash
       (lambda (len wlist)
         (let* ((sorted (sort (copy-list wlist) #'string<))
                (n (length sorted))
                (vec (coerce sorted 'simple-vector))
                (w2i (make-hash-table :test #'equal :size n))
                (pm (make-array (list len 26))))
           (dotimes (p len)
             (dotimes (c 26)
               (setf (aref pm p c) (make-array n :element-type 'bit :initial-element 0))))
           (dotimes (i n)
             (let ((w (svref vec i)))
               (setf (gethash w w2i) i)
               (dotimes (p len)
                 (let ((ci (- (char-code (char w p)) (char-code #\A))))
                   (when (and (>= ci 0) (< ci 26))
                     (setf (sbit (aref pm p ci) i) 1))))))
           (dotimes (p len)
             (dotimes (c 26)
               (setf (aref pm p c) (cv-bits-integer (aref pm p c)))))
           (setf (gethash len (cv-lexicon-index-buckets idx))
                 (make-cv-len-bucket :length len :words vec :pos-masks pm
                                     :all-ones (1- (ash 1 n)) :word-to-idx w2i))))
       by-len)
      idx)))

(defun cv-get-index ()
  (or *cv-index* (setf *cv-index* (cv-build-index))))

;;; ---------------- Verified Symmetric Grid Mask Library ----------------
;;; Each template is (:id KEY :size N :rows (...) :theme-slots ((r c0 len) ...))
;;; Every Midi (9x9) and Classic (11x11) template is 180-deg symmetric,
;;; single-component connected, 100% checked, all word lengths >= 3, and
;;; every non-theme slot has length 3..6 for ultra-fast CSP solving.

(defparameter *cv-masks-mini*
  (list
   (list :id :mini-open :size 5
         :rows '("....." "....." "....." "....." ".....")
         :theme-slots '((0 0 5) (4 0 5) (2 0 5)))
   (list :id :mini-step1 :size 5
         :rows '("#...." "....." "....." "....." "....#")
         :theme-slots '((1 0 5) (3 0 5)))
   (list :id :mini-step2 :size 5
         :rows '("....#" "....." "....." "....." "#....")
         :theme-slots '((1 0 5) (3 0 5)))
   (list :id :mini-4c :size 5
         :rows '("#...#" "....." "....." "....." "#...#")
         :theme-slots '((1 0 5) (3 0 5)))
   (list :id :mini-pair :size 5
         :rows '("##..." "....." "....." "....." "...##")
         :theme-slots '((1 0 5) (3 0 5)))))

(defparameter *cv-masks-midi*
  (list
   (list :id :m-9-9-9 :size 9
         :rows '("....#...."
                 "....#...."
                 "........."
                 "####....."
                 "........."
                 ".....####"
                 "........."
                 "....#...."
                 "....#....")
         :theme-slots '((2 0 9) (4 0 9) (6 0 9)))
   (list :id :m-9-7-9 :size 9
         :rows '("....#...."
                 "....#...."
                 "........."
                 ".....####"
                 "#.......#"
                 "####....."
                 "........."
                 "....#...."
                 "....#....")
         :theme-slots '((2 0 9) (4 1 7) (6 0 9)))
   (list :id :m-9-5-9 :size 9
         :rows '("....#...."
                 "....#...."
                 "........."
                 "####....."
                 "##.....##"
                 ".....####"
                 "........."
                 "....#...."
                 "....#....")
         :theme-slots '((2 0 9) (4 2 5) (6 0 9)))
   (list :id :m-8-7-8 :size 9
         :rows '("....#...#"
                 "....#...#"
                 "........#"
                 ".....####"
                 "#.......#"
                 "####....."
                 "#........"
                 "#...#...."
                 "#...#....")
         :theme-slots '((2 0 8) (4 1 7) (6 1 8)))
   (list :id :m-8-5-8 :size 9
         :rows '("....#...#"
                 "....#...#"
                 "........#"
                 ".....####"
                 "##.....##"
                 "####....."
                 "#........"
                 "#...#...."
                 "#...#....")
         :theme-slots '((2 0 8) (4 2 5) (6 1 8)))
   (list :id :m-7-7-7 :size 9
         :rows '("...#...##"
                 "...#...##"
                 ".......##"
                 ".....####"
                 "#.......#"
                 "####....."
                 "##......."
                 "##...#..."
                 "##...#...")
         :theme-slots '((2 0 7) (4 1 7) (6 2 7)))
   (list :id :m-7-5-7 :size 9
         :rows '("...#...##"
                 "...#...##"
                 ".......##"
                 ".....####"
                 "##.....##"
                 "####....."
                 "##......."
                 "##...#..."
                 "##...#...")
         :theme-slots '((2 0 7) (4 2 5) (6 2 7)))
   (list :id :m-5-9-5 :size 9
         :rows '("....##..."
                 "....##..."
                 ".....#..."
                 "###......"
                 "........."
                 "......###"
                 "...#....."
                 "...##...."
                 "...##....")
         :theme-slots '((2 0 5) (4 0 9) (6 4 5)))
   (list :id :m-5-7-5 :size 9
         :rows '("....##..."
                 "....##..."
                 ".....#..."
                 "###......"
                 "#.......#"
                 "......###"
                 "...#....."
                 "...##...."
                 "...##....")
         :theme-slots '((2 0 5) (4 1 7) (6 4 5)))
   (list :id :m-5-5-5 :size 9
         :rows '("....##..."
                 "....##..."
                 ".....#..."
                 "###......"
                 "##.....##"
                 "......###"
                 "...#....."
                 "...##...."
                 "...##....")
         :theme-slots '((2 0 5) (4 2 5) (6 4 5)))))

(defparameter *cv-masks-classic*
  (list
   (list :id :c-11-9-11 :size 11
         :rows '("###....#..."
                 "##.....#..."
                 "..........."
                 "....###...."
                 "...#....###"
                 "#.........#"
                 "###....#..."
                 "....###...."
                 "..........."
                 "...#.....##"
                 "...#....###")
         :theme-slots '((2 0 11) (5 1 9) (8 0 11)))
   (list :id :c-10-9-10 :size 11
         :rows '("......#...#"
                 "......#...#"
                 "..........#"
                 "....##....#"
                 "...#....###"
                 "#.........#"
                 "###....#..."
                 "#....##...."
                 "#.........."
                 "#...#......"
                 "#...#......")
         :theme-slots '((2 0 10) (5 1 9) (8 1 10)))
   (list :id :c-9-11-9 :size 11
         :rows '("...#....###"
                 "...#....###"
                 ".........##"
                 "....###...."
                 "###....#..."
                 "..........."
                 "...#....###"
                 "....###...."
                 "##........."
                 "###....#..."
                 "###....#...")
         :theme-slots '((2 0 9) (5 0 11) (8 2 9)))
   (list :id :c-8-11-8 :size 11
         :rows '("....#...###"
                 "....#...###"
                 "........###"
                 ".....##...."
                 "###....#..."
                 "..........."
                 "...#....###"
                 "....##....."
                 "###........"
                 "###...#...."
                 "###...#....")
         :theme-slots '((2 0 8) (5 0 11) (8 3 8)))
   (list :id :c-7-11-7 :size 11
         :rows '("###....#..."
                 "###....#..."
                 ".......#..."
                 "....###...#"
                 "...#....###"
                 "..........."
                 "###....#..."
                 "#...###...."
                 "...#......."
                 "...#....###"
                 "...#....###")
         :theme-slots '((2 0 7) (5 0 11) (8 4 7)))
   (list :id :c-7-9-7 :size 11
         :rows '("###....#..."
                 "###....#..."
                 ".......#..."
                 "....###...."
                 "...#....###"
                 "#.........#"
                 "###....#..."
                 "....###...."
                 "...#......."
                 "...#....###"
                 "...#....###")
         :theme-slots '((2 0 7) (5 1 9) (8 4 7)))
   (list :id :c-10-7-10 :size 11
         :rows '("....#.....#"
                 "....#.....#"
                 "..........#"
                 ".....##...#"
                 "...#....###"
                 "##.......##"
                 "###....#..."
                 "#...##....."
                 "#.........."
                 "#.....#...."
                 "#.....#....")
         :theme-slots '((2 0 10) (5 2 7) (8 1 10)))
   (list :id :c-6-9-6 :size 11
         :rows '("......#...."
                 "......#...."
                 "......#...."
                 "....##....."
                 "###....#..."
                 "#.........#"
                 "...#....###"
                 ".....##...."
                 "....#......"
                 "....#......"
                 "....#......")
         :theme-slots '((2 0 6) (5 1 9) (8 5 6)))
   (list :id :c-6-7-6 :size 11
         :rows '("......##..."
                 "......#...."
                 "......#...."
                 "....##....."
                 "###....#..."
                 "##.......##"
                 "...#....###"
                 ".....##...."
                 "....#......"
                 "....#......"
                 "...##......")
         :theme-slots '((2 0 6) (5 2 7) (8 5 6)))))

;;; ---------------- Slot Extraction & CSP Solver ----------------

(defstruct cv-slot
  (id 0 :type fixnum)
  (dir :across)
  (row 0 :type fixnum)
  (col 0 :type fixnum)
  (len 0 :type fixnum)
  (num 0 :type fixnum)
  (theme-p nil)
  (crossings nil) ; list of (my-pos other-slot-id other-pos)
  (fixed-word nil))

(defun cv-parse-mask-slots (rows theme-slots)
  "Extract numbered Across and Down cv-slot structs and black-grid array from ROWS."
  (let* ((n (length rows))
         (black (make-array (list n n) :initial-element nil))
         (cell-num (make-array (list n n) :initial-element 0))
         (across-at (make-array (list n n) :initial-element nil))
         (down-at (make-array (list n n) :initial-element nil))
         (slots nil)
         (next-id 0)
         (next-num 0))
    (loop for r from 0 below n
          for row in rows
          do (loop for c from 0 below n
                   do (setf (aref black r c) (char= (char row c) #\#))))
    ;; Number cells in standard crossword reading order
    (dotimes (r n)
      (dotimes (c n)
        (unless (aref black r c)
          (let ((starts-a (and (or (zerop c) (aref black r (1- c)))
                               (< (1+ c) n) (not (aref black r (1+ c)))))
                (starts-d (and (or (zerop r) (aref black (1- r) c))
                               (< (1+ r) n) (not (aref black (1+ r) c)))))
            (when (or starts-a starts-d)
              (incf next-num)
              (setf (aref cell-num r c) next-num))
            (when starts-a
              (let ((c2 c))
                (loop while (and (< c2 n) (not (aref black r c2))) do (incf c2))
                (let* ((len (- c2 c))
                       (is-th (not (null (member (list r c len) theme-slots :test #'equal))))
                       (sl (make-cv-slot :id next-id :dir :across :row r :col c
                                         :len len :num next-num :theme-p is-th)))
                  (incf next-id)
                  (push sl slots)
                  (loop for cc from c below c2
                        do (setf (aref across-at r cc) (cons (cv-slot-id sl) (- cc c)))))))
            (when starts-d
              (let ((r2 r))
                (loop while (and (< r2 n) (not (aref black r2 c))) do (incf r2))
                (let* ((len (- r2 r))
                       (sl (make-cv-slot :id next-id :dir :down :row r :col c
                                         :len len :num next-num :theme-p nil)))
                  (incf next-id)
                  (push sl slots)
                  (loop for rr from r below r2
                        do (setf (aref down-at rr c) (cons (cv-slot-id sl) (- rr r)))))))))))
    (let ((svec (coerce (nreverse slots) 'simple-vector)))
      ;; Wire crossings
      (dotimes (r n)
        (dotimes (c n)
          (unless (aref black r c)
            (let ((a (aref across-at r c))
                  (d (aref down-at r c)))
              (when (and a d)
                (push (list (cdr a) (car d) (cdr d)) (cv-slot-crossings (svref svec (car a))))
                (push (list (cdr d) (car a) (cdr a)) (cv-slot-crossings (svref svec (car d)))))))))
      (values black cell-num svec))))

(defun cv-domain-sample (dom n rng &optional (limit 48))
  "Up to LIMIT of the set bits of DOM, a set of N candidates (an integer, bit I
for candidate I), shuffled: from a seeded random offset upwards, then from 0 up
to the offset.  The same draws and the same order as when a domain was a bit
vector of length N, which a puzzle's seed depends on."
  (declare (type integer dom) (type fixnum n limit))
  (let ((start (if (> n 1) (cv-rng-int rng n) 0))
        (out nil)
        (cnt 0))
    (flet ((take (bits base)
             ;; the set bits of BITS, lowest first, as BASE plus their place
             (loop while (and (plusp bits) (< cnt limit))
                   do (push (+ base (1- (integer-length (logand bits (- bits))))) out)
                      (incf cnt)
                      (setf bits (logand bits (1- bits))))))
      (take (ash dom (- start)) start)
      (when (> start 0)
        (take (ldb (byte start 0) dom) 0)))
    (if (> (length out) 1) (cv-shuffle out rng) out)))

(defun cv-solve-slots (svec fixed-alist rng &key (max-nodes 1400))
  "Solve all slots in SVEC using MRV + bitmask forward checking + duplicate exclusion.
FIXED-ALIST maps slot-id -> uppercase word string.
Returns a vector of assigned words (same length as SVEC), or NIL if unsolvable within budget."
  (let* ((idx (cv-get-index))
         (buckets (cv-lexicon-index-buckets idx))
         (ns (length svec))
         (assigned (make-array ns :initial-element nil))
         (domains (make-array ns :initial-element 0))
         ;; each domain's size, kept beside it: MRV reads every unassigned
         ;; slot's at every node, and few of them change from node to node
         (counts (make-array ns :initial-element 0))
         (used (make-hash-table :test #'equal))
         (nodes 0))
    ;; Initialize domains for non-fixed slots
    (dotimes (i ns)
      (let* ((sl (svref svec i))
             (fix (cdr (assoc i fixed-alist))))
        (if fix
            (progn
              (when (or (/= (length fix) (cv-slot-len sl))
                        (gethash fix used))
                (return-from cv-solve-slots nil))
              (setf (aref assigned i) fix
                    (gethash fix used) t))
            (let ((bkt (gethash (cv-slot-len sl) buckets)))
              (unless bkt (return-from cv-solve-slots nil))
              (setf (aref domains i) (cv-len-bucket-all-ones bkt)
                    (aref counts i) (length (cv-len-bucket-words bkt)))))))
    ;; Propagate constraints from pre-placed (theme) slots
    (dotimes (i ns)
      (let ((w (aref assigned i)))
        (when w
          (dolist (cr (cv-slot-crossings (svref svec i)))
            (destructuring-bind (p1 other p2) cr
              (let ((ch (char w p1)))
                (if (aref assigned other)
                    (unless (char= (char (aref assigned other) p2) ch)
                      (return-from cv-solve-slots nil))
                    (let* ((obkt (gethash (cv-slot-len (svref svec other)) buckets))
                           (ci (- (char-code ch) (char-code #\A)))
                           (mask (aref (cv-len-bucket-pos-masks obkt) p2 ci)))
                      (setf (aref domains other) (logand (aref domains other) mask)
                            (aref counts other) (logcount (aref domains other)))
                      (when (zerop (aref counts other))
                        (return-from cv-solve-slots nil))))))))))
    ;; Recursive MRV + forward-checking search
    (labels
        ((search-step ()
           (incf nodes)
           (when (> nodes max-nodes) (return-from search-step nil))
           ;; Pick unassigned slot with minimum live domain size (MRV)
           (let ((best -1) (best-cnt most-positive-fixnum))
             (dotimes (i ns)
               (unless (aref assigned i)
                 (let ((c (aref counts i)))
                   (when (zerop c) (return-from search-step nil))
                   (when (< c best-cnt)
                     (setf best i best-cnt c)
                     (when (= c 1) (return))))))
             (when (= best -1) (return-from search-step t)) ; all slots assigned!
             (let* ((sl (svref svec best))
                    (bkt (gethash (cv-slot-len sl) buckets))
                    (wvec (cv-len-bucket-words bkt))
                    (cands (cv-domain-sample (aref domains best) (length wvec) rng 48)))
               (dolist (wi cands nil)
                 (let ((word (svref wvec wi)))
                   (unless (gethash word used)
                     ;; Forward-check every unassigned crossing neighbor
                     (let ((saved nil) (ok t))
                       (dolist (cr (cv-slot-crossings sl))
                         (destructuring-bind (p1 other p2) cr
                           (unless (aref assigned other)
                             (let* ((obkt (gethash (cv-slot-len (svref svec other)) buckets))
                                    (ci (- (char-code (char word p1)) (char-code #\A)))
                                    (mask (aref (cv-len-bucket-pos-masks obkt) p2 ci))
                                    (old-dom (aref domains other))
                                    (new-dom (logand old-dom mask)))
                               (if (zerop new-dom)
                                   (progn (setf ok nil) (return))
                                   (progn
                                     (push (list* other old-dom (aref counts other)) saved)
                                     (setf (aref domains other) new-dom
                                           (aref counts other) (logcount new-dom))))))))
                       (when ok
                         (setf (aref assigned best) word
                               (gethash word used) t)
                         (when (search-step)
                           (return-from search-step t))
                         (remhash word used)
                         (setf (aref assigned best) nil))
                       ;; Restore saved neighbor domains
                       (dolist (entry saved)
                         (setf (aref domains (first entry)) (second entry)
                               (aref counts (first entry)) (cddr entry)))))))))))
      (when (search-step) assigned))))

;;; ---------------- Hard Invariant Validator ----------------

(defun cv-validate-puzzle (puzzle)
  "Validate all hard crossword invariants on PUZZLE plist.
Returns (:ok t) or (:ok nil :errors (...))."
  (let* ((size (getf puzzle :size))
         (grid (getf puzzle :solution)) ; vector of strings (# or A-Z)
         (across (getf puzzle :across))
         (down (getf puzzle :down))
         (errors nil))
    (unless (and (integerp size) (>= size 5) (= (length grid) size))
      (push "Invalid grid dimensions" errors))
    (when (null errors)
      ;; 1. 180-deg rotational symmetry for Midi/Classic (size >= 9)
      (when (>= size 9)
        (dotimes (r size)
          (dotimes (c size)
            (let ((b1 (char= (char (aref grid r) c) #\#))
                  (b2 (char= (char (aref grid (- size 1 r)) (- size 1 c)) #\#)))
              (unless (eq b1 b2)
                (push (format nil "Asymmetry at (~d,~d)" r c) errors))))))
      ;; 2. Every white square checked both ways + single connected component
      (let ((a-cov (make-array (list size size) :initial-element nil))
            (d-cov (make-array (list size size) :initial-element nil))
            (whites 0) (start nil)
            (seen-words (make-hash-table :test #'equal)))
        (dotimes (r size)
          (dotimes (c size)
            (let ((ch (char (aref grid r) c)))
              (unless (char= ch #\#)
                (incf whites)
                (unless start (setf start (cons r c)))
                (unless (and (char>= ch #\A) (char<= ch #\Z))
                  (push (format nil "Bad char ~s at (~d,~d)" ch r c) errors))))))
        ;; Verify every Across entry
        (dolist (e across)
          (let ((ans (getf e :answer))
                (clue (getf e :clue))
                (r (getf e :row))
                (c (getf e :col)))
            (when (< (length ans) 3)
              (push (format nil "Short across ~a" ans) errors))
            (when (or (null clue) (zerop (length clue)))
              (push (format nil "Missing clue for ~a" ans) errors))
            (if (gethash ans seen-words)
                (push (format nil "Duplicate word ~a" ans) errors)
                (setf (gethash ans seen-words) t))
            (dotimes (k (length ans))
              (setf (aref a-cov r (+ c k)) t)
              (unless (char= (char (aref grid r) (+ c k)) (char ans k))
                (push (format nil "Across mismatch ~a" ans) errors)))))
        ;; Verify every Down entry
        (dolist (e down)
          (let ((ans (getf e :answer))
                (clue (getf e :clue))
                (r (getf e :row))
                (c (getf e :col)))
            (when (< (length ans) 3)
              (push (format nil "Short down ~a" ans) errors))
            (when (or (null clue) (zerop (length clue)))
              (push (format nil "Missing clue for ~a" ans) errors))
            (if (gethash ans seen-words)
                (push (format nil "Duplicate word ~a" ans) errors)
                (setf (gethash ans seen-words) t))
            (dotimes (k (length ans))
              (setf (aref d-cov (+ r k) c) t)
              (unless (char= (char (aref grid (+ r k)) c) (char ans k))
                (push (format nil "Down mismatch ~a" ans) errors)))))
        ;; Check 100% checked squares
        (dotimes (r size)
          (dotimes (c size)
            (unless (char= (char (aref grid r) c) #\#)
              (unless (and (aref a-cov r c) (aref d-cov r c))
                (push (format nil "Unchecked square (~d,~d)" r c) errors)))))
        ;; BFS single connected component
        (when start
          (let ((vis (make-array (list size size) :initial-element nil))
                (q (list start))
                (visited 0))
            (setf (aref vis (car start) (cdr start)) t)
            (loop while q do
              (let* ((cur (pop q)) (r (car cur)) (c (cdr cur)))
                (incf visited)
                (dolist (d '((-1 . 0) (1 . 0) (0 . -1) (0 . 1)))
                  (let ((nr (+ r (car d))) (nc (+ c (cdr d))))
                    (when (and (>= nr 0) (< nr size) (>= nc 0) (< nc size)
                               (not (char= (char (aref grid nr) nc) #\#))
                               (not (aref vis nr nc)))
                      (setf (aref vis nr nc) t)
                      (push (cons nr nc) q))))))
            (unless (= visited whites)
              (push (format nil "Disconnected grid: ~d/~d reachable" visited whites) errors))))))
    (if errors
        (list :ok nil :errors (nreverse errors))
        (list :ok t))))

;;; ---------------- Puzzle Assembly & High-Level Generators ----------------

(defun cv-clue-for-word (word theme clue-style custom-clues)
  (let* ((cc (and custom-clues (cdr (assoc word custom-clues :test #'string=))))
         (te (and theme (find word (getf theme :entries) :key #'first :test #'string=)))
         (rev (and theme (getf theme :revealer)))
         (idx (cv-get-index))
         (pair (gethash word (cv-lexicon-index-clues idx)))
         (clever? (string-equal (string (or clue-style "standard")) "clever")))
    (cond
      ((and cc (plusp (length cc))) cc)
      ((and rev (string= word (first rev))) (second rev))
      (te (if (and clever? (third te)) (third te) (second te)))
      (pair (if clever? (cdr pair) (car pair)))
      (t "Crossword entry"))))

(defun cv-puzzle-with-clue-style (puz clue-style)
  "Themed puzzle PUZ as cv-generate-themed-puzzle makes it with CLUE-STYLE: the
same grid and seed, each entry clued in that style."
  (let ((style (if (string-equal (string (or clue-style "standard")) "clever") "clever" "standard"))
        (theme (cv-find-theme (getf puz :theme-id))))
    (if (string= style (getf puz :clue-style))
        puz
        (flet ((reclue (entries)
                 (mapcar (lambda (e)
                           (let ((clue (cv-clue-for-word (getf e :answer) theme style nil))
                                 (copy (copy-list e)))
                             (setf (getf copy :clue)
                                   (if (getf e :theme) (concatenate 'string "★ " clue) clue))
                             copy))
                         entries)))
          (let ((new (copy-list puz)))
            (setf (getf new :clue-style) style
                  (getf new :across) (reclue (getf puz :across))
                  (getf new :down) (reclue (getf puz :down)))
            new)))))

(defun cv-assemble-puzzle (mask black cell-num svec assigned &key title subtitle theme-id
                                                                mode size-label seed clue-style
                                                                date-str custom-clues custom-words
                                                                notice words)
  (declare (ignore black))
  (let* ((n (getf mask :size))
         (sol (make-array n))
         (nums (make-array n))
         (shaded nil)
         (across nil)
         (down nil)
         (theme (and theme-id (cv-find-theme theme-id))))
    (dotimes (r n)
      (setf (aref sol r) (make-string n :initial-element #\#))
      (let ((row-nums (make-array n :initial-element 0)))
        (dotimes (c n) (setf (aref row-nums c) (aref cell-num r c)))
        (setf (aref nums r) row-nums)))
    ;; Write solved letters into grid and collect Across/Down clues
    (dotimes (i (length svec))
      (let* ((sl (svref svec i))
             (w (aref assigned i))
             (r (cv-slot-row sl))
             (c (cv-slot-col sl))
             (is-custom (and custom-words (member w custom-words :test #'string=)))
             (is-theme (or is-custom
                           (and (cv-slot-theme-p sl)
                                (or (and theme (find w (getf theme :entries) :key #'first :test #'string=))
                                    (and theme (getf theme :revealer) (string= w (first (getf theme :revealer))))))))
             (raw-clue (cv-clue-for-word w theme clue-style custom-clues))
             (final-clue (if is-theme (concatenate 'string "★ " raw-clue) raw-clue))
             (entry (list :num (cv-slot-num sl) :row r :col c :len (cv-slot-len sl)
                          :answer w :clue final-clue :theme is-theme)))
        (dotimes (k (cv-slot-len sl))
          (let ((rr (if (eq (cv-slot-dir sl) :across) r (+ r k)))
                (cc (if (eq (cv-slot-dir sl) :across) (+ c k) c)))
            (setf (char (aref sol rr) cc) (char w k))
            (when is-theme
              (pushnew (list rr cc) shaded :test #'equal))))
        (if (eq (cv-slot-dir sl) :across)
            (push entry across)
            (push entry down))))
    (setf across (sort across #'< :key (lambda (e) (getf e :num))))
    (setf down (sort down #'< :key (lambda (e) (getf e :num))))
    (let ((puz (list :id (format nil "~a-~a-~d-~d" (or mode "themed") (or theme-id "custom") n (or seed 1))
                     :title title
                     :subtitle subtitle
                     :theme-id (or theme-id "custom")
                     :mode (or mode "themed")
                     :size n
                     :size-label (or size-label (ecase n (5 "Mini 5×5") (9 "Midi 9×9") (11 "Classic 11×11")))
                     :seed (or seed 1)
                     :clue-style (if (string-equal (string (or clue-style "standard")) "clever") "clever" "standard")
                     :date (or date-str "")
                     :solution sol
                     :numbers nums
                     :shaded (nreverse shaded)
                     :across across
                     :down down
                     :notice (or notice "")
                     ;; a custom puzzle's (word . clue) request, in order, so a share
                     ;; link can weave the same grid again
                     :words words)))
      puz)))

(defun cv-theme-words-by-length (theme)
  "Group clean theme entry words by length."
  (let ((ht (make-hash-table :test #'eql)))
    (dolist (e (getf theme :entries))
      (let ((w (cv-clean-word (first e))))
        (when (and (>= (length w) 3) (<= (length w) 11))
          (pushnew w (gethash (length w) ht) :test #'string=))))
    (let ((rev (getf theme :revealer)))
      (when rev
        (let ((w (cv-clean-word (first rev))))
          (when (and (>= (length w) 3) (<= (length w) 11))
            (pushnew w (gethash (length w) ht) :test #'string=)))))
    ht))

(defun cv-pick-theme-assignments (mask svec by-len rng &optional (want 2))
  "Pick up to WANT non-duplicate theme words matching MASK's theme-slots lengths."
  (declare (ignore mask))
  (let* ((th-sids (cv-shuffle
                   (loop for i from 0 below (length svec)
                         when (cv-slot-theme-p (svref svec i)) collect i)
                   rng))
         (used nil)
         (assigns nil))
    (dolist (sid th-sids)
      (when (< (length assigns) want)
        (let* ((len (cv-slot-len (svref svec sid)))
               (pool (remove-if (lambda (w) (member w used :test #'string=))
                                (gethash len by-len))))
          (when pool
            (let ((pick (nth (cv-rng-int rng (length pool)) pool)))
              (push pick used)
              (push (cons sid pick) assigns))))))
    (when (>= (length assigns) want)
      (nreverse assigns))))

(defun cv-mask-list-for-size (size)
  (cond
    ((<= size 5) *cv-masks-mini*)
    ((<= size 9) *cv-masks-midi*)
    (t *cv-masks-classic*)))

(defun cv-mask-theme-score (mask by-len)
  "Count how many theme-slots in MASK have available theme words in BY-LEN."
  (let ((used (make-hash-table :test #'eql))
        (hits 0))
    (dolist (ts (getf mask :theme-slots) hits)
      (let* ((len (third ts))
             (avail (length (gethash len by-len)))
             (taken (gethash len used 0)))
        (when (> avail taken)
          (incf hits)
          (setf (gethash len used) (1+ taken)))))))

(defun cv-generate-themed-puzzle (&key (theme-id "lisp") (size 9) (seed 1)
                                       (clue-style "standard") (mode "themed")
                                       (date-str "") title-override)
  "Generate a validated themed crossword for THEME-ID, SIZE (5, 9, or 11), and SEED."
  (let* ((norm-size (cond ((<= size 5) 5) ((<= size 9) 9) (t 11)))
         (theme (cv-find-theme theme-id))
         (tid (getf theme :id))
         (by-len (cv-theme-words-by-length theme))
         (rng (cv-make-rng (+ (* seed 2654435761) (cv-hash-string tid) (* norm-size 97))))
         (shuffled-masks (cv-shuffle (cv-mask-list-for-size norm-size) rng))
         (masks (stable-sort (copy-list shuffled-masks) #'>
                             :key (lambda (m) (cv-mask-theme-score m by-len))))
         (passes (if (= norm-size 5) '(2 1 0) '(3 2 1 0)))
         (title (or title-override
                    (if (string= mode "daily")
                        (format nil "Daily ~a — ~a"
                                (if (= norm-size 5) "Mini" "Themed")
                                (getf theme :title))
                        (getf theme :title))))
         (subtitle (getf theme :subtitle)))
    (dolist (pass passes)
      (dolist (mask masks)
        (when (or (zerop pass) (>= (cv-mask-theme-score mask by-len) pass))
          (multiple-value-bind (black cell-num svec)
              (cv-parse-mask-slots (getf mask :rows) (getf mask :theme-slots))
            (dotimes (attempt (if (zerop pass) 4 6))
              (let* ((assigns (if (zerop pass)
                                  nil
                                  (cv-pick-theme-assignments mask svec by-len rng pass))))
                (when (or (zerop pass) assigns)
                  (let ((sol (cv-solve-slots svec assigns rng :max-nodes (if (= norm-size 5) 1800 1000))))
                    (when sol
                      (let ((puz (cv-assemble-puzzle
                                  mask black cell-num svec sol
                                  :title title :subtitle subtitle :theme-id tid
                                  :mode mode :seed seed :clue-style clue-style
                                  :date-str date-str)))
                        (when (getf (cv-validate-puzzle puz) :ok)
                          (return-from cv-generate-themed-puzzle puz))))))))))))
    (error "Could not generate puzzle for ~a size ~d seed ~d" tid norm-size seed)))

(defun cv-sanitize-text (s &optional (max-len 120))
  "Strip HTML angle brackets and control chars, trim, and cap length."
  (let* ((raw (string-trim '(#\Space #\Tab #\Newline #\Return) (or s "")))
         (out (make-string-output-stream)))
    (loop for ch across raw
          for code = (char-code ch)
          for count from 0
          when (and (< count max-len) (>= code 32)
                    (not (member ch '(#\< #\>))))
            do (write-char ch out))
    (get-output-stream-string out)))

(defun cv-generate-custom-puzzle (word-clue-pairs &key (size 9) (seed 1) (clue-style "standard"))
  "Weave 1..3 user-supplied (word . optional-clue) pairs into a live solvable crossword."
  (let ((cleaned nil)
        (custom-clues nil)
        (rejected nil))
    (dolist (wc word-clue-pairs)
      (let ((w (cv-clean-word (car wc)))
            (cl (cv-sanitize-text (cdr wc) 110)))
        (cond
          ((zerop (length w)) nil)
          ((or (< (length w) 3) (> (length w) 11))
           (push (format nil "~a (must be 3-11 letters)" w) rejected))
          ((member w cleaned :test #'string=) nil)
          ((< (length cleaned) 3)
           (push w cleaned)
           (push (cons w (if (plusp (length cl)) cl "Custom theme entry")) custom-clues)))))
    (setf cleaned (nreverse cleaned))
    (when (null cleaned)
      (return-from cv-generate-custom-puzzle
        (cv-generate-themed-puzzle
         :theme-id "lisp" :size size :seed seed :clue-style clue-style :mode "themed")))
    ;; Choose minimum grid size that accommodates the longest custom word
    (let* ((max-w (reduce #'max cleaned :key #'length))
           (eff-size (cond ((> max-w 9) 11)
                           ((and (<= size 5) (<= max-w 5)) 5)
                           ((<= size 9) 9)
                           (t 11)))
           (rng (cv-make-rng (+ (* seed 1315423911) (cv-hash-string (first cleaned)))))
           (raw-masks (append (cv-mask-list-for-size eff-size)
                              (when (= eff-size 9) *cv-masks-classic*)))
           (all-masks (stable-sort (copy-list raw-masks) #'>
                                   :key (lambda (m)
                                          (count-if (lambda (w)
                                                      (member (length w) (getf m :theme-slots) :key #'third))
                                                    cleaned)))))
      ;; Try placing all custom words, then subsets if an exotic word can't interlock
      (labels
          ((try-words (wlist)
             (dolist (mask all-masks)
               (multiple-value-bind (black cell-num svec)
                   (cv-parse-mask-slots (getf mask :rows) (getf mask :theme-slots))
                 ;; Match each word in wlist to a distinct slot of matching length (prefer theme slots)
                 (let ((used-sids nil) (assigns nil) (all-fit t))
                   (dolist (w wlist)
                     (let ((cand-sid
                             (or (loop for i from 0 below (length svec)
                                       when (and (cv-slot-theme-p (svref svec i))
                                                 (= (cv-slot-len (svref svec i)) (length w))
                                                 (not (member i used-sids)))
                                         return i)
                                 (loop for i from 0 below (length svec)
                                       when (and (= (cv-slot-len (svref svec i)) (length w))
                                                 (not (member i used-sids)))
                                         return i))))
                       (if cand-sid
                           (progn (push cand-sid used-sids) (push (cons cand-sid w) assigns))
                           (progn (setf all-fit nil) (return)))))
                   (when all-fit
                     (dotimes (att 5)
                       (let ((sol (cv-solve-slots svec assigns rng :max-nodes 1800)))
                         (when sol
                           (let* ((dropped (set-difference cleaned wlist :test #'string=))
                                  (msg (cond
                                         (dropped
                                          (format nil "Interlocked ~{~a~^, ~}. Could not cross ~{~a~^, ~} with English fill."
                                                  wlist dropped))
                                         (rejected
                                          (format nil "Skipped invalid entries: ~{~a~^, ~}." (nreverse rejected)))
                                         (t (format nil "Custom theme woven with ~{~a~^, ~}!" wlist))))
                                  (puz (cv-assemble-puzzle
                                        mask black cell-num svec sol
                                        :title "Custom Theme"
                                        :subtitle (format nil "Woven around ~{~a~^ · ~}" wlist)
                                        :theme-id "custom" :mode "custom"
                                        :seed seed :clue-style clue-style
                                        :custom-clues custom-clues :custom-words wlist
                                        :notice msg
                                        :words (mapcar (lambda (w) (assoc w custom-clues :test #'string=))
                                                       cleaned))))
                             (when (getf (cv-validate-puzzle puz) :ok)
                               (return-from try-words puz))))))))))))
        (or (try-words cleaned)
            (when (> (length cleaned) 1)
              (or (try-words (list (first cleaned) (second cleaned)))
                  (try-words (list (first cleaned)))))
            ;; Graceful fallback if rare un-crossable string (e.g. QZXWVJ)
            (let ((fb (cv-generate-themed-puzzle :theme-id "lisp" :size eff-size :seed seed
                                                 :clue-style clue-style :mode "themed")))
              (setf (getf fb :notice)
                    (format nil "Could not interlock ~{~a~^, ~} with valid English crossings — loaded a fresh themed puzzle instead."
                            cleaned))
              fb))))))

(defun cv-generate-daily-mini (&optional (date-str (cv-utc-date-string)))
  (let ((th (cv-daily-theme-for-date date-str))
        (seed (cv-daily-seed-for-date date-str :mini)))
    (cv-generate-themed-puzzle :theme-id (getf th :id) :size 5 :seed seed
                               :clue-style "standard" :mode "daily"
                               :date-str date-str)))

(defun cv-generate-daily-themed (&optional (date-str (cv-utc-date-string)))
  (let ((th (cv-daily-theme-for-date date-str))
        (seed (cv-daily-seed-for-date date-str :themed)))
    (cv-generate-themed-puzzle :theme-id (getf th :id) :size 9 :seed seed
                               :clue-style "standard" :mode "daily"
                               :date-str date-str)))

;;; ---------------- Serialization & .ipuz v2 Export ----------------

(defun cv-puzzle-to-json-obj (puz)
  (let* ((n (getf puz :size))
         (sol (getf puz :solution))
         (nums (getf puz :numbers))
         (shaded (getf puz :shaded)))
    (list :obj
          "id" (getf puz :id)
          "title" (getf puz :title)
          "subtitle" (getf puz :subtitle)
          "themeId" (getf puz :theme-id)
          "mode" (getf puz :mode)
          "size" n
          "sizeLabel" (getf puz :size-label)
          "seed" (getf puz :seed)
          "clueStyle" (getf puz :clue-style)
          "date" (getf puz :date)
          "notice" (getf puz :notice)
          "words" (if (getf puz :words)
                      (cons :arr (mapcar (lambda (wc) (list :obj "word" (car wc) "clue" (cdr wc)))
                                         (getf puz :words)))
                      :empty-array)
          "solution" (cons :arr (loop for r below n collect (aref sol r)))
          "numbers" (cons :arr (loop for r below n
                                      collect (cons :arr (coerce (aref nums r) 'list))))
          "shaded" (if shaded
                       (cons :arr (mapcar (lambda (rc) (list :arr (first rc) (second rc))) shaded))
                       :empty-array)
          "across" (cons :arr (mapcar (lambda (e)
                                        (list :obj "num" (getf e :num) "row" (getf e :row)
                                              "col" (getf e :col) "len" (getf e :len)
                                              "answer" (getf e :answer) "clue" (getf e :clue)
                                              "theme" (if (getf e :theme) :true :false)))
                                      (getf puz :across)))
          "down" (cons :arr (mapcar (lambda (e)
                                      (list :obj "num" (getf e :num) "row" (getf e :row)
                                            "col" (getf e :col) "len" (getf e :len)
                                            "answer" (getf e :answer) "clue" (getf e :clue)
                                            "theme" (if (getf e :theme) :true :false)))
                                    (getf puz :down))))))

(defun cv-puzzle-to-json (puz)
  (cv-json-encode (cv-puzzle-to-json-obj puz)))

(defun cv-puzzle-to-ipuz (puz)
  "Export PUZZLE as a valid JSON .ipuz v2 crossword string."
  (let* ((n (getf puz :size))
         (sol (getf puz :solution))
         (nums (getf puz :numbers))
         (shaded (getf puz :shaded))
         (puz-rows
           (loop for r below n
                 collect (cons :arr
                               (loop for c below n
                                     for ch = (char (aref sol r) c)
                                     for num = (aref (aref nums r) c)
                                     for sh = (member (list r c) shaded :test #'equal)
                                     collect (cond
                                               ((char= ch #\#) "#")
                                               (sh (list :obj "cell" num
                                                         "style" (list :obj "shapebg" "circle")))
                                               (t num))))))
         (sol-rows
           (loop for r below n
                 collect (cons :arr
                               (loop for c below n
                                     for ch = (char (aref sol r) c)
                                     collect (if (char= ch #\#) "#" (string ch)))))))
    (cv-json-encode
     (list :obj
           "version" "http://ipuz.org/v2"
           "kind" (list :arr "http://ipuz.org/crossword#1")
           "title" (getf puz :title)
           "author" "Cruciverb (Genworks International)"
           "copyright" "AGPL-3.0-or-later"
           "notes" (format nil "~a · Seed ~d · ~a"
                           (getf puz :subtitle) (getf puz :seed) (getf puz :size-label))
           "dimensions" (list :obj "width" n "height" n)
           "puzzle" (cons :arr puz-rows)
           "solution" (cons :arr sol-rows)
           "clues" (list :obj
                         "Across" (cons :arr (mapcar (lambda (e) (list :arr (getf e :num) (getf e :clue)))
                                                     (getf puz :across)))
                         "Down" (cons :arr (mapcar (lambda (e) (list :arr (getf e :num) (getf e :clue)))
                                                   (getf puz :down))))))))

(defun cv-themes-catalog-json ()
  (cons :arr
        (mapcar (lambda (th)
                  (list :obj
                        "id" (getf th :id)
                        "title" (getf th :title)
                        "subtitle" (getf th :subtitle)
                        "badge" (getf th :badge)
                        "count" (length (getf th :entries))))
                *cv-themes*)))
