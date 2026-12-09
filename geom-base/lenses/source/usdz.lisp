;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :geom-base)

;;
;; Pure Common Lisp USDZ archive writer and structural verifier.
;;
;; Per the OpenUSD USDZ specification:
;;   - Standard uncompressed, unencrypted ZIP archive (compression method 0 = STORE).
;;   - First entry is the default USD layer (e.g. "scene.usda").
;;   - Every entry's raw payload begins on an exact 64-byte boundary from byte 0
;;     of the archive, achieved via a ZIP local-file-header extra field using the
;;     0x1986 alignment tag.
;;   - Standard IEEE 802.3 CRC-32 checksum per entry.
;;

(defconstant +usdz-alignment+ 64)
(defconstant +usdz-extra-field-id+ #x1986)

(defparameter *usdz-crc32-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (i 256 table)
      (let ((c i))
        (dotimes (bit 8)
          (declare (ignorable bit))
          (if (logbitp 0 c)
              (setq c (logxor #xEDB88320 (ash c -1)))
              (setq c (ash c -1))))
        (setf (aref table i) c))))
  "Lookup table for IEEE 802.3 CRC-32 checksums.")

(defun usdz-crc32 (octets)
  "Return the unsigned 32-bit IEEE 802.3 CRC-32 of OCTETS."
  (declare (optimize (speed 3) (safety 1)))
  (let ((crc #xFFFFFFFF)
        (table *usdz-crc32-table*)
        (len (length octets)))
    (declare (type (unsigned-byte 32) crc)
             (type (simple-array (unsigned-byte 32) (256)) table)
             (type fixnum len))
    (if (typep octets '(simple-array (unsigned-byte 8) (*)))
        (locally (declare (type (simple-array (unsigned-byte 8) (*)) octets))
          (dotimes (i len)
            (let ((b (aref octets i)))
              (setq crc (logxor (ash crc -8)
                                (aref table (logand (logxor crc b) #xFF)))))))
        (dotimes (i len)
          (let ((b (aref octets i)))
            (setq crc (logxor (ash crc -8)
                              (aref table (logand (logxor crc b) #xFF)))))))
    (logxor crc #xFFFFFFFF)))

(declaim (inline %usdz-put-u16 %usdz-put-u32 %usdz-put-bytes))

(defun %usdz-put-u16 (buf pos val)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum pos)
           (type (unsigned-byte 16) val))
  (setf (aref buf pos)       (logand val #xFF)
        (aref buf (+ pos 1)) (logand (ash val -8) #xFF))
  (+ pos 2))

(defun %usdz-put-u32 (buf pos val)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum pos)
           (type (unsigned-byte 32) val))
  (setf (aref buf pos)       (logand val #xFF)
        (aref buf (+ pos 1)) (logand (ash val -8) #xFF)
        (aref buf (+ pos 2)) (logand (ash val -16) #xFF)
        (aref buf (+ pos 3)) (logand (ash val -24) #xFF))
  (+ pos 4))

(defun %usdz-put-bytes (buf pos bytes)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum pos))
  (replace buf bytes :start1 pos)
  (+ pos (length bytes)))

(defun usdz-read-u16 (octets offset)
  (logior (aref octets offset)
          (ash (aref octets (+ offset 1)) 8)))

(defun usdz-read-u32 (octets offset)
  (logior (aref octets offset)
          (ash (aref octets (+ offset 1)) 8)
          (ash (aref octets (+ offset 2)) 16)
          (ash (aref octets (+ offset 3)) 24)))

(defun usdz-alignment-padding (base-end)
  "Extra-field byte count needed after BASE-END so the payload starts on a
64-byte boundary.  When padding is needed, at least 4 bytes are required for
a valid ZIP extra-field header (uint16 id + uint16 size)."
  (let* ((rem (mod base-end +usdz-alignment+))
         (raw (if (zerop rem) 0 (- +usdz-alignment+ rem))))
    (if (and (plusp raw) (< raw 4))
        (+ raw +usdz-alignment+)
        raw)))

(defun usdz-entry-octets (data)
  "Coerce DATA (string or octet sequence) to a simple (unsigned-byte 8) vector."
  (etypecase data
    (string (flexi-streams:string-to-octets data :external-format :utf-8))
    ((simple-array (unsigned-byte 8) (*)) data)
    (sequence (coerce data '(simple-array (unsigned-byte 8) (*))))))

(defparameter *usdz-zip32-size-limit* #xFFFFFFFF
  "Integer. ZIP32 32-bit unsigned size/offset sentinel threshold (2^32 - 1); values >= this limit require ZIP64 and are refused.")

(defparameter *usdz-zip32-entry-limit* #xFFFF
  "Integer. ZIP32 16-bit unsigned entry-count sentinel threshold (65535); counts >= this limit require ZIP64 and are refused.")

(defun %usdz-check-zip32-limits (count cd-offset cd-size total-size)
  "Verify ZIP32 integer width limits before allocating output archive."
  (when (>= count *usdz-zip32-entry-limit*)
    (error "pack-usdz: entry count (~d) reaches or exceeds ~d ZIP32 limit." count *usdz-zip32-entry-limit*))
  (when (>= cd-offset *usdz-zip32-size-limit*)
    (error "pack-usdz: central directory offset (~d) reaches or exceeds ~d ZIP32 limit." cd-offset *usdz-zip32-size-limit*))
  (when (>= cd-size *usdz-zip32-size-limit*)
    (error "pack-usdz: central directory size (~d) reaches or exceeds ~d ZIP32 limit." cd-size *usdz-zip32-size-limit*))
  (when (>= total-size *usdz-zip32-size-limit*)
    (error "pack-usdz: archive size (~d bytes) reaches or exceeds ~d ZIP32 limit." total-size *usdz-zip32-size-limit*)))

(defun pack-usdz (entries)
  "Octet Vector. Pack ENTRIES, a list of `(filename . data)` pairs where DATA is a UTF-8 string or byte sequence, into a 64-byte-aligned uncompressed USDZ octet vector. The first entry should be the root `.usda` or `.usdc` file."
  (when (null entries)
    (error "pack-usdz: at least one entry is required."))
  (let ((records nil)
        (cursor 0)
        (cd-size 0)
        (count 0))
    ;; Pass 1: prepare UTF-8 octets, CRC-32, and exact offsets
    (dolist (entry entries)
      (let* ((name (car entry))
             (name-bytes (flexi-streams:string-to-octets name :external-format :utf-8))
             (data-bytes (usdz-entry-octets (cdr entry)))
             (crc (usdz-crc32 data-bytes))
             (size (length data-bytes))
             (name-len (length name-bytes))
             (local-offset cursor)
             (extra-len (usdz-alignment-padding (+ local-offset 30 name-len))))
        (when (> name-len #xFFFF)
          (error "pack-usdz: entry name exceeds 65535-byte ZIP32 limit (~d bytes)." name-len))
        (when (>= size *usdz-zip32-size-limit*)
          (error "pack-usdz: entry ~s reaches or exceeds ~d ZIP32 limit (~d bytes)." name *usdz-zip32-size-limit* size))
        (when (>= local-offset *usdz-zip32-size-limit*)
          (error "pack-usdz: entry ~s offset (~d) reaches or exceeds ~d ZIP32 limit." name local-offset *usdz-zip32-size-limit*))
        (incf count)
        (when (>= count *usdz-zip32-entry-limit*)
          (error "pack-usdz: entry count reaches or exceeds ~d ZIP32 limit." *usdz-zip32-entry-limit*))
        (push (list name-bytes data-bytes crc size local-offset extra-len) records)
        (incf cursor (+ 30 name-len extra-len size))
        (incf cd-size (+ 46 name-len))))
    (setq records (nreverse records))
    (let* ((cd-offset cursor)
           (total-size (+ cd-offset cd-size 22)))
      (%usdz-check-zip32-limits count cd-offset cd-size total-size)
      (let ((out (make-array total-size :element-type '(unsigned-byte 8) :initial-element 0))
            (pos 0))
      ;; Pass 2: local file headers + 64-byte-aligned payloads
      (dolist (rec records)
        (destructuring-bind (name-bytes data-bytes crc size local-offset extra-len) rec
          (declare (ignore local-offset))
          (let ((name-len (length name-bytes)))
            (setq pos (%usdz-put-u32 out pos #x04034B50))
            (setq pos (%usdz-put-u16 out pos 20))
            (setq pos (%usdz-put-u16 out pos 0))
            (setq pos (%usdz-put-u16 out pos 0))
            (setq pos (%usdz-put-u16 out pos 0))
            (setq pos (%usdz-put-u16 out pos 0))
            (setq pos (%usdz-put-u32 out pos crc))
            (setq pos (%usdz-put-u32 out pos size))
            (setq pos (%usdz-put-u32 out pos size))
            (setq pos (%usdz-put-u16 out pos name-len))
            (setq pos (%usdz-put-u16 out pos extra-len))
            (setq pos (%usdz-put-bytes out pos name-bytes))
            (when (plusp extra-len)
              (setq pos (%usdz-put-u16 out pos +usdz-extra-field-id+))
              (setq pos (%usdz-put-u16 out pos (- extra-len 4)))
              ;; Zero-padding already initialized in OUT
              (incf pos (- extra-len 4)))
            (setq pos (%usdz-put-bytes out pos data-bytes)))))
      ;; Central directory headers
      (dolist (rec records)
        (destructuring-bind (name-bytes data-bytes crc size local-offset extra-len) rec
          (declare (ignore data-bytes extra-len))
          (setq pos (%usdz-put-u32 out pos #x02014B50))
          (setq pos (%usdz-put-u16 out pos 20))
          (setq pos (%usdz-put-u16 out pos 20))
          (setq pos (%usdz-put-u16 out pos 0))
          (setq pos (%usdz-put-u16 out pos 0))
          (setq pos (%usdz-put-u16 out pos 0))
          (setq pos (%usdz-put-u16 out pos 0))
          (setq pos (%usdz-put-u32 out pos crc))
          (setq pos (%usdz-put-u32 out pos size))
          (setq pos (%usdz-put-u32 out pos size))
          (setq pos (%usdz-put-u16 out pos (length name-bytes)))
          (setq pos (%usdz-put-u16 out pos 0))
          (setq pos (%usdz-put-u16 out pos 0))
          (setq pos (%usdz-put-u16 out pos 0))
          (setq pos (%usdz-put-u16 out pos 0))
          (setq pos (%usdz-put-u32 out pos 0))
          (setq pos (%usdz-put-u32 out pos local-offset))
          (setq pos (%usdz-put-bytes out pos name-bytes))))
      ;; End of central directory record: PK
      (setq pos (%usdz-put-u32 out pos #x06054B50))
      (setq pos (%usdz-put-u16 out pos 0))
      (setq pos (%usdz-put-u16 out pos 0))
      (setq pos (%usdz-put-u16 out pos count))
      (setq pos (%usdz-put-u16 out pos count))
      (setq pos (%usdz-put-u32 out pos cd-size))
      (setq pos (%usdz-put-u32 out pos cd-offset))
      (setq pos (%usdz-put-u16 out pos 0))
      out))))

(defun verify-usdz-octets (octets)
  "Boolean and Plist (Values). Verify that OCTETS is a structurally valid, uncompressed, 64-byte-aligned USDZ archive with valid IEEE 802.3 CRC-32 checksums, returning `(values ok? report)` where REPORT contains `:entries`, `:aligned?`, `:crc-ok?`, `:uncompressed?`, and `:errors`."
  (let ((len (length octets))
        (pos 0)
        (entries nil)
        (errors nil)
        (all-aligned? t)
        (all-crc-ok? t)
        (all-stored? t))
    (when (< len 22)
      (return-from verify-usdz-octets
        (values nil (list :entries nil :aligned? nil :crc-ok? nil :uncompressed? nil
                          :errors (list "Archive shorter than ZIP EOCD record.")))))
    ;; Walk local file headers
    (loop while (and (<= (+ pos 4) len)
                     (= (usdz-read-u32 octets pos) #x04034B50))
          do (when (> (+ pos 30) len)
               (push "Truncated local file header." errors)
               (return))
             (let* ((flags (usdz-read-u16 octets (+ pos 6)))
                    (method (usdz-read-u16 octets (+ pos 8)))
                    (crc (usdz-read-u32 octets (+ pos 14)))
                    (comp-size (usdz-read-u32 octets (+ pos 18)))
                    (uncomp-size (usdz-read-u32 octets (+ pos 22)))
                    (name-len (usdz-read-u16 octets (+ pos 26)))
                    (extra-len (usdz-read-u16 octets (+ pos 28)))
                    (name-start (+ pos 30))
                    (data-offset (+ name-start name-len extra-len))
                    (data-end (+ data-offset comp-size)))
               (when (> data-end len)
                 (push "Truncated entry payload." errors)
                 (return))
               (let* ((name (flexi-streams:octets-to-string
                             (subseq octets name-start (+ name-start name-len))
                             :external-format :utf-8))
                      (payload (subseq octets data-offset data-end))
                      (actual-crc (usdz-crc32 payload))
                      (aligned? (zerop (mod data-offset +usdz-alignment+)))
                      (stored? (and (zerop method) (zerop flags) (= comp-size uncomp-size)))
                      (crc-ok? (= crc actual-crc)))
                 (unless aligned?
                   (setq all-aligned? nil)
                   (push (format nil "Entry ~s payload offset ~d is not 64-byte aligned." name data-offset) errors))
                 (unless stored?
                   (setq all-stored? nil)
                   (push (format nil "Entry ~s is not uncompressed STORE (method ~d, flags ~d)." name method flags) errors))
                 (unless crc-ok?
                   (setq all-crc-ok? nil)
                   (push (format nil "Entry ~s CRC-32 mismatch (header ~8,'0x vs actual ~8,'0x)." name crc actual-crc) errors))
                 (push (list :name name :offset data-offset :size comp-size
                             :aligned? aligned? :crc-ok? crc-ok? :stored? stored?)
                       entries)
                 (setq pos data-end))))
    ;; Verify central directory + EOCD signature presence
    (let ((cd-count 0))
      (loop while (and (<= (+ pos 4) len)
                       (= (usdz-read-u32 octets pos) #x02014B50))
            do (when (> (+ pos 46) len)
                 (push "Truncated central directory header." errors)
                 (return))
               (let ((name-len (usdz-read-u16 octets (+ pos 28)))
                     (extra-len (usdz-read-u16 octets (+ pos 30)))
                     (comment-len (usdz-read-u16 octets (+ pos 32))))
                 (incf cd-count)
                 (setq pos (+ pos 46 name-len extra-len comment-len))))
      (if (or (/= (+ pos 22) len)
              (/= (usdz-read-u32 octets pos) #x06054B50))
          (push "Missing or misaligned End of Central Directory record." errors)
          (let ((eocd-disk-count (usdz-read-u16 octets (+ pos 8)))
                (eocd-total-count (usdz-read-u16 octets (+ pos 10))))
            (unless (and (= eocd-disk-count cd-count) (= eocd-total-count cd-count))
              (push (format nil "EOCD entry count (~d/~d) differs from central directory count (~d)."
                            eocd-disk-count eocd-total-count cd-count)
                    errors))))
      (unless (= cd-count (length entries))
        (push (format nil "Central directory count (~d) differs from local entry count (~d)."
                      cd-count (length entries))
              errors)))
    (when (null entries)
      (push "Archive contains no entries." errors))
    (let ((ok? (and (null errors) all-aligned? all-crc-ok? all-stored?)))
      (values ok? (list :entries (nreverse entries)
                        :aligned? all-aligned?
                        :crc-ok? all-crc-ok?
                        :uncompressed? all-stored?
                        :errors (nreverse errors))))))

(defun %usdz-ensure-octets (source)
  (etypecase source
    ((vector (unsigned-byte 8)) source)
    ((or pathname string)
     (with-open-file (in source :direction :input :element-type '(unsigned-byte 8))
       (let* ((len (file-length in))
              (buf (make-array len :element-type '(unsigned-byte 8))))
         (read-sequence buf in)
         buf)))))

(defun unpack-usdz (source &key (verify-crc? t))
  "Alist. Unpack an uncompressed STORE USDZ archive from SOURCE (a byte vector or pathname) in pure Common Lisp, returning `(NAME . PAYLOAD-OCTETS)` pairs in entry order. Signals an error if an entry is compressed or fails CRC-32 verification when VERIFY-CRC? is true."
  (let* ((octets (%usdz-ensure-octets source))
         (len (length octets))
         (pos 0)
         (entries nil))
    (loop while (and (<= (+ pos 4) len)
                     (= (usdz-read-u32 octets pos) #x04034B50))
          do (when (> (+ pos 30) len)
               (error "unpack-usdz: truncated local file header at byte ~d." pos))
             (let* ((method (usdz-read-u16 octets (+ pos 8)))
                    (crc (usdz-read-u32 octets (+ pos 14)))
                    (comp-size (usdz-read-u32 octets (+ pos 18)))
                    (uncomp-size (usdz-read-u32 octets (+ pos 22)))
                    (name-len (usdz-read-u16 octets (+ pos 26)))
                    (extra-len (usdz-read-u16 octets (+ pos 28)))
                    (name-start (+ pos 30))
                    (data-offset (+ name-start name-len extra-len))
                    (data-end (+ data-offset comp-size)))
               (unless (and (zerop method) (= comp-size uncomp-size))
                 (error "unpack-usdz: compressed entry (method ~d) is not valid USDZ." method))
               (when (> data-end len)
                 (error "unpack-usdz: truncated payload at byte ~d." data-offset))
               (let* ((name (flexi-streams:octets-to-string
                             (subseq octets name-start (+ name-start name-len))
                             :external-format :utf-8))
                      (payload (subseq octets data-offset data-end)))
                 (when verify-crc?
                   (let ((actual (usdz-crc32 payload)))
                     (unless (= actual crc)
                       (error "unpack-usdz: CRC-32 mismatch for ~s (header ~8,'0x vs actual ~8,'0x)."
                              name crc actual))))
                 (push (cons name payload) entries)
                 (setq pos data-end))))
    (nreverse entries)))

(defun read-usdz-root-layer (source &key (verify-crc? t))
  "String, String, and Alist (Values). Read the root layer of a USDZ archive SOURCE (byte vector or pathname), returning `(values usda-string entry-name all-entries)`. Signals an error when the archive is empty or its root layer is binary `.usdc` rather than `.usda`."
  (let* ((entries (unpack-usdz source :verify-crc? verify-crc?))
         (root (first entries))
         (name (car root)))
    (unless root
      (error "read-usdz-root-layer: archive contains no entries."))
    (unless (and (>= (length name) 5)
                 (string-equal name ".usda" :start1 (- (length name) 5)))
      (error "read-usdz-root-layer: the root layer ~s is not a .usda text layer; ~
binary .usdc layers are not read." name))
    (values (flexi-streams:octets-to-string (cdr root) :external-format :utf-8)
            name
            entries)))
