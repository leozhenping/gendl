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
  (let ((crc #xFFFFFFFF)
        (table *usdz-crc32-table*))
    (dotimes (i (length octets))
      (let ((b (aref octets i)))
        (setq crc (logxor (ash crc -8)
                          (aref table (logand (logxor crc b) #xFF))))))
    (logxor crc #xFFFFFFFF)))

(defun usdz-push-u16 (vec val)
  (vector-push-extend (logand val #xFF) vec)
  (vector-push-extend (logand (ash val -8) #xFF) vec))

(defun usdz-push-u32 (vec val)
  (vector-push-extend (logand val #xFF) vec)
  (vector-push-extend (logand (ash val -8) #xFF) vec)
  (vector-push-extend (logand (ash val -16) #xFF) vec)
  (vector-push-extend (logand (ash val -24) #xFF) vec))

(defun usdz-push-bytes (vec bytes)
  (dotimes (i (length bytes))
    (vector-push-extend (aref bytes i) vec)))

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

(defun pack-usdz (entries)
  "Octet Vector. Pack ENTRIES, a list of `(filename . data)` pairs where DATA is a UTF-8 string or byte sequence, into a 64-byte-aligned uncompressed USDZ octet vector. The first entry should be the root `.usda` or `.usdc` file."
  (when (null entries)
    (error "pack-usdz: at least one entry is required."))
  (let ((out (make-array 4096 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0))
        (records nil))
    ;; Local file headers + 64-byte-aligned payloads
    (dolist (entry entries)
      (let* ((name (car entry))
             (name-bytes (flexi-streams:string-to-octets name :external-format :utf-8))
             (data-bytes (usdz-entry-octets (cdr entry)))
             (crc (usdz-crc32 data-bytes))
             (size (length data-bytes))
             (name-len (length name-bytes))
             (local-offset (length out))
             (extra-len (usdz-alignment-padding (+ local-offset 30 name-len))))
        (when (> size #xFFFFFFFF)
          (error "pack-usdz: entry ~s exceeds 4 GiB ZIP32 limit." name))
        (push (list name-bytes crc size local-offset) records)
        ;; Local file header signature: PK\x03\x04
        (usdz-push-u32 out #x04034B50)
        (usdz-push-u16 out 20)          ; version needed to extract (2.0)
        (usdz-push-u16 out 0)           ; general purpose bit flag
        (usdz-push-u16 out 0)           ; compression method: 0 = STORE
        (usdz-push-u16 out 0)           ; mod time
        (usdz-push-u16 out 0)           ; mod date
        (usdz-push-u32 out crc)
        (usdz-push-u32 out size)        ; compressed size
        (usdz-push-u32 out size)        ; uncompressed size
        (usdz-push-u16 out name-len)
        (usdz-push-u16 out extra-len)
        (usdz-push-bytes out name-bytes)
        (when (plusp extra-len)
          (usdz-push-u16 out +usdz-extra-field-id+)
          (usdz-push-u16 out (- extra-len 4))
          (dotimes (i (- extra-len 4))
            (declare (ignorable i))
            (vector-push-extend 0 out)))
        (usdz-push-bytes out data-bytes)))
    ;; Central directory headers
    (let ((cd-offset (length out))
          (count (length records)))
      (dolist (rec (nreverse records))
        (destructuring-bind (name-bytes crc size local-offset) rec
          (usdz-push-u32 out #x02014B50) ; central directory signature: PK\x01\x02
          (usdz-push-u16 out 20)         ; version made by
          (usdz-push-u16 out 20)         ; version needed
          (usdz-push-u16 out 0)          ; flags
          (usdz-push-u16 out 0)          ; method: STORE
          (usdz-push-u16 out 0)          ; mod time
          (usdz-push-u16 out 0)          ; mod date
          (usdz-push-u32 out crc)
          (usdz-push-u32 out size)
          (usdz-push-u32 out size)
          (usdz-push-u16 out (length name-bytes))
          (usdz-push-u16 out 0)          ; extra len
          (usdz-push-u16 out 0)          ; comment len
          (usdz-push-u16 out 0)          ; disk number start
          (usdz-push-u16 out 0)          ; internal file attributes
          (usdz-push-u32 out 0)          ; external file attributes
          (usdz-push-u32 out local-offset)
          (usdz-push-bytes out name-bytes)))
      (let ((cd-size (- (length out) cd-offset)))
        ;; End of central directory record: PK\x05\x06
        (usdz-push-u32 out #x06054B50)
        (usdz-push-u16 out 0)            ; disk number
        (usdz-push-u16 out 0)            ; cd start disk
        (usdz-push-u16 out count)        ; entries on disk
        (usdz-push-u16 out count)        ; total entries
        (usdz-push-u32 out cd-size)
        (usdz-push-u32 out cd-offset)
        (usdz-push-u16 out 0)))          ; comment length
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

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
      (unless (and (= (+ pos 22) len)
                   (= (usdz-read-u32 octets pos) #x06054B50))
        (push "Missing or misaligned End of Central Directory record." errors))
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
