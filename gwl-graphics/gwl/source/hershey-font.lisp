;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gendl-raster)

;;
;; The Hershey simplex roman font: 95 stroke glyphs for the printable
;; ASCII characters, the plotted look of an engineering drawing, drawn
;; with the same anti-aliased lines as the geometry.
;;
;; The glyph data below is the file futural.jhf of the Hershey fonts
;; as James Hurt encoded them, kept in the public distribution of Kamal
;; Mostafa (https://www.whence.com/hershey-fonts/).  The Hershey Fonts
;; were originally created by Dr. A. V. Hershey while working at the
;; U.S. National Bureau of Standards; the format of the font data in
;; this distribution was originally created by James Hurt, Cognition
;; Inc., 900 Technology Park Drive, Billerica MA 01821.  They are free
;; to use with that acknowledgement.
;;
;; One line per glyph: a number, the count of coordinate pairs, then
;; the pairs as characters relative to R: the first pair is the glyph's
;; left and right extent, the rest its strokes, " R" lifting the pen.
;; x runs right, y runs down; the baseline is y = 9 and a capital rises
;; to y = -12.
;;

(defparameter *hershey-simplex-source*
  #("12345  1JZ"
    "12345  9MWRFRT RRYQZR[SZRY"
    "12345  6JZNFNM RVFVM"
    "12345 12H]SBLb RYBRb RLOZO RKUYU"
    "12345 27H\\PBP_ RTBT_ RYIWGTFPFMGKIKKLMMNOOUQWRXSYUYXWZT[P[MZKX"
    "12345 32F^[FI[ RNFPHPJOLMMKMIKIIJGLFNFPGSHVHYG[F RWTUUTWTYV[X[ZZ[X[VYTWT"
    "12345 35E_\\O\\N[MZMYNXPVUTXRZP[L[JZIYHWHUISJRQNRMSKSIRGPFNGMIMKNNPQUXWZY[[[\\Z\\Y"
    "12345  8MWRHQGRFSGSIRKQL"
    "12345 11KYVBTDRGPKOPOTPYR]T`Vb"
    "12345 11KYNBPDRGTKUPUTTYR]P`Nb"
    "12345  9JZRLRX RMOWU RWOMU"
    "12345  6E_RIR[ RIR[R"
    "12345  8NVSWRXQWRVSWSYQ["
    "12345  3E_IR[R"
    "12345  6NVRVQWRXSWRV"
    "12345  3G][BIb"
    "12345 18H\\QFNGLJKOKRLWNZQ[S[VZXWYRYOXJVGSFQF"
    "12345  5H\\NJPISFS["
    "12345 15H\\LKLJMHNGPFTFVGWHXJXLWNUQK[Y["
    "12345 16H\\MFXFRNUNWOXPYSYUXXVZS[P[MZLYKW"
    "12345  7H\\UFKTZT RUFU["
    "12345 18H\\WFMFLOMNPMSMVNXPYSYUXXVZS[P[MZLYKW"
    "12345 24H\\XIWGTFRFOGMJLOLTMXOZR[S[VZXXYUYTXQVOSNRNOOMQLT"
    "12345  6H\\YFO[ RKFYF"
    "12345 30H\\PFMGLILKMMONSOVPXRYTYWXYWZT[P[MZLYKWKTLRNPQOUNWMXKXIWGTFPF"
    "12345 24H\\XMWPURRSQSNRLPKMKLLINGQFRFUGWIXMXRWWUZR[P[MZLX"
    "12345 12NVROQPRQSPRO RRVQWRXSWRV"
    "12345 14NVROQPRQSPRO RSWRXQWRVSWSYQ["
    "12345  4F^ZIJRZ["
    "12345  6E_IO[O RIU[U"
    "12345  4F^JIZRJ["
    "12345 21I[LKLJMHNGPFTFVGWHXJXLWNVORQRT RRYQZR[SZRY"
    "12345 56E`WNVLTKQKOLNMMPMSNUPVSVUUVS RQKOMNPNSOUPV RWKVSVUXVZV\\T]Q]O\\L[JYHWGTFQFNGLHJJILHOHRIUJWLYNZQ[T[WZYYZX RXKWSWUXV"
    "12345  9I[RFJ[ RRFZ[ RMTWT"
    "12345 24G\\KFK[ RKFTFWGXHYJYLXNWOTP RKPTPWQXRYTYWXYWZT[K["
    "12345 19H]ZKYIWGUFQFOGMILKKNKSLVMXOZQ[U[WZYXZV"
    "12345 16G\\KFK[ RKFRFUGWIXKYNYSXVWXUZR[K["
    "12345 12H[LFL[ RLFYF RLPTP RL[Y["
    "12345  9HZLFL[ RLFYF RLPTP"
    "12345 23H]ZKYIWGUFQFOGMILKKNKSLVMXOZQ[U[WZYXZVZS RUSZS"
    "12345  9G]KFK[ RYFY[ RKPYP"
    "12345  3NVRFR["
    "12345 11JZVFVVUYTZR[P[NZMYLVLT"
    "12345  9G\\KFK[ RYFKT RPOY["
    "12345  6HYLFL[ RL[X["
    "12345 12F^JFJ[ RJFR[ RZFR[ RZFZ["
    "12345  9G]KFK[ RKFY[ RYFY["
    "12345 22G]PFNGLIKKJNJSKVLXNZP[T[VZXXYVZSZNYKXIVGTFPF"
    "12345 14G\\KFK[ RKFTFWGXHYJYMXOWPTQKQ"
    "12345 25G]PFNGLIKKJNJSKVLXNZP[T[VZXXYVZSZNYKXIVGTFPF RSWY]"
    "12345 17G\\KFK[ RKFTFWGXHYJYLXNWOTPKP RRPY["
    "12345 21H\\YIWGTFPFMGKIKKLMMNOOUQWRXSYUYXWZT[P[MZKX"
    "12345  6JZRFR[ RKFYF"
    "12345 11G]KFKULXNZQ[S[VZXXYUYF"
    "12345  6I[JFR[ RZFR["
    "12345 12F^HFM[ RRFM[ RRFW[ R\\FW["
    "12345  6H\\KFY[ RYFK["
    "12345  7I[JFRPR[ RZFRP"
    "12345  9H\\YFK[ RKFYF RK[Y["
    "12345 12KYOBOb RPBPb ROBVB RObVb"
    "12345  3KYKFY^"
    "12345 12KYTBTb RUBUb RNBUB RNbUb"
    "12345  6JZRDJR RRDZR"
    "12345  3I[Ib[b"
    "12345  8NVSKQMQORPSORNQO"
    "12345 18I\\XMX[ RXPVNTMQMONMPLSLUMXOZQ[T[VZXX"
    "12345 18H[LFL[ RLPNNPMSMUNWPXSXUWXUZS[P[NZLX"
    "12345 15I[XPVNTMQMONMPLSLUMXOZQ[T[VZXX"
    "12345 18I\\XFX[ RXPVNTMQMONMPLSLUMXOZQ[T[VZXX"
    "12345 18I[LSXSXQWOVNTMQMONMPLSLUMXOZQ[T[VZXX"
    "12345  9MYWFUFSGRJR[ ROMVM"
    "12345 23I\\XMX]W`VaTbQbOa RXPVNTMQMONMPLSLUMXOZQ[T[VZXX"
    "12345 11I\\MFM[ RMQPNRMUMWNXQX["
    "12345  9NVQFRGSFREQF RRMR["
    "12345 12MWRFSGTFSERF RSMS^RaPbNb"
    "12345  9IZMFM[ RWMMW RQSX["
    "12345  3NVRFR["
    "12345 19CaGMG[ RGQJNLMOMQNRQR[ RRQUNWMZM\\N]Q]["
    "12345 11I\\MMM[ RMQPNRMUMWNXQX["
    "12345 18I\\QMONMPLSLUMXOZQ[T[VZXXYUYSXPVNTMQM"
    "12345 18H[LMLb RLPNNPMSMUNWPXSXUWXUZS[P[NZLX"
    "12345 18I\\XMXb RXPVNTMQMONMPLSLUMXOZQ[T[VZXX"
    "12345  9KXOMO[ ROSPPRNTMWM"
    "12345 18J[XPWNTMQMNNMPNRPSUTWUXWXXWZT[Q[NZMX"
    "12345  9MYRFRWSZU[W[ ROMVM"
    "12345 11I\\MMMWNZP[S[UZXW RXMX["
    "12345  6JZLMR[ RXMR["
    "12345 12G]JMN[ RRMN[ RRMV[ RZMV["
    "12345  6J[MMX[ RXMM["
    "12345 10JZLMR[ RXMR[P_NaLbKb"
    "12345  9J[XMM[ RMMXM RM[X["
    "12345 40KYTBRCQDPFPHQJRKSMSOQQ RRCQEQGRISJTLTNSPORSTTVTXSZR[Q]Q_Ra RQSSUSWRYQZP\\P^Q`RaTb"
    "12345  3NVRBRb"
    "12345 40KYPBRCSDTFTHSJRKQMQOSQ RRCSESGRIQJPLPNQPURQTPVPXQZR[S]S_Ra RSSQUQWRYSZT\\T^S`RaPb"
    "12345 24F^IUISJPLONOPPTSVTXTZS[Q RISJQLPNPPQTTVUXUZT[Q[O")
  "The glyphs 32 to 126 of the Hershey simplex roman font, one jhf line each.")

(defun decode-hershey-line (line)
  "(left right strokes) of a jhf LINE: the extent in font units and the
strokes, each a list of (x . y)."
  (let* ((count (parse-integer line :start 5 :end 8))
         (data (subseq line 8))
         (left (- (char-code (char data 0)) 82))
         (right (- (char-code (char data 1)) 82))
         (strokes '()) (current '()))
    (loop for k from 1 below count
          for i = (* 2 k)
          do (let ((a (char data i)) (b (char data (1+ i))))
               (if (and (char= a #\Space) (char= b #\R))
                   (progn (when current (push (nreverse current) strokes))
                          (setf current '()))
                   (push (cons (- (char-code a) 82) (- (char-code b) 82)) current))))
    (when current (push (nreverse current) strokes))
    (list left right (nreverse strokes))))

(defparameter *hershey-simplex*
  (map 'vector #'decode-hershey-line *hershey-simplex-source*)
  "The 95 glyphs of the characters 32 to 126, each (left right strokes):
the extent in font units, and the strokes as lists of (x . y), x right
and y down, the baseline at y = 9, a capital from y = -12.")

(defparameter *hershey-cap-height* 21
  "A capital's height in font units, from y = -12 to the baseline.")

(defun hershey-glyph (char)
  "The glyph of CHAR, or nil for a character the font lacks."
  (let ((code (char-code char)))
    (and (<= 32 code 126) (aref *hershey-simplex* (- code 32)))))

(defun text-polylines (string x y size &key (rotation 0d0))
  "STRING drawn from its baseline start X, Y at font SIZE (the em, of
which a capital stands 0.72), turned ROTATION degrees about the start
as SVG's rotate turns (clockwise on a page whose y runs down): a list
of polylines of (x . y).  A character the font lacks takes a space."
  ;; Doubles throughout: ECL's pi is a long-float, and a long-float
  ;; stored into the double-float canvas by compiled code is garbage
  ;; (a NaN that trapped the regression test there, 2026-11-04).
  (let* ((x (float x 1d0)) (y (float y 1d0))
         (scale (/ (* 0.72d0 (float size 1d0)) *hershey-cap-height*))
         (radians (* (float rotation 1d0) (/ (float pi 1d0) 180)))
         (c (cos radians)) (s (sin radians))
         (pen x) (polylines '()))
    (flet ((place (gx gy)
             (let ((dx (- gx x)) (dy (- gy y)))
               (cons (+ x (* dx c) (- (* dy s)))
                     (+ y (* dx s) (* dy c))))))
      (loop for char across string
            for glyph = (or (hershey-glyph char) (hershey-glyph #\Space))
            do (destructuring-bind (left right strokes) glyph
                 (dolist (stroke strokes)
                   (push (mapcar (lambda (p)
                                   (place (+ pen (* (- (car p) left) scale))
                                          (+ y (* (- (cdr p) 9) scale))))
                                 stroke)
                         polylines))
                 (incf pen (* (- right left) scale)))))
    (nreverse polylines)))
