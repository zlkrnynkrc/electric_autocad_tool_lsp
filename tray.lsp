;;; ============================================================
;;; TRAY.lsp  -  Cable tray drawing commands
;;;
;;;   TRAY        : Draw a tray run point by point (like PLINE).
;;;                 Bends are inserted automatically (Chamfer or Arc).
;;;   TRAYPIECE   : Place one piece: Elbow / Tee / Cross.
;;;   TRAYCUSTOM  : Custom piece: Branch (different width on every arm, L / T / +),
;;;                 Taper (reducer, flush on the left / right / centered),
;;;                 or a Rise / Drop element.
;;;   TRAYLEN     : Lengthen / shorten the end of a run (like LENGTHEN).
;;;   TRAYTEE     : Branch off the middle of an existing run with a tee.
;;;   TRAYEDIT    : Rebuild a run after you changed its axis line (see below).
;;;   TRAYTYPE    : Move selected tray pieces to Weak / Power / UPS.
;;;
;;; Editing a run: TRAY also draws a grey axis line (layer TRAY-AXIS, not plotted)
;;; that remembers the run's widths and settings.  To lengthen, shorten or move a
;;; run use TRAYLEN, or drag the axis line's vertices with grips and then run
;;; TRAYEDIT on any piece of the run.  The pieces are rebuilt from the axis.
;;; Only runs drawn with TRAY can be edited (not TRAYPIECE / TRAYCUSTOM pieces).
;;;
;;; Old names (TAVA, TAVAPARCA, TAVAOZEL, TAVARENK) still work.
;;;
;;; Sizes you type (width, radius, chamfer ...) are real tray sizes in mm, 50-1000.
;;; Drawing scale: the drawing may be in other units (e.g. 1 drawing unit = 1 cm).
;;; The "Unit" option sets drawing units per 1 real mm (default 0.1).
;;; Points and distances you pick or type while drawing are drawing units.
;;; Layers: TRAY-WEAK (red), TRAY-POWER (green), TRAY-UPS (magenta).
;;; The UCS must be parallel to the world XY plane.
;;; ============================================================

;; ---------------- General helpers ----------------

(defun TAVA:NormEn (val) (float val))

;; angle -> (-pi, pi]
(defun TAVA:Sapma (a)
  (while (> a pi) (setq a (- a (* 2.0 pi))))
  (while (<= a (- pi)) (setq a (+ a (* 2.0 pi))))
  a
)

(defun TAVA:Tan (a) (/ (sin a) (cos a)))

(defun TAVA:XY (p) (list (car p) (cadr p)))
;; all layout is done in real mm; convert at the picking / inserting boundary
(defun TAVA:ToMM (p) (list (/ (car p) *TAVA_SC*) (/ (cadr p) *TAVA_SC*) (/ (caddr p) *TAVA_SC*)))
(defun TAVA:ToDr (p) (list (* (car p) *TAVA_SC*) (* (cadr p) *TAVA_SC*) (* (caddr p) *TAVA_SC*)))
(defun TAVA:V+ (a b) (list (+ (car a) (car b)) (+ (cadr a) (cadr b))))
(defun TAVA:V- (a b) (list (- (car a) (car b)) (- (cadr a) (cadr b))))
(defun TAVA:V* (a k) (list (* k (car a)) (* k (cadr a))))
(defun TAVA:VD (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun TAVA:P3 (pl) (mapcar '(lambda (p) (list (car p) (cadr p) 0.0)) pl))

;; offset corner point: p moved inward by f; n1, n2 = inward unit normals
(defun TAVA:OfsV (p n1 n2 f)
  (TAVA:V+ p (TAVA:V* (TAVA:V+ n1 n2) (/ f (+ 1.0 (TAVA:VD n1 n2)))))
)

;; unit normal of segment p1-p2 that points toward ref
(defun TAVA:Norm (p1 p2 ref / v l n)
  (setq v (TAVA:V- p2 p1)
        l (distance '(0.0 0.0) v)
        n (list (- (/ (cadr v) l)) (/ (car v) l)))
  (if (< (TAVA:VD n (TAVA:V- ref p1)) 0.0) (setq n (TAVA:V* n -1.0)))
  n
)

;; arc elbow: corner point to tangent point distance
(defun TAVA:TegetBoy (sap w r)
  (if (< (abs sap) 0.0087)
    0.0
    (* (+ r (* 0.5 w)) (TAVA:Tan (* 0.5 (abs sap))))
  )
)

;; chamfer elbow: mouth to axis-corner distance
(defun TAVA:ChE (w q)
  (+ (* 0.5 w (TAVA:Tan (* 0.5 q))) (max 50.0 (* 0.25 w)))
)

;; chamfer size on the outer corner (setting 0 / nil = automatic)
(defun TAVA:ChCut (w q e / h tn cc)
  (setq h (* 0.5 w)
        tn (TAVA:Tan (* 0.5 q))
        cc (if (and *TAVA_CHF* (> *TAVA_CHF* 0.0)) *TAVA_CHF* (* h (min tn 1.0))))
  (min cc (- (+ e (* h tn)) 1.0))
)

;; tangent length of the bend piece for the current Bend setting
(defun TAVA:KoseBoy (sap w r)
  (cond
    ((< (abs sap) 0.0087) 0.0)
    ((= *TAVA_BEND* "Chamfer") (TAVA:ChE w (abs sap)))
    (t (TAVA:TegetBoy sap w r))
  )
)

(defun TAVA:Katman (tip / ad renk)
  (cond
    ((= (strcase tip) "POWER") (setq ad "TRAY-POWER" renk 3))
    ((= (strcase tip) "UPS") (setq ad "TRAY-UPS" renk 6))
    (t (setq ad "TRAY-WEAK" renk 1))
  )
  (if (null (tblsearch "LAYER" ad))
    (entmake
      (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
            '(100 . "AcDbLayerTableRecord") (cons 2 ad) '(70 . 0) (cons 62 renk))
    )
  )
  ad
)

;; number -> block name part (0.1 mm resolution)
(defun TAVA:S (x) (itoa (fix (+ 0.5 (* 10.0 x)))))

;; readable number for block names, real mm: 100 -> "100", 12.5 -> "12p5"
(defun TAVA:N (x / n)
  (setq n (fix (+ 0.5 (* 10.0 x))))
  (if (= 0 (rem n 10))
    (itoa (/ n 10))
    (strcat (itoa (/ n 10)) "p" (itoa (rem n 10)))
  )
)
;; tray type code from the layer name
(defun TAVA:TK (kat)
  (cond ((= kat "TRAY-POWER") "PW") ((= kat "TRAY-UPS") "UP") (t "WK"))
)
;; separator suffix: percent from the left
(defun TAVA:SepAd (sep)
  (if sep (strcat "-SEP" (TAVA:N (* 100.0 sep))) "")
)

;; ---------------- Drawing inside a block ----------------
;; Block entities are on layer 0 with color BYBLOCK, so the
;; insert's layer decides the color.

(defun TAVA:Poli (vlist kapali renk / data)
  (setq data
    (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(8 . "0") (cons 62 renk)
          '(100 . "AcDbPolyline") (cons 90 (length vlist)) (cons 70 (if kapali 1 0)))
  )
  ;; vlist item: (x y bulge)
  (foreach v vlist
    (setq data (append data (list (list 10 (car v) (cadr v)) (cons 42 (caddr v)))))
  )
  (entmake data)
)

;; slot hole centered at (x y), direction a
(defun TAVA:Delik (x y a boy gen / c h d n)
  (setq c (list x y 0.0)
        h (* 0.5 gen)
        d (- (* 0.5 boy) h)
        n (+ a (* 0.5 pi)))
  (TAVA:Poli
    (list
      (append (TAVA:XY (polar (polar c a (- d)) n h)) '(1.0))
      (append (TAVA:XY (polar (polar c a (- d)) n (- h))) '(0.0))
      (append (TAVA:XY (polar (polar c a d) n (- h))) '(1.0))
      (append (TAVA:XY (polar (polar c a d) n h)) '(0.0))
    )
    t 0
  )
)

;; hole row offsets across a width w
(defun TAVA:Siralar (w / adet ara i sonuc)
  (setq adet (max 1 (fix (/ (- w 30.0) 45.0)))
        ara (/ (- w 30.0) adet)
        i 0)
  (repeat adet
    (setq sonuc (cons (* ara (- (+ i 0.5) (* 0.5 adet))) sonuc)
          i (1+ i))
  )
  sonuc
)

;; hole rows for a tray of width w; sep = separator ratio from the left (or nil)
;; offsets are positive toward the traveller's left
(defun TAVA:Rows (w sep / h ys wl wr cl cr rows)
  (if (null sep)
    (TAVA:Siralar w)
    (progn
      (setq h (* 0.5 w)
            ys (- h (* sep w))
            wl (* sep w)
            wr (- w wl)
            cl (* 0.5 (+ ys h))
            cr (* 0.5 (- ys h)))
      (if (>= wl 20.0)
        (setq rows (mapcar '(lambda (o) (+ o cl)) (TAVA:Siralar wl))))
      (if (>= wr 20.0)
        (setq rows (append rows (mapcar '(lambda (o) (+ o cr)) (TAVA:Siralar wr)))))
      rows
    )
  )
)

(defun TAVA:Kenar (w) (max 4.0 (min 12.0 (* 0.06 w))))

(defun TAVA:BlokBasla (ad)
  (entmake
    (list '(0 . "BLOCK") '(100 . "AcDbEntity") '(8 . "0") '(100 . "AcDbBlockBegin")
          (cons 2 ad) '(70 . 0) '(10 0.0 0.0 0.0))
  )
)

(defun TAVA:BlokBitir ()
  (entmake '((0 . "ENDBLK") (100 . "AcDbEntity") (8 . "0") (100 . "AcDbBlockEnd")))
)

;; insert block at UCS point pt with UCS angle a
(defun TAVA:Ekle (ad pt a kat)
  (entmake
    (list '(0 . "INSERT") '(100 . "AcDbEntity") (cons 8 kat) '(62 . 256)
          '(100 . "AcDbBlockReference") (cons 2 ad)
          (cons 10 (trans (TAVA:ToDr pt) 1 0))
          (cons 41 *TAVA_SC*) (cons 42 *TAVA_SC*) (cons 43 *TAVA_SC*)
          (cons 50 (angle '(0.0 0.0 0.0) (trans (list (cos a) (sin a) 0.0) 1 0 t))))
  )
  (entlast)
)

;; ---------------- Straight tray ----------------
;; Local frame: inlet mouth at (0,0), pointing +X

(defun TAVA:Duz (pt a boy w kat sep / ad h f n x yz)
  (setq ad (strcat "TRAY-ST-W" (TAVA:N w) "-L" (TAVA:N boy) (TAVA:SepAd sep) "-" (TAVA:TK kat)))
  (if (null (tblsearch "BLOCK" ad))
    (progn
      (setq h (* 0.5 w)
            f (- h (TAVA:Kenar w)))
      (TAVA:BlokBasla ad)
      (TAVA:Poli
        (list (list 0.0 (- h) 0.0) (list boy (- h) 0.0)
              (list boy h 0.0) (list 0.0 h 0.0))
        t 0
      )
      (TAVA:Poli (list (list 0.0 f 0.0) (list boy f 0.0)) nil 0)
      (TAVA:Poli (list (list 0.0 (- f) 0.0) (list boy (- f) 0.0)) nil 0)
      (if sep
        (progn
          (setq yz (- h (* sep w)))
          (TAVA:Poli (list (list 0.0 yz 0.0) (list boy yz 0.0)) nil 0)
        )
      )
      ;; 50 mm pitch, centered on the piece
      (setq n (fix (/ boy 50.0))
            x (+ (* 0.5 (- boy (* 50.0 n))) 25.0))
      (repeat n
        (foreach o (TAVA:Rows w sep) (TAVA:Delik x o 0.0 25.0 7.0))
        (setq x (+ x 50.0))
      )
      (TAVA:BlokBitir)
    )
  )
  (TAVA:Ekle ad pt a kat)
)

;; ---------------- Arc elbow ----------------
;; sap: signed turn angle (+ left, - right).  r: inner radius.

;; point on the arc offset o from the axis (o positive toward the turn centre)
(defun TAVA:YayUc (o fi rc yon)
  (list (* (- rc o) (sin fi))
        (* yon (- rc (* (- rc o) (cos fi)))))
)

(defun TAVA:Dirsek (pt a sap w r kat sep / ad yon q rc h f b n fi p os)
  (setq yon (if (> sap 0.0) 1.0 -1.0)
        q (abs sap)
        ad (strcat "TRAY-ELARC-W" (TAVA:N w) "-R" (TAVA:N r) "-A"
                   (TAVA:N (/ (* q 180.0) pi)) (if (> sap 0.0) "L" "R") (TAVA:SepAd sep) "-" (TAVA:TK kat)))
  (if (null (tblsearch "BLOCK" ad))
    (progn
      (setq h (* 0.5 w)
            f (- h (TAVA:Kenar w))
            rc (+ r h)
            b (* yon (TAVA:Tan (* 0.25 q))))
      (TAVA:BlokBasla ad)
      (TAVA:Poli
        (list
          (append (TAVA:YayUc (- h) 0.0 rc yon) (list b))
          (append (TAVA:YayUc (- h) q rc yon) '(0.0))
          (append (TAVA:YayUc h q rc yon) (list (- b)))
          (append (TAVA:YayUc h 0.0 rc yon) '(0.0))
        )
        t 0
      )
      (foreach o (list f (- f))
        (TAVA:Poli
          (list (append (TAVA:YayUc o 0.0 rc yon) (list b))
                (append (TAVA:YayUc o q rc yon) '(0.0)))
          nil 0
        )
      )
      (if sep
        (progn
          (setq os (* yon (- h (* sep w))))
          (TAVA:Poli
            (list (append (TAVA:YayUc os 0.0 rc yon) (list b))
                  (append (TAVA:YayUc os q rc yon) '(0.0)))
            nil 0
          )
        )
      )
      (setq n (fix (/ (* rc q) 60.0)))
      (if (> n 0)
        (progn
          (setq fi (/ q n 2.0))
          (repeat n
            (foreach y (TAVA:Rows w sep)
              (setq p (TAVA:YayUc (* yon y) fi rc yon))
              (TAVA:Delik (car p) (cadr p) (* yon fi) 22.0 7.0)
            )
            (setq fi (+ fi (/ q n)))
          )
        )
      )
      (TAVA:BlokBitir)
    )
  )
  (TAVA:Ekle ad pt a kat)
)

;; ---------------- Tee / Cross ----------------
;; arms: (west south east north) each T / nil.  West = inlet mouth.
;; Inner corners are filleted with radius r.

;; rotate (x y) k x 90 degrees around (cx 0)
(defun TAVA:Don (p k cx / x y tmp)
  (setq x (- (car p) cx) y (cadr p))
  (repeat k (setq tmp x x (- y) y tmp))
  (list (+ x cx) y)
)

(defun TAVA:Kavsak (pt a kollar w r kat ek / ad h f m b k v var sonraki x n p)
  (setq ad (strcat "TRAY-" (cond ((= ek "TL") "TEE-L") ((= ek "TR") "TEE-R") ((= ek "TB") "TEE-LR") (t "CROSS"))
                   "-W" (TAVA:N w) "-R" (TAVA:N r) "-" (TAVA:TK kat)))
  (if (null (tblsearch "BLOCK" ad))
    (progn
      (setq h (* 0.5 w)
            f (- h (TAVA:Kenar w))
            m (+ h r)
            b (- (TAVA:Tan (/ pi 8.0)))
            k 0)
      (TAVA:BlokBasla ad)
      (repeat 4
        (setq var (nth k kollar)
              sonraki (nth (rem (1+ k) 4) kollar))
        (if var
          (setq v (append v
                    (list
                      (append (TAVA:Don (list 0.0 h) k m) '(0.0))
                      (append (TAVA:Don (list 0.0 (- h)) k m)
                              (list (if sonraki b 0.0))))))
        )
        (cond
          ((and var sonraki)
           (TAVA:Poli
             (list (append (TAVA:Don (list 0.0 (- f)) k m) (list b))
                   (append (TAVA:Don (list (- m f) (- m)) k m) '(0.0)))
             nil 0))
          ((and var (not sonraki))
           (TAVA:Poli
             (list (append (TAVA:Don (list 0.0 (- f)) k m) '(0.0))
                   (append (TAVA:Don (list (* 2.0 m) (- f)) k m) '(0.0)))
             nil 0))
        )
        (if var
          (progn
            (setq x 25.0)
            (while (<= (+ x 12.5) r)
              (foreach o (TAVA:Siralar w)
                (setq p (TAVA:Don (list x o) k m))
                (TAVA:Delik (car p) (cadr p) (* k 0.5 pi) 25.0 7.0)
              )
              (setq x (+ x 50.0))
            )
          )
        )
        (setq k (1+ k))
      )
      (TAVA:Poli v t 0)
      (setq n (fix (/ w 50.0))
            x (+ r (* 0.5 (- w (* 50.0 n))) 25.0))
      (repeat n
        (foreach o (TAVA:Siralar w) (TAVA:Delik x o 0.0 25.0 7.0))
        (setq x (+ x 50.0))
      )
      (TAVA:BlokBitir)
    )
  )
  (TAVA:Ekle ad pt a kat)
)

;; ---------------- Custom (angular) pieces ----------------
;; arms: ((direction width) ...) counter-clockwise.  First arm = inlet (direction = pi).
;; c: inner corner chamfer

(defun TAVA:Mod (a)
  (while (< a 0.0) (setq a (+ a (* 2.0 pi))))
  (while (>= a (* 2.0 pi)) (setq a (- a (* 2.0 pi))))
  a
)

;; left edge of arm i with right edge of arm j: (angle ti tj)
(defun TAVA:Kose (ki kj hi hj / fi a)
  (setq fi (TAVA:Mod (- (car kj) (car ki))))
  (if (< (abs (- fi pi)) 0.01)
    (progn
      (setq a (if (< (abs (- hi hj)) 0.01) 0.0 (max 25.0 (abs (- hi hj)))))
      (list pi a a)
    )
    (list fi
          (/ (+ (* hi (cos fi)) hj) (sin fi))
          (/ (+ hi (* hj (cos fi))) (sin fi)))
  )
)

;; arm lengths (centre to mouth)
(defun TAVA:Boylar (kollar c / n i j k sonuc boy)
  (setq n (length kollar) i 0)
  (repeat n
    (setq j (rem (1+ i) n)
          k (rem (+ i (1- n)) n)
          boy (max 0.0
                   (cadr (TAVA:Kose (nth i kollar) (nth j kollar)
                                    (* 0.5 (cadr (nth i kollar))) (* 0.5 (cadr (nth j kollar)))))
                   (caddr (TAVA:Kose (nth k kollar) (nth i kollar)
                                     (* 0.5 (cadr (nth k kollar))) (* 0.5 (cadr (nth i kollar))))))
          sonuc (append sonuc (list (+ boy c 50.0)))
          i (1+ i))
  )
  sonuc
)

;; point on an arm: centre o, along x, to the left y
(defun TAVA:KN (o yon x y)
  (TAVA:XY (polar (polar (list (car o) (cadr o) 0.0) yon x) (+ yon (* 0.5 pi)) y))
)

;; edge from arm i mouth to arm j mouth (fi_: inset for flange line)
(defun TAVA:Kenari (o ki kj li lj c fi_ / hi hj k f ti tj d leg sonuc)
  (setq f fi_
        hi (- (* 0.5 (cadr ki)) (if f (TAVA:Kenar (cadr ki)) 0.0))
        hj (- (* 0.5 (cadr kj)) (if f (TAVA:Kenar (cadr kj)) 0.0))
        k (TAVA:Kose ki kj hi hj)
        ti (cadr k)
        tj (caddr k)
        sonuc (list (TAVA:KN o (car ki) li hi)))
  (cond
    ;; opposite arms: taper
    ((= (car k) pi)
     (if (> ti 0.0)
       (setq sonuc (append sonuc (list (TAVA:KN o (car ki) ti hi)
                                       (TAVA:KN o (car kj) tj (- hj))))))
    )
    ;; inner corner: chamfered
    ((< (car k) pi)
     (setq d (- pi (car k))
           leg (if f
                 (+ c (* (TAVA:Kenar (min (cadr ki) (cadr kj)))
                         (- (TAVA:Tan (* 0.5 d)) (TAVA:Tan (* 0.25 d)))))
                 c))
     (setq sonuc (append sonuc (list (TAVA:KN o (car ki) (+ ti leg) hi))))
     (if (> leg 0.01)
       (setq sonuc (append sonuc (list (TAVA:KN o (car kj) (+ tj leg) (- hj))))))
    )
    ;; turns over 90 degrees: clip the outer corner
    ((> (car k) (+ (* 1.5 pi) 0.01))
     (setq leg (min hi hj))
     (setq sonuc (append sonuc (list (TAVA:KN o (car ki) (+ ti leg) hi)
                                     (TAVA:KN o (car kj) (+ tj leg) (- hj))))))
    ;; outer corner: sharp
    (t (setq sonuc (append sonuc (list (TAVA:KN o (car ki) ti hi)))))
  )
  (append sonuc (list (TAVA:KN o (car kj) lj (- hj))))
)

;; point inside polygon?
(defun TAVA:Icinde (p vl / a b ic)
  (setq a (last vl))
  (foreach b vl
    (if (and (not (eq (> (cadr a) (cadr p)) (> (cadr b) (cadr p))))
             (< (car p)
                (+ (car a) (/ (* (- (car b) (car a)) (- (cadr p) (cadr a)))
                              (- (cadr b) (cadr a))))))
      (setq ic (not ic))
    )
    (setq a b)
  )
  ic
)

;; draw a hole if it fits the outline and clears other holes; returns the centre list
(defun TAVA:SegD (p a b / dx dy l2 u)
  (setq dx (- (car b) (car a))
        dy (- (cadr b) (cadr a))
        l2 (+ (* dx dx) (* dy dy))
        u (if (> l2 0.0)
            (max 0.0 (min 1.0 (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) l2)))
            0.0))
  (distance (list (car p) (cadr p)) (list (+ (car a) (* u dx)) (+ (cadr a) (* u dy))))
)

;; list of consecutive point pairs
(defun TAVA:Pairs (l / r)
  (while (cdr l)
    (setq r (cons (list (car l) (cadr l)) r)
          l (cdr l))
  )
  r
)

;; obs: extra line segments (separator) the slot must keep clear of
(defun TAVA:OzelDelik (p yon vl dolu obs / bos c)
  (setq bos t
        c (list (car p) (cadr p) 0.0))
  (foreach q dolu
    (if (< (distance p q) 32.0) (setq bos nil))
  )
  (foreach sg obs
    (foreach sx '(-12.5 -10.0 -5.0 0.0 5.0 10.0 12.5)
      (if (< (TAVA:SegD (TAVA:XY (polar c yon sx)) (car sg) (cadr sg)) 6.0)
        (setq bos nil))
    )
  )
  ;; the slot plus a margin for the flange line must stay inside the outline
  (foreach sx '(21.0 -21.0)
    (foreach sy '(16.0 -16.0)
      (if (not (TAVA:Icinde (TAVA:XY (polar (polar c yon sx) (+ yon (* 0.5 pi)) sy)) vl))
        (setq bos nil))
    )
  )
  (if bos
    (progn
      (TAVA:Delik (car p) (cadr p) yon 25.0 7.0)
      (cons p dolu)
    )
    dolu
  )
)

(defun TAVA:Ozel (pt a kollar c kat nm / ad boylar o n i j kenar dis dolu x yon)
  (setq n (length kollar))
  (if nm
    (setq ad nm)
    (progn
      (setq ad "TRAY-CU")
      (foreach k kollar
        (setq ad (strcat ad "-A" (TAVA:N (/ (* (TAVA:Mod (car k)) 180.0) pi))
                         "W" (TAVA:N (cadr k))))
      )
    )
  )
  (setq ad (strcat ad "-C" (TAVA:N c) "-" (TAVA:TK kat)))
  (if (null (tblsearch "BLOCK" ad))
    (progn
      (setq boylar (TAVA:Boylar kollar c)
            o (list (car boylar) 0.0)
            i 0)
      (TAVA:BlokBasla ad)
      (repeat n
        (setq j (rem (1+ i) n))
        (setq kenar (TAVA:Kenari o (nth i kollar) (nth j kollar)
                                 (nth i boylar) (nth j boylar) c t))
        (TAVA:Poli (TAVA:P3 kenar) nil 0)
        (setq dis (append dis (TAVA:Kenari o (nth i kollar) (nth j kollar)
                                           (nth i boylar) (nth j boylar) c nil))
              i (1+ i))
      )
      (TAVA:Poli (TAVA:P3 dis) t 0)
      (setq i 0)
      (foreach k kollar
        (setq x (- (nth i boylar) 25.0) yon (car k))
        (while (>= x 0.0)
          (foreach s (TAVA:Siralar (cadr k))
            (setq dolu (TAVA:OzelDelik (TAVA:KN o yon x s) yon dis dolu nil))
          )
          (setq x (- x 50.0))
        )
        (setq i (1+ i))
      )
      (TAVA:BlokBitir)
    )
  )
  (TAVA:Ekle ad pt a kat)
)

;; ---------------- Chamfer elbow (single left / right turn) ----------------
;; Mitred elbow, outer corner clipped (chamfer).  Local frame: inlet mouth (0,0), +X.
;; sap: signed turn angle (+ left, - right).

(defun TAVA:DirsekC (pt a sap w sep kat / s q h fo tn e cc u nin d nd Kp Mp Op Ip
                                          A1 A3 A4 A5 A6 A7 ni ndi nc vl ad ys zs dd
                                          Cp cd S0 S3 x xmax p dolu angd sp obs)
  (setq s (if (> sap 0.0) 1.0 -1.0)
        q (abs sap)
        h (* 0.5 w)
        fo (TAVA:Kenar w)
        tn (TAVA:Tan (* 0.5 q))
        e (TAVA:ChE w q)
        cc (TAVA:ChCut w q e)
        ad (strcat "TRAY-EL-W" (TAVA:N w) "-A" (TAVA:N (/ (* q 180.0) pi))
                   (if (> s 0.0) "L" "R") "-C" (TAVA:N cc) (TAVA:SepAd sep) "-" (TAVA:TK kat)))
  (if (null (tblsearch "BLOCK" ad))
    (progn
      (setq u (list 1.0 0.0)
            nin (list 0.0 s)                         ; toward the turn centre
            d (list (cos q) (* s (sin q)))           ; outlet direction
            nd (list (- (sin q)) (* s (cos q)))      ; outlet normal, toward the turn centre
            Kp (list e 0.0)                          ; axis corner
            Mp (TAVA:V+ Kp (TAVA:V* d e))            ; outlet mouth centre
            A1 (list 0.0 (* s h))                    ; inlet mouth, inner side
            Ip (TAVA:V+ Kp (TAVA:V* (TAVA:V+ (TAVA:V* u (- tn)) nin) h))
            A3 (TAVA:V+ Mp (TAVA:V* nd h))
            A4 (TAVA:V- Mp (TAVA:V* nd h))
            Op (TAVA:V+ Kp (TAVA:V* (TAVA:V- (TAVA:V* u tn) nin) h))
            A5 (TAVA:V+ Op (TAVA:V* d cc))
            A6 (TAVA:V- Op (TAVA:V* u cc))
            A7 (list 0.0 (- (* s h)))
            vl (list A1 Ip A3 A4 A5 A6 A7)
            ni (TAVA:V* nin -1.0)
            ndi (TAVA:V* nd -1.0)
            nc (TAVA:Norm A6 A5 Kp))
      (TAVA:BlokBasla ad)
      ;; outline
      (TAVA:Poli (TAVA:P3 vl) t 0)
      ;; flange lines (inner side, outer side with the chamfer)
      (TAVA:Poli
        (TAVA:P3 (list (TAVA:V+ A1 (TAVA:V* ni fo))
                       (TAVA:OfsV Ip ni ndi fo)
                       (TAVA:V+ A3 (TAVA:V* ndi fo))))
        nil 0)
      (TAVA:Poli
        (TAVA:P3 (list (TAVA:V+ A7 (TAVA:V* nin fo))
                       (TAVA:OfsV A6 nin nc fo)
                       (TAVA:OfsV A5 nc nd fo)
                       (TAVA:V+ A4 (TAVA:V* nd fo))))
        nil 0)
      ;; separator
      (if sep
        (progn
          (setq ys (- h (* sep w))
                zs (* s ys)
                dd (+ h zs)
                Cp (TAVA:V+ Kp (TAVA:V* (TAVA:V+ (TAVA:V* u (- tn)) nin) zs))
                cd (+ cc (/ (- dd (/ dd (cos (* 0.5 q)))) (sin (* 0.5 q))))
                S0 (list 0.0 ys)
                S3 (TAVA:V+ Mp (TAVA:V* nd zs)))
          (setq sp (if (> cd 0.5)
                     (list S0 (TAVA:V- Cp (TAVA:V* u cd)) (TAVA:V+ Cp (TAVA:V* d cd)) S3)
                     (list S0 Cp S3)))
          (TAVA:Poli (TAVA:P3 sp) nil 0)
          (setq obs (TAVA:Pairs sp))
        )
      )
      ;; holes row by row: a row stops where it turns into the outlet arm
      (setq angd (* s q))
      (foreach y (TAVA:Rows w sep)
        (setq xmax (- e (* s y tn) 12.5)
              x 25.0)
        (while (<= x xmax)
          (setq dolu (TAVA:OzelDelik (list x y) 0.0 vl dolu obs))
          (setq p (TAVA:V+ (TAVA:V- Mp (TAVA:V* d x)) (TAVA:V* nd (* s y))))
          (setq dolu (TAVA:OzelDelik p angd vl dolu obs))
          (setq x (+ x 50.0))
        )
      )
      (TAVA:BlokBitir)
    )
  )
  (TAVA:Ekle ad pt a kat)
)

;; elbow for the current Bend setting
(defun TAVA:Elbow (pt a sap w r kat sep)
  (if (= *TAVA_BEND* "Chamfer")
    (TAVA:DirsekC pt a sap w sep kat)
    (TAVA:Dirsek pt a sap w r kat sep)
  )
)

;; ---------------- Rise / Drop element ----------------
;; Plan-view symbol: ladder rungs, an arrow pointing UPHILL, and a UP / DN label.
;; up = T: the outlet is higher than the inlet.  Widths may differ.

(defun TAVA:Rise (pt a w1 w2 len up dz kat / ad h1 h2 k1 k2 hx n i x wmin ah xt dr th hm txt)
  (setq ad (strcat (if up "TRAY-RISE-W" "TRAY-DROP-W") (TAVA:N w1) "-" (TAVA:N w2) "-L"
                   (TAVA:N len) "-H" (TAVA:N dz) "-" (TAVA:TK kat)))
  (if (null (tblsearch "BLOCK" ad))
    (progn
      (setq h1 (* 0.5 w1) h2 (* 0.5 w2)
            k1 (TAVA:Kenar w1) k2 (TAVA:Kenar w2)
            wmin (min w1 w2)
            hm (max h1 h2))
      (TAVA:BlokBasla ad)
      (TAVA:Poli (list (list 0.0 (- h1) 0.0) (list len (- h2) 0.0)
                       (list len h2 0.0) (list 0.0 h1 0.0)) t 0)
      (TAVA:Poli (list (list 0.0 (- (- h1 k1)) 0.0) (list len (- (- h2 k2)) 0.0)) nil 0)
      (TAVA:Poli (list (list 0.0 (- h1 k1) 0.0) (list len (- h2 k2) 0.0)) nil 0)
      ;; rungs
      (setq n (max 2 (fix (/ len 60.0))) i 1)
      (repeat n
        (setq x (* len (/ i (+ n 1.0)))
              hx (- (+ h1 (* (- h2 h1) (/ x len)))
                    (+ k1 (* (- k2 k1) (/ x len)))))
        (TAVA:Poli (list (list x (- hx) 0.0) (list x hx 0.0)) nil 0)
        (setq i (1+ i))
      )
      ;; arrow pointing uphill
      (setq dr (if up 1.0 -1.0)
            ah (max 20.0 (min (* 0.12 len) (* 0.4 wmin) 100.0))
            xt (if up (* 0.85 len) (* 0.15 len)))
      (TAVA:Poli (list (list (if up (* 0.15 len) (* 0.85 len)) 0.0 0.0)
                       (list (- xt (* dr ah)) 0.0 0.0)) nil 0)
      (TAVA:Poli (list (list xt 0.0 0.0)
                       (list (- xt (* dr ah)) (* 0.35 ah) 0.0)
                       (list (- xt (* dr ah)) (* -0.35 ah) 0.0)) t 0)
      ;; label
      (setq th (max 15.0 (min 60.0 (* 0.3 wmin)))
            txt (strcat (if up "UP" "DN")
                        (if (> dz 0.0)
                          (strcat " " (if up "+" "-") (itoa (fix (+ 0.5 dz))))
                          "")))
      (entmake
        (list '(0 . "TEXT") '(8 . "0") '(62 . 0)
              (list 10 (* 0.5 len) (+ hm (* 1.0 th)) 0.0)
              (cons 40 th) (cons 1 txt) '(72 . 1) '(73 . 2)
              (list 11 (* 0.5 len) (+ hm (* 1.0 th)) 0.0)))
      (TAVA:BlokBitir)
    )
  )
  (TAVA:Ekle ad pt a kat)
)

;; ---------------- Taper (reducer) ----------------
;; Widths may differ.  align = Center / Left / Right: the side that stays straight
;; (seen along the direction of the run).

(defun TAVA:Taper (pt a w1 w2 len align kat / ad h1 h2 k1 k2 yo vl x wl yc dolu kl1 kl2 kr1 kr2 nr i ara)
  (setq ad (strcat "TRAY-RED-W" (TAVA:N w1) "-" (TAVA:N w2) "-L" (TAVA:N len) "-"
                   (strcase align) "-" (TAVA:TK kat)))
  (if (null (tblsearch "BLOCK" ad))
    (progn
      (setq h1 (* 0.5 w1) h2 (* 0.5 w2)
            k1 (TAVA:Kenar w1) k2 (TAVA:Kenar w2)
            yo (cond ((= align "Left") (- h1 h2))
                     ((= align "Right") (- h2 h1))
                     (t 0.0))
            vl (list (list 0.0 (- h1)) (list len (- yo h2))
                     (list len (+ yo h2)) (list 0.0 h1)))
      (TAVA:BlokBasla ad)
      (TAVA:Poli (TAVA:P3 vl) t 0)
      ;; flange lines; the flush side keeps a constant offset so it stays parallel
      (setq kl1 k1 kl2 k2 kr1 k1 kr2 k2)
      (if (= align "Left") (setq kl1 (min k1 k2) kl2 (min k1 k2)))
      (if (= align "Right") (setq kr1 (min k1 k2) kr2 (min k1 k2)))
      (TAVA:Poli (list (list 0.0 (- h1 kl1) 0.0) (list len (- (+ yo h2) kl2) 0.0)) nil 0)
      (TAVA:Poli (list (list 0.0 (- (- h1 kr1)) 0.0) (list len (- yo (- h2 kr2)) 0.0)) nil 0)
      ;; holes: as many rows as fit the narrow end, spread out with the taper
      (setq nr (max 1 (fix (/ (- (min w1 w2) 30.0) 45.0)))
            x 25.0)
      (while (<= (+ x 12.5) len)
        (setq wl (+ w1 (* (- w2 w1) (/ x len)))
              yc (* yo (/ x len))
              ara (/ (- wl 30.0) nr)
              i 0)
        (repeat nr
          (setq dolu (TAVA:OzelDelik (list x (+ yc (* ara (- (+ i 0.5) (* 0.5 nr))))) 0.0 vl dolu nil))
          (setq i (1+ i))
        )
        (setq x (+ x 50.0))
      )
      (TAVA:BlokBitir)
    )
  )
  (TAVA:Ekle ad pt a kat)
)

;; ---------------- Run drawing ----------------

;; piece for a corner: (previous-length next-length arms)
;; arms nil -> plain elbow (Chamfer or Arc)
(defun TAVA:Gecis (sap w1 w2 r c / kollar boylar tg)
  (cond
    ((and (< (abs sap) 0.0087) (equal w1 w2 0.01)) (list 0.0 0.0 nil))
    ((equal w1 w2 0.01)
     (setq tg (TAVA:KoseBoy sap w1 r))
     (list tg tg nil))
    (t
     (if (< (abs sap) 0.0087) (setq sap 0.0))
     (setq kollar (list (list pi w1) (list sap w2))
           boylar (TAVA:Boylar kollar c))
     (list (car boylar) (cadr boylar) kollar))
  )
)

;; pts: axis points, ens: width of every segment.  Returns the drawn entities.
(defun TAVA:CizHat (pts ens r c kat sep / i n p0 p1 p2 a sap g tb boy liste w)
  (setq i 0 n (length pts) tb 0.0)
  (while (< i (1- n))
    (setq p0 (nth i pts)
          p1 (nth (1+ i) pts)
          w (nth i ens)
          a (angle p0 p1)
          g (list 0.0 0.0 nil)
          sap 0.0)
    (if (< (+ i 2) n)
      (setq p2 (nth (+ i 2) pts)
            sap (TAVA:Sapma (- (angle p1 p2) a))
            g (TAVA:Gecis sap w (nth (1+ i) ens) r c))
    )
    (setq boy (- (distance p0 p1) tb (car g)))
    (if (> boy 0.5)
      (setq liste (cons (TAVA:Duz (polar p0 a tb) a boy w kat sep) liste))
    )
    (if (> (car g) 0.0)
      (setq liste
        (cons (if (caddr g)
                (TAVA:Ozel (polar p1 a (- (car g))) a (caddr g) c kat)
                (TAVA:Elbow (polar p1 a (- (car g))) a sap w r kat sep))
              liste))
    )
    (setq tb (cadr g) i (1+ i))
  )
  liste
)

(defun TAVA:Sil (liste)
  (foreach e liste (if (entget e) (entdel e)))
)

;; can this point be added?  Returns a message if not, otherwise nil
(defun TAVA:Kontrol (pts ens p w r c / ters son onc a sap g bos w1)
  (setq ters (reverse pts)
        son (car ters)
        onc (cadr ters)
        w1 (last ens))
  (cond
    ((< (distance son p) 1.0) "Point is too close.")
    ((null onc) nil)
    (t
     (setq a (angle onc son)
           sap (TAVA:Sapma (- (angle son p) a)))
     (cond
       ((> (abs sap) (* 0.751 pi)) "Turn cannot exceed 135 degrees.")
       ((and (not (equal w1 w 0.01)) (> (abs sap) 0.0087) (< (abs sap) (/ pi 12.0)))
        "A turn that changes width must be 0 or at least 15 degrees.")
       (t
        (setq g (TAVA:Gecis sap w1 w r c)
              bos (- (distance onc son)
                     (if (caddr ters)
                       (cadr (TAVA:Gecis (TAVA:Sapma (- a (angle (caddr ters) onc)))
                                         (nth (- (length ens) 2) ens) w1 r c))
                       0.0)))
        (cond
          ((< bos (- (car g) 0.01))
           (strcat "Previous segment is too short for this turn. Needs "
                   (rtos (* *TAVA_SC* (car g)) 2 1) " drawing units, has "
                   (rtos (* *TAVA_SC* bos) 2 1) "."))
          ((< (distance son p) (- (cadr g) 0.01))
           (strcat "Go at least " (rtos (* *TAVA_SC* (cadr g)) 2 1) " drawing units for this turn."))
        ))
     )
    )
  )
)

;; add the point; extend the last segment when straight and same width
(defun TAVA:NoktaEkle (pts ens p w / ters)
  (setq ters (reverse pts))
  (if (and (cadr ters)
           (equal (last ens) w 0.01)
           (< (abs (TAVA:Sapma (- (angle (car ters) p)
                                  (angle (cadr ters) (car ters)))))
              0.0087))
    (list (reverse (cons p (cdr ters))) ens)
    (list (append pts (list p)) (append ens (list w)))
  )
)

;; ---------------- Settings and prompts ----------------

(setq *TAVA_SAVED* nil)

(defun TAVA:Varsayilan ()
  (if (or (null *TAVA_SC*) (<= *TAVA_SC* 0.0)) (setq *TAVA_SC* 0.1))
  (if (null *TAVA_W*) (setq *TAVA_W* 100.0))
  (if (not (member *TAVA_TIP* '("Weak" "Power" "UPS"))) (setq *TAVA_TIP* "Weak"))
  (if (not (member *TAVA_BEND* '("Chamfer" "Arc"))) (setq *TAVA_BEND* "Chamfer"))
  (if (null *TAVA_PAH*) (setq *TAVA_PAH* 100.0))
)

;; radius defaults to the width
(defun TAVA:R () (if *TAVA_R* *TAVA_R* *TAVA_W*))

;; ask a width (50-1000).  zero: allow 0 = no arm
(defun TAVA:EnSor (mesaj vars zero / v sonuc)
  (while (null sonuc)
    (initget 4)
    (setq v (getreal (strcat "\n" mesaj " <" (rtos vars 2 0) ">: ")))
    (cond
      ((null v) (setq sonuc vars))
      ((and zero (= v 0)) (setq sonuc 0.0))
      (t
       (setq v (TAVA:NormEn v))
       (if (and (>= v 50.0) (<= v 1000.0))
         (setq sonuc v)
         (princ "\nWidth must be between 50 and 1000 mm.")))
    )
  )
  sonuc
)

(defun TAVA:PahSor (/ v)
  (initget 4)
  (setq v (getreal (strcat "\nInner corner chamfer of custom pieces, mm <" (rtos *TAVA_PAH* 2 0) ">: ")))
  (if v (setq *TAVA_PAH* v))
)

;; "1/3", "0.33", "0,33" -> number or nil
(defun TAVA:ParseRatio (s / p a b)
  (setq s (vl-string-subst "." "," s)
        p (vl-string-position 47 s))
  (if p
    (progn
      (setq a (atof (substr s 1 p))
            b (atof (substr s (+ p 2))))
      (if (> b 0.0) (/ a b))
    )
    (atof s)
  )
)

;; separator on / off and its position (ratio from the left)
(defun TAVA:SepSor (/ s r ok str def)
  (initget "Yes No")
  (setq s (getkword (strcat "\nSeparator [Yes/No] <" (if *TAVA_SEP* "Yes" "No") ">: ")))
  (cond
    ((= s "No") (setq *TAVA_SEP* nil))
    ((or (= s "Yes") (and (null s) *TAVA_SEP*))
     (setq def (if *TAVA_SEP* *TAVA_SEP* 0.5) ok nil)
     (while (not ok)
       (setq str (getstring (strcat "\nSeparator position from the left, e.g. 1/3 or 0.33 <"
                                    (rtos def 2 3) ">: ")))
       (if (= str "")
         (setq r def ok t)
         (progn
           (setq r (TAVA:ParseRatio str))
           (if (and r (>= r 0.05) (<= r 0.95))
             (setq ok t)
             (princ "\nRatio must be between 0.05 and 0.95.")
           )
         )
       )
     )
     (setq *TAVA_SEP* r))
  )
)

(defun TAVA:TipSor (mesaj / v)
  (initget "Weak Power Ups")
  (setq v (getkword (strcat "\n" mesaj " [Weak/Power/UPS] <" *TAVA_TIP* ">: ")))
  (cond
    ((= v "Ups") (setq *TAVA_TIP* "UPS"))
    (v (setq *TAVA_TIP* v))
  )
)

(defun TAVA:Ayar (kw / v)
  (cond
    ((= kw "Width")
     (setq *TAVA_W* (TAVA:EnSor "Tray width (mm)" *TAVA_W* nil)))
    ((= kw "Radius")
     (initget 6)
     (setq v (getreal (strcat "\nInner radius for arc elbows, tees and crosses, mm <" (rtos (TAVA:R) 2 0) ">: ")))
     (if v (setq *TAVA_R* v)))
    ((= kw "Type") (TAVA:TipSor "Tray type"))
    ((= kw "Bend")
     (initget "Chamfer Arc")
     (setq v (getkword (strcat "\nElbow shape [Chamfer/Arc] <" *TAVA_BEND* ">: ")))
     (if v (setq *TAVA_BEND* v))
     (if (= *TAVA_BEND* "Chamfer")
       (progn
         (initget 4)
         (setq v (getreal (strcat "\nOuter corner chamfer size, mm, 0 = automatic <"
                                  (rtos (if *TAVA_CHF* *TAVA_CHF* 0.0) 2 0) ">: ")))
         (if v (setq *TAVA_CHF* v))
       )
     ))
    ((= kw "Sep") (TAVA:SepSor))
    ((= kw "Unit")
     (initget 6)
     (setq v (getreal (strcat "\nDrawing units per 1 real mm (1 unit = 1 cm -> 0.1) <" (rtos *TAVA_SC* 2 4) ">: ")))
     (if v (setq *TAVA_SC* v)))
  )
)

;; first point prompt with setting options
(defun TAVA:PickStart (mesaj / p devam)
  (setq devam t)
  (while devam
    (princ (strcat "\nWidth=" (rtos *TAVA_W* 2 0) "  Radius=" (rtos (TAVA:R) 2 0)
                   "  Type=" *TAVA_TIP* "  Bend=" *TAVA_BEND*
                   "  Separator=" (if *TAVA_SEP* (rtos *TAVA_SEP* 2 3) "off")
                   "  Unit=" (rtos *TAVA_SC* 2 4)))
    (initget "Width Radius Type Bend Sep Unit")
    (setq p (getpoint (strcat "\n" mesaj " or [Width/Radius/Type/Bend/Sep/Unit]: ")))
    (if (= (type p) 'STR)
      (TAVA:Ayar p)
      (setq devam nil)
    )
  )
  (if p (TAVA:ToMM p))
)

;; mouth point + direction + layer for a single piece: (pt angle layer) or nil
(defun TAVA:PickAt (mesaj / p a)
  (setq p (TAVA:PickStart mesaj))
  (if p
    (progn
      (setq a (getangle (TAVA:ToDr p) "\nDirection the tray runs in <0>: "))
      (if (null a) (setq a 0.0))
      ;; getangle is measured from ANGBASE
      (list p (+ a (getvar "ANGBASE")) (TAVA:Katman *TAVA_TIP*))
    )
  )
)

;; ---------------- Editable runs ----------------

(defun TAVA:AppId ()
  (if (null (tblsearch "APPID" "TRAY")) (regapp "TRAY"))
)

(defun TAVA:AxisLayer (/ ad lo)
  (setq ad "TRAY-AXIS")
  (if (null (tblsearch "LAYER" ad))
    (progn
      (entmake
        (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
              '(100 . "AcDbLayerTableRecord") (cons 2 ad) '(70 . 0) '(62 . -8))
      )
      ;; the layer starts switched OFF (the line is only needed for grip editing); not plotted (ignored if this AutoCAD refuses)
      (if (setq lo (tblobjname "LAYER" ad))
        (vl-catch-all-apply 'entmod (list (append (entget lo) '((290 . 0)))))
      )
    )
  )
  ad
)

;; extended data of an axis line: scale, radius, chamfer, separator, outer chamfer,
;; type, bend, then one width per segment
(defun TAVA:AxisXD (sc r c sep chf tip bend ens / l w)
  (setq l (list "TRAY" (cons 1000 "RUN") (cons 1040 sc) (cons 1040 r) (cons 1040 c)
                (cons 1040 (if sep sep 0.0)) (cons 1040 (if chf chf 0.0))
                (cons 1000 tip) (cons 1000 bend)))
  (foreach w ens (setq l (append l (list (cons 1040 w)))))
  (list -3 l)
)

;; pairs of the TRAY extended data of entity e (after the application name)
(defun TAVA:XD (e / x)
  (setq x (assoc -3 (entget e '("TRAY"))))
  (if x (cdr (car (cdr x))))
)

;; draws the axis line, returns its handle
(defun TAVA:MakeAxis (pts ens r c sep tip / data p w)
  (TAVA:AppId)
  (setq data (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 (TAVA:AxisLayer))
                   '(100 . "AcDbPolyline") (cons 90 (length pts)) '(70 . 0)
                   (cons 38 (caddr (trans (TAVA:ToDr (car pts)) 1 0)))))
  (foreach p pts
    (setq w (trans (TAVA:ToDr p) 1 0))
    (setq data (append data (list (list 10 (car w) (cadr w)))))
  )
  (setq data (append data (list (TAVA:AxisXD *TAVA_SC* r c sep *TAVA_CHF* tip *TAVA_BEND* ens))))
  (if (entmake data)
    (cdr (assoc 5 (entget (entlast))))
  )
)

;; settings that a command changes temporarily; restored on normal end and on Esc / errors
(defun TAVA:Save ()
  (setq *TAVA_SAVED* (list *TAVA_SC* *TAVA_BEND* *TAVA_CHF* *TAVA_W* *TAVA_TIP* *TAVA_SEP* *TAVA_R*))
)
(defun TAVA:Restore ()
  (if *TAVA_SAVED*
    (setq *TAVA_SC* (nth 0 *TAVA_SAVED*)
          *TAVA_BEND* (nth 1 *TAVA_SAVED*)
          *TAVA_CHF* (nth 2 *TAVA_SAVED*)
          *TAVA_W* (nth 3 *TAVA_SAVED*)
          *TAVA_TIP* (nth 4 *TAVA_SAVED*)
          *TAVA_SEP* (nth 5 *TAVA_SAVED*)
          *TAVA_R* (nth 6 *TAVA_SAVED*)
          *TAVA_SAVED* nil)
  )
)
(defun TAVA:Err (msg)
  (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
    (princ (strcat "\nError: " msg)))
  (TAVA:Restore)
  (princ)
)

;; axis line + tags for a drawn run; returns the axis handle (or nil, with a message)
(defun TAVA:TagRun (pts ens r c sep tip pieces / hnd bad res e)
  (setq hnd (vl-catch-all-apply 'TAVA:MakeAxis (list pts ens r c sep tip)))
  (cond
    ((vl-catch-all-error-p hnd)
     (princ (strcat "\nCould not create the axis line: " (vl-catch-all-error-message hnd)))
     nil)
    ((null hnd)
     (princ "\nCould not create the axis line, so this run cannot be edited later.")
     nil)
    (t
     (setq bad 0)
     (foreach e pieces
       (setq res (vl-catch-all-apply 'TAVA:Tag (list e hnd)))
       (if (or (vl-catch-all-error-p res) (null (TAVA:XD e)))
         (setq bad (1+ bad)))
     )
     (if (> bad 0)
       (princ (strcat "\n" (itoa bad) " piece(s) could not be tagged for editing.")))
     hnd)
  )
)

;; draw a whole run with its axis line (uses the current scale / bend settings)
(defun TAVA:BuildRun (pts ens r c sep tip / new)
  (setq new (TAVA:CizHat pts ens r c (TAVA:Katman tip) sep))
  (if new (TAVA:TagRun pts ens r c sep tip new))
  new
)

;; first n items / all but the first n items
(defun TAVA:Take (l n / r)
  (while (and l (> n 0))
    (setq r (append r (list (car l))) l (cdr l) n (1- n))
  )
  r
)
(defun TAVA:Drop (l n)
  (while (and l (> n 0)) (setq l (cdr l) n (1- n)))
  l
)

;; corner lengths (previous next kollar) at every vertex
(defun TAVA:Gv (pts ens r c / n i sap g gv)
  (setq n (length pts) i 0)
  (while (< i n)
    (setq g (list 0.0 0.0 nil))
    (if (and (> i 0) (< i (1- n)))
      (setq sap (TAVA:Sapma (- (angle (nth i pts) (nth (1+ i) pts))
                               (angle (nth (1- i) pts) (nth i pts))))
            g (TAVA:Gecis sap (nth (1- i) ens) (nth i ens) r c))
    )
    (setq gv (append gv (list g))
          i (1+ i))
  )
  gv
)

;; nearest segment to point p: (index distance-along distance-to-segment)
(defun TAVA:NearSeg (pts p / i best bd a b len t0 q d)
  (setq i 0 bd 1.0e99)
  (while (< i (1- (length pts)))
    (setq a (nth i pts)
          b (nth (1+ i) pts)
          len (distance (TAVA:XY a) (TAVA:XY b))
          t0 (/ (+ (* (- (car p) (car a)) (- (car b) (car a)))
                   (* (- (cadr p) (cadr a)) (- (cadr b) (cadr a))))
                (* len len))
          t0 (max 0.0 (min 1.0 t0))
          q (list (+ (car a) (* t0 (- (car b) (car a))))
                  (+ (cadr a) (* t0 (- (cadr b) (cadr a)))))
          d (distance (TAVA:XY p) q))
    (if (< d bd) (setq bd d best (list i (* t0 len) d)))
    (setq i (1+ i))
  )
  best
)

;; mark a piece as belonging to the run with axis handle hnd
(defun TAVA:Tag (e hnd)
  (TAVA:AppId)
  (entmod (append (entget e)
                  (list (list -3 (list "TRAY" (cons 1000 "PC") (cons 1005 hnd))))))
)

(defun TAVA:RunPieces (hnd / ss i e x res)
  (setq i 0)
  (if (setq ss (ssget "X" '((0 . "INSERT") (-3 ("TRAY")))))
    (while (< i (sslength ss))
      (setq e (ssname ss i)
            x (TAVA:XD e))
      (if (and x (= (cdr (car x)) "PC") (= (cdr (assoc 1005 x)) hnd))
        (setq res (cons e res)))
      (setq i (1+ i))
    )
  )
  res
)

;; vertices (UCS, drawing units) and settings of an axis line
(defun TAVA:ReadAxis (ax / ed vals pts z i ens pr)
  (setq ed (entget ax)
        vals (mapcar 'cdr (TAVA:XD ax))
        z (cdr (assoc 38 ed)))
  (foreach pr ed
    (if (= (car pr) 10)
      (setq pts (cons (trans (list (cadr pr) (caddr pr) (if z z 0.0)) 0 1) pts)))
  )
  (setq i 8)
  (while (nth i vals)
    (setq ens (append ens (list (nth i vals)))
          i (1+ i))
  )
  (list (reverse pts) ens (nth 2 vals) (nth 3 vals) (nth 4 vals) (nth 5 vals)
        (nth 6 vals) (nth 7 vals) (nth 1 vals))
)

;; one width per segment
(defun TAVA:FitEns (ens n / res i)
  (setq i 0)
  (while (< i n)
    (setq res (append res (list (if (nth i ens) (nth i ens) (last ens))))
          i (1+ i))
  )
  res
)

;; checks that every segment is long enough for its corners; message or nil
(defun TAVA:ValidRun (pts ens r c / n i sap g gv msg s need len)
  (setq n (length pts) i 0)
  (while (< i n)
    (setq g (list 0.0 0.0 nil))
    (if (and (> i 0) (< i (1- n)))
      (progn
        (setq sap (TAVA:Sapma (- (angle (nth i pts) (nth (1+ i) pts))
                                 (angle (nth (1- i) pts) (nth i pts)))))
        (cond
          ((> (abs sap) (* 0.751 pi))
           (setq msg (strcat "Turn at vertex " (itoa (1+ i)) " exceeds 135 degrees.")))
          ((and (not (equal (nth (1- i) ens) (nth i ens) 0.01))
                (> (abs sap) 0.0087) (< (abs sap) (/ pi 12.0)))
           (setq msg (strcat "Vertex " (itoa (1+ i))
                             ": a turn that changes width must be 0 or at least 15 degrees.")))
          (t (setq g (TAVA:Gecis sap (nth (1- i) ens) (nth i ens) r c)))
        )
      )
    )
    (setq gv (append gv (list g))
          i (1+ i))
  )
  (setq s 0)
  (while (and (null msg) (< s (1- n)))
    (setq need (+ (cadr (nth s gv)) (car (nth (1+ s) gv)))
          len (distance (nth s pts) (nth (1+ s) pts)))
    (if (or (< len 1.0) (< len (- need 0.01)))
      (setq msg (strcat "Segment " (itoa (1+ s)) " is too short for its corners. Needs "
                        (rtos (* *TAVA_SC* (max need 1.0)) 2 1) " drawing units, has "
                        (rtos (* *TAVA_SC* len) 2 1) ".")))
    (setq s (1+ s))
  )
  msg
)

;; rebuild the pieces of the run whose axis line is ax; T if done
(defun TAVA:Regen (ax / *error* d pts ens r c sep chf tip bend sc hnd osc ob ochf msg new ed e)
  (defun *error* (m) (TAVA:Err m))
  (TAVA:Save)
  (setq d (TAVA:ReadAxis ax)
        hnd (cdr (assoc 5 (entget ax)))
        ens (nth 1 d) r (nth 2 d) c (nth 3 d) sep (nth 4 d) chf (nth 5 d)
        tip (nth 6 d) bend (nth 7 d) sc (nth 8 d)
        osc *TAVA_SC* ob *TAVA_BEND* ochf *TAVA_CHF*)
  (if (<= sep 0.0) (setq sep nil))
  (setq *TAVA_SC* sc
        *TAVA_BEND* bend
        *TAVA_CHF* (if (> chf 0.0) chf nil))
  (setq pts (mapcar 'TAVA:ToMM (car d))
        ens (TAVA:FitEns ens (1- (length pts))))
  (setq msg (if (< (length pts) 2)
              "The axis line needs at least two vertices."
              (TAVA:ValidRun pts ens r c)))
  (if msg
    (princ (strcat "\n" msg " Run not changed."))
    (progn
      (TAVA:Sil (TAVA:RunPieces hnd))
      (setq new (TAVA:CizHat pts ens r c (TAVA:Katman tip) sep))
      (foreach e new (TAVA:Tag e hnd))
      (setq ed (entget ax '("TRAY")))
      (entmod (subst (TAVA:AxisXD sc r c sep chf tip bend ens) (assoc -3 ed) ed))
      (princ (strcat "\nRun rebuilt: " (itoa (length new)) " piece(s)."))
    )
  )
  (TAVA:Restore)
  (null msg)
)

;; change the stored type of the run with axis ax
(defun TAVA:AxisTip (ax tip / ed x l k pr)
  (if (and ax (entget ax))
    (progn
      (setq ed (entget ax '("TRAY"))
            x (cdr (car (cdr (assoc -3 ed))))
            k 0)
      (foreach pr x
        (setq l (append l (list (if (= k 6) (cons 1000 tip) pr)))
              k (1+ k))
      )
      (entmod (subst (list -3 (cons "TRAY" l)) (assoc -3 ed) ed))
    )
  )
)

;; select a run (any tagged piece or its axis line): (axis pick-point), "All", or nil
(defun TAVA:SelRun (msg loose / sel x ax nm)
  (setq sel (entsel msg))
  (cond
    ((null sel) nil)
    ((= (type sel) 'STR) sel)
    (t
     (setq x (TAVA:XD (car sel)))
     (cond
       ((and x (= (cdr (car x)) "TEE"))
        (if (eq loose 'TEE)
          (list nil (cadr sel) (car sel) "TEE")
          (progn (princ "\nThat is a tee/cross piece. Use TRAYEDIT or TRAYTEEEDIT to change its arms and widths.") nil)))
       ((null x)
        (setq nm (cdr (assoc 2 (entget (car sel)))))
        (cond
          ((and (eq loose t) (TAVA:StraightInfo (car sel)))
           (list nil (cadr sel) (car sel)))
          ((and nm (wcmatch (strcase nm) "TRAY-*,TR_*,TV2_*"))
           (princ (strcat "\nThis piece (" nm ") has no run data, so it cannot be edited as part of a run. "
                          "Runs drawn with TRAY in this version can; pieces from TRAYPIECE / TRAYCUSTOM and older drawings cannot. "
                          "TRAYLEN and TRAYTEE still work on single straight pieces."))
           nil)
          (t (princ "\nThat is not a tray piece.") nil)
        ))
       ((= (cdr (car x)) "RUN") (list (car sel) (cadr sel)))
       (t
        (setq ax (handent (cdr (assoc 1005 x))))
        (if (and ax (entget ax))
          (list ax (cadr sel))
          (progn (princ "\nThe axis line of this run was deleted.") nil)))
     ))
  )
)

;; ---------------- Tee / cross pieces with their own arm widths ----------------
;; Arms are named from the inlet: INLET, RIGHT, STRAIGHT, LEFT (travel direction).
;; A width of 0 means the arm does not exist.  Equal widths give the round-cornered
;; tee/cross; different widths give the angular custom piece.

(defun TAVA:TeeKollar (wi wr ws wl / q k)
  (setq q (* 0.5 pi)
        k (list (list pi wi)))
  (if (> wr 0.0) (setq k (append k (list (list (- q) wr)))))
  (if (> ws 0.0) (setq k (append k (list (list 0.0 ws)))))
  (if (> wl 0.0) (setq k (append k (list (list q wl)))))
  k
)

;; ek code of the round-cornered pieces, or nil when the widths/arms need the angular piece
(defun TAVA:TeeEk (wi wr ws wl / n)
  (if (and (> wi 0.0)
           (or (= wr 0.0) (equal wr wi 0.05))
           (or (= ws 0.0) (equal ws wi 0.05))
           (or (= wl 0.0) (equal wl wi 0.05)))
    (cond
      ((and (> wr 0.0) (> ws 0.0) (> wl 0.0)) "X")
      ((and (> wr 0.0) (> ws 0.0) (= wl 0.0)) "TR")
      ((and (= wr 0.0) (> ws 0.0) (> wl 0.0)) "TL")
      ((and (> wr 0.0) (= ws 0.0) (> wl 0.0)) "TB")
    )
  )
)

;; centre-to-mouth lengths (inlet right straight left), mm; 0 for missing arms
(defun TAVA:TeeLens (wi wr ws wl r c / ek m bo k res)
  (setq ek (TAVA:TeeEk wi wr ws wl))
  (if ek
    (progn
      (setq m (+ (* 0.5 wi) r))
      (list m (if (> wr 0.0) m 0.0) (if (> ws 0.0) m 0.0) (if (> wl 0.0) m 0.0))
    )
    (progn
      (setq bo (TAVA:Boylar (TAVA:TeeKollar wi wr ws wl) c)
            k 1
            res (list (car bo)))
      (foreach w (list wr ws wl)
        (if (> w 0.0)
          (progn (setq res (append res (list (nth k bo)))) (setq k (1+ k)))
          (setq res (append res (list 0.0)))
        )
      )
      res
    )
  )
)

(defun TAVA:TeeName (wi wr ws wl)
  (strcat "TRAY-TEE-I" (TAVA:N wi) "-S" (TAVA:N ws) "-L" (TAVA:N wl) "-R" (TAVA:N wr))
)

;; make the piece (inlet mouth at pt, run direction a) and tag it for TRAYTEEEDIT
(defun TAVA:TeePiece (pt a wi wr ws wl r c kat tip / ek e)
  (setq ek (TAVA:TeeEk wi wr ws wl))
  (if ek
    (TAVA:Kavsak pt a (list t (if (> wr 0.0) t) (if (> ws 0.0) t) (if (> wl 0.0) t)) wi r kat ek)
    (TAVA:Ozel pt a (TAVA:TeeKollar wi wr ws wl) c kat (TAVA:TeeName wi wr ws wl))
  )
  (setq e (entlast))
  (TAVA:AppId)
  (entmod (append (entget e)
                  (list (list -3 (list "TRAY" (cons 1000 "TEE") (cons 1040 *TAVA_SC*)
                                       (cons 1040 r) (cons 1040 c) (cons 1000 tip)
                                       (cons 1040 wi) (cons 1040 wr) (cons 1040 ws) (cons 1040 wl))))))
  e
)

;; ask side / branch width: (side branchside branchwidth); outlet width defaults to w
(defun TAVA:TeeAsk (w / side bs bw)
  (initget "Left Right Cross")
  (setq side (getkword "\nBranch side [Left/Right/Cross] <Left>: "))
  (if (null side) (setq side "Left"))
  (setq bs side)
  (if (= side "Cross")
    (progn
      (initget "Left Right")
      (setq bs (getkword "\nDraw the branch on [Left/Right] <Left>: "))
      (if (null bs) (setq bs "Left"))
    )
  )
  (setq bw (TAVA:EnSor "Branch (outlet) width" w nil))
  (list side bs bw)
)

;; draw the branch from a tee: mouth point and direction in mm / radians
(defun TAVA:TeeBranch (cpt a bs lens bw tip r)
  (setq *TAVA_W* bw *TAVA_TIP* tip *TAVA_SEP* nil *TAVA_R* r)
  (princ "\nDraw the branch from the tee (Enter on the first prompt to skip it).")
  (if (= bs "Left")
    (TAVA:Draw (polar cpt (+ a (* 0.5 pi)) (nth 3 lens)) (+ a (* 0.5 pi)))
    (TAVA:Draw (polar cpt (- a (* 0.5 pi)) (nth 1 lens)) (- a (* 0.5 pi)))
  )
)

;; put a tee into run ax, then let the user draw the branch
(defun TAVA:MakeTee (ax pk / *error* d pts ens r c sep chf tip bend sc osc ob ochf ow ot os orr
                            hnd p near seg dist w m a len gv c1 c2 ask side bs bw kat cpt
                            lens li lo wr wl inlet outlet lp rp lens2 rens msg ent)
  (defun *error* (m) (TAVA:Err m))
  (TAVA:Save)
  (setq d (TAVA:ReadAxis ax)
        hnd (cdr (assoc 5 (entget ax)))
        ens (nth 1 d) r (nth 2 d) c (nth 3 d) sep (nth 4 d) chf (nth 5 d)
        tip (nth 6 d) bend (nth 7 d) sc (nth 8 d))
  (if (<= sep 0.0) (setq sep nil))
  (setq *TAVA_SC* sc
        *TAVA_BEND* bend
        *TAVA_CHF* (if (> chf 0.0) chf nil))
  (setq pts (mapcar 'TAVA:ToMM (car d))
        ens (TAVA:FitEns ens (1- (length pts)))
        msg (if (< (length pts) 2)
              "The axis line needs at least two vertices."
              (TAVA:ValidRun pts ens r c)))
  (if (null msg)
    (progn
      (setq p (getpoint "\nTee center point on the run <use the picked point>: "))
      (setq p (TAVA:ToMM (if p p pk))
            near (TAVA:NearSeg pts p)
            seg (car near)
            dist (cadr near)
            w (nth seg ens)
            a (angle (nth seg pts) (nth (1+ seg) pts))
            len (distance (TAVA:XY (nth seg pts)) (TAVA:XY (nth (1+ seg) pts)))
            gv (TAVA:Gv pts ens r c)
            c1 (cadr (nth seg gv))
            c2 (car (nth (1+ seg) gv)))
      (if (> (caddr near) (+ w 1.0))
        (setq msg "That point is not on the run.")
        (progn
          (setq ask (TAVA:TeeAsk w)
                side (car ask) bs (cadr ask) bw (caddr ask)
                wr (if (or (= side "Right") (= side "Cross")) bw 0.0)
                wl (if (or (= side "Left") (= side "Cross")) bw 0.0)
                lens (TAVA:TeeLens w wr w wl r *TAVA_PAH*)
                li (car lens) lo (caddr lens))
          (cond
            ((< (- len c2 c1) (+ li lo))
             (setq msg (strcat "This segment is too short for this tee (needs "
                               (rtos (* sc (+ c1 c2 li lo)) 2 1) " drawing units, has "
                               (rtos (* sc len) 2 1) ").")))
            ((or (< (- dist li) (- c1 0.01)) (> (+ dist lo) (+ (- len c2) 0.01)))
             (setq msg (strcat "No room for a tee there. On this segment pick between "
                               (rtos (* sc (+ c1 li)) 2 1) " and " (rtos (* sc (- len c2 lo)) 2 1)
                               " drawing units from its start.")))
          )
        )
      )
    )
  )
  (if msg
    (princ (strcat "\n" msg))
    (progn
      (setq cpt (polar (nth seg pts) a dist)
            inlet (polar cpt a (- li))
            outlet (polar cpt a lo)
            kat (TAVA:Katman tip)
            lp (append (TAVA:Take pts (1+ seg)) (list inlet))
            lens2 (TAVA:Take ens (1+ seg))
            rp (cons outlet (TAVA:Drop pts (1+ seg)))
            rens (TAVA:Drop ens seg))
      (if (and (= seg 0) (< (distance (TAVA:XY (car pts)) (TAVA:XY inlet)) 1.0)) (setq lp nil))
      (if (and (= seg (- (length pts) 2))
               (< (distance (TAVA:XY outlet) (TAVA:XY (last pts))) 1.0))
        (setq rp nil))
      ;; replace the run by its two halves and the tee
      (TAVA:Sil (TAVA:RunPieces hnd))
      (entdel ax)
      (if lp (TAVA:BuildRun lp lens2 r c sep tip))
      (if rp (TAVA:BuildRun rp rens r c sep tip))
      (TAVA:TeePiece inlet a w wr w wl r *TAVA_PAH* kat tip)
      (TAVA:TeeBranch cpt a bs lens bw tip r)
    )
  )
  (TAVA:Restore)
)

;; ---------------- Plain straight pieces (no run data needed) ----------------

;; "12p5" -> 12.5
(defun TAVA:UnN (str / p)
  (if (setq p (vl-string-position 112 str))
    (+ (atof (substr str 1 p)) (/ (atof (substr str (+ p 2))) 10.0))
    (atof str)
  )
)
(defun TAVA:SplitDash (str / p res)
  (while (setq p (vl-string-position 45 str))
    (setq res (append res (list (substr str 1 p)))
          str (substr str (+ p 2)))
  )
  (append res (list str))
)
(defun TAVA:SplitUS (str / p res)
  (while (setq p (vl-string-position 95 str))
    (setq res (append res (list (substr str 1 p)))
          str (substr str (+ p 2)))
  )
  (append res (list str))
)

;; straight piece: (width length point(mm) angle scale separator layer), or nil
(defun TAVA:StraightInfo (e / ed nm tk w len sep pt a sc)
  (setq ed (entget e)
        nm (cdr (assoc 2 ed)))
  (if (and nm
           (= (cdr (assoc 0 ed)) "INSERT")
           (or (wcmatch (strcase nm) "TRAY-ST-*") (wcmatch (strcase nm) "TR_ST_*") (wcmatch (strcase nm) "TV2_DUZ_*")))
    (progn
      (if (wcmatch (strcase nm) "TRAY-ST-*")
        ;; TRAY-ST-W100-L1500[-SEP50]-WK
        (setq tk (TAVA:SplitDash nm)
              w (TAVA:UnN (substr (nth 2 tk) 2))
              len (TAVA:UnN (substr (nth 3 tk) 2))
              sep (if (wcmatch (nth 4 tk) "SEP*") (/ (TAVA:UnN (substr (nth 4 tk) 4)) 100.0)))
        (setq tk (TAVA:SplitUS nm)
              w (/ (atof (nth 2 tk)) 10.0)
              len (/ (atof (nth 3 tk)) 10.0)
              sep (if (nth 4 tk) (/ (atof (substr (nth 4 tk) 2)) 1000.0))))
      (setq sc (cdr (assoc 41 ed))
            pt (trans (cdr (assoc 10 ed)) 0 1)
            a (angle '(0.0 0.0 0.0)
                     (trans (list (cos (cdr (assoc 50 ed))) (sin (cdr (assoc 50 ed))) 0.0) 0 1 t)))
      (list w len (list (/ (car pt) sc) (/ (cadr pt) sc) (/ (caddr pt) sc)) a sc sep
            (cdr (assoc 8 ed)))
    )
  )
)

(defun TAVA:LayerTip (l)
  (cond ((= l "TRAY-POWER") "Power") ((= l "TRAY-UPS") "UPS") (t "Weak"))
)

;; lengthen / shorten one straight piece
(defun TAVA:LenStraight (e pk / *error* si w len pt a sc sep kat osc pkm dir tpar atstart fixed r2 del tot nl wp)
  (defun *error* (m) (TAVA:Err m))
  (TAVA:Save)
  (setq si (TAVA:StraightInfo e)
        w (nth 0 si) len (nth 1 si) pt (nth 2 si) a (nth 3 si) sc (nth 4 si)
        sep (nth 5 si) kat (nth 6 si)
        osc *TAVA_SC*)
  (setq *TAVA_SC* sc)
  (setq pkm (TAVA:ToMM pk)
        dir (list (cos a) (sin a))
        tpar (+ (* (- (car pkm) (car pt)) (car dir)) (* (- (cadr pkm) (cadr pt)) (cadr dir)))
        atstart (< tpar (* 0.5 len))
        fixed (if atstart (polar pt a len) pt))
  (princ (strcat "\nCurrent length: " (rtos (* sc len) 2 2)
                 " drawing units. The pieces it connects to do not move."))
  (initget "Delta Total")
  (setq r2 (getpoint (TAVA:ToDr fixed) "\nNew end point or [Delta/Total]: "))
  (cond
    ((null r2) nil)
    ((= r2 "Delta")
     (setq del (getreal "\nChange in length (negative shortens): "))
     (if del (setq nl (+ len (/ del sc)))))
    ((= r2 "Total")
     (setq tot (getreal "\nNew length: "))
     (if tot (setq nl (/ tot sc))))
    (t
     (setq wp (TAVA:ToMM r2)
           nl (if atstart
                (+ (* (- (car fixed) (car wp)) (car dir)) (* (- (cadr fixed) (cadr wp)) (cadr dir)))
                (+ (* (- (car wp) (car fixed)) (car dir)) (* (- (cadr wp) (cadr fixed)) (cadr dir))))))
  )
  (cond
    ((null nl) nil)
    ((< nl 1.0) (princ "\nThe piece cannot be that short."))
    (t
     (entdel e)
     (if atstart
       (TAVA:Duz (polar fixed a (- nl)) a nl w kat sep)
       (TAVA:Duz pt a nl w kat sep))
    )
  )
  (TAVA:Restore)
)

;; put a tee into one straight piece, then let the user draw the branch
(defun TAVA:TeeStraight (e pk / *error* si w len pt a sc sep kat tip h r p pm dist
                               ask side bs bw wr wl lens li lo cpt inlet outlet ll rl)
  (defun *error* (m) (TAVA:Err m))
  (TAVA:Save)
  (setq si (TAVA:StraightInfo e)
        w (nth 0 si) len (nth 1 si) pt (nth 2 si) a (nth 3 si) sc (nth 4 si)
        sep (nth 5 si) kat (nth 6 si) tip (TAVA:LayerTip kat)
        r (if *TAVA_R* *TAVA_R* w))
  (setq *TAVA_SC* sc)
  (setq p (getpoint "\nTee center point on the piece <use the picked point>: "))
  (setq pm (TAVA:ToMM (if p p pk))
        dist (+ (* (- (car pm) (car pt)) (cos a)) (* (- (cadr pm) (cadr pt)) (sin a)))
        ask (TAVA:TeeAsk w)
        side (car ask) bs (cadr ask) bw (caddr ask)
        wr (if (or (= side "Right") (= side "Cross")) bw 0.0)
        wl (if (or (= side "Left") (= side "Cross")) bw 0.0)
        lens (TAVA:TeeLens w wr w wl r *TAVA_PAH*)
        li (car lens) lo (caddr lens))
  (if (< len (+ li lo))
    (princ (strcat "\nThis piece is too short for this tee (needs "
                   (rtos (* sc (+ li lo)) 2 1) " drawing units, has " (rtos (* sc len) 2 1) ")."))
    (progn
      (setq dist (max li (min (- len lo) dist))
            cpt (polar pt a dist)
            inlet (polar cpt a (- li))
            outlet (polar cpt a lo)
            ll (- dist li)
            rl (- len dist lo))
      (entdel e)
      (if (> ll 1.0) (TAVA:Duz pt a ll w kat sep))
      (if (> rl 1.0) (TAVA:Duz outlet a rl w kat sep))
      (TAVA:TeePiece inlet a w wr w wl r *TAVA_PAH* kat tip)
      (TAVA:TeeBranch cpt a bs lens bw tip r)
    )
  )
  (TAVA:Restore)
)

;; ---------------- Editing tee / cross pieces ----------------

;; axis lines of runs that end at point p (mm): list of (axis vertex-index)
(defun TAVA:AxisAt (p tol / ss i ax d pts n res)
  (setq i 0)
  (if (setq ss (ssget "X" '((0 . "LWPOLYLINE") (8 . "TRAY-AXIS") (-3 ("TRAY")))))
    (while (< i (sslength ss))
      (setq ax (ssname ss i)
            d (TAVA:ReadAxis ax)
            pts (mapcar 'TAVA:ToMM (car d))
            n (length pts))
      (cond
        ((< n 2) nil)
        ((< (distance (TAVA:XY (car pts)) (TAVA:XY p)) tol) (setq res (cons (list ax 0) res)))
        ((< (distance (TAVA:XY (last pts)) (TAVA:XY p)) tol) (setq res (cons (list ax (1- n)) res)))
      )
      (setq i (1+ i))
    )
  )
  res
)

;; rewrite the vertices (mm) and widths of axis line ax
(defun TAVA:SetAxis (ax pts ens / ed d new k pr w xd)
  (setq ed (entget ax '("TRAY"))
        d (TAVA:ReadAxis ax)
        k 0)
  (foreach pr ed
    (cond
      ((= (car pr) 10)
       (setq w (trans (TAVA:ToDr (nth k pts)) 1 0)
             new (append new (list (list 10 (car w) (cadr w))))
             k (1+ k)))
      ((= (car pr) -3)
       (setq new (append new (list (TAVA:AxisXD (nth 8 d) (nth 2 d) (nth 3 d) (nth 4 d)
                                                (nth 5 d) (nth 6 d) (nth 7 d) ens)))))
      (t (setq new (append new (list pr))))
    )
  )
  (entmod new)
)

;; change the arms / widths of a tee or cross piece; the runs that end on its mouths follow
(defun TAVA:EditTee (e / *error* ed v sc r c tip kat ins a wi wr ws wl nwi nwr nws nwl
                         olens nlens cen dirs k om nm ends en ax idx d pts ens n nb sg
                         plan msg np ne al)
  (defun *error* (m) (TAVA:Err m))
  (TAVA:Save)
  (setq ed (entget e '("TRAY"))
        v (mapcar 'cdr (cdr (car (cdr (assoc -3 ed)))))
        sc (nth 1 v) r (nth 2 v) c (nth 3 v)
        wi (nth 5 v) wr (nth 6 v) ws (nth 7 v) wl (nth 8 v)
        kat (cdr (assoc 8 ed))
        tip (TAVA:LayerTip kat))
  (setq *TAVA_SC* sc)
  (setq ins (TAVA:ToMM (trans (cdr (assoc 10 ed)) 0 1))
        a (angle '(0.0 0.0 0.0)
                 (trans (list (cos (cdr (assoc 50 ed))) (sin (cdr (assoc 50 ed))) 0.0) 0 1 t))
        olens (TAVA:TeeLens wi wr ws wl r c)
        cen (polar ins a (car olens))
        dirs (list (+ a pi) (- a (* 0.5 pi)) a (+ a (* 0.5 pi))))
  (princ (strcat "\nCurrent arms (mm): inlet " (TAVA:N wi) ", straight " (TAVA:N ws)
                 ", right " (TAVA:N wr) ", left " (TAVA:N wl) "  (0 = no arm)"))
  (setq nwi (TAVA:EnSor "Inlet width" wi nil)
        nws (TAVA:EnSor "Straight arm width (0 = none)" ws t)
        nwr (TAVA:EnSor "Right arm width (0 = none)" wr t)
        nwl (TAVA:EnSor "Left arm width (0 = none)" wl t))
  (if (= 0.0 (+ nws nwr nwl))
    (princ "\nThe piece needs at least one outlet arm. Not changed.")
    (progn
      (setq nlens (TAVA:TeeLens nwi nwr nws nwl r c)
            k 0)
      ;; runs that end on the old mouths: move them to the new mouths
      (foreach al (list nwi nwr nws nwl)
        (setq om (nth k olens) nm (nth k nlens))
        (if (and (> om 0.0) (> nm 0.0))
          (progn
            (setq ends (TAVA:AxisAt (polar cen (nth k dirs) om) 2.0))
            (foreach en ends
              (setq ax (car en) idx (cadr en)
                    d (TAVA:ReadAxis ax)
                    pts (mapcar 'TAVA:ToMM (car d))
                    n (length pts)
                    ens (TAVA:FitEns (nth 1 d) (1- n))
                    nb (if (= idx 0) 1 (- n 2))
                    sg (if (= idx 0) 0 (- n 2)))
              (if (< (abs (TAVA:Sapma (- (angle (nth idx pts) (nth nb pts)) (nth k dirs)))) 0.03)
                (progn
                  (setq np nil ne nil)
                  (setq pts (TAVA:SubstN pts idx (polar cen (nth k dirs) nm))
                        ens (TAVA:SubstN ens sg al))
                  (if (null msg)
                    (setq msg (TAVA:ValidRun pts ens (nth 2 d) (nth 3 d))))
                  (setq plan (append plan (list (list ax pts ens))))
                )
              )
            )
          )
        )
        (setq k (1+ k))
      )
      (if msg
        (princ (strcat "\nA connected run does not fit the new tee: " msg " Not changed."))
        (progn
          (entdel e)
          (TAVA:TeePiece (polar cen a (- (car nlens))) a nwi nwr nws nwl r c kat tip)
          (foreach en plan
            (TAVA:SetAxis (car en) (cadr en) (caddr en))
            (TAVA:Regen (car en))
          )
          (princ (strcat "\nTee changed; " (itoa (length plan)) " connected run(s) adjusted."))
          (if (> (length plan) 0) nil
            (princ " (Pieces that are not tagged runs are not adjusted.)"))
        )
      )
    )
  )
  (TAVA:Restore)
)

;; list l with item n replaced
(defun TAVA:SubstN (l n v / res i)
  (setq i 0)
  (foreach x l
    (setq res (append res (list (if (= i n) v x))) i (1+ i))
  )
  res
)

;; ---------------- Commands ----------------

;; p0: start point when given (otherwise asked); dir0: fixed direction of the first segment
(defun TAVA:Draw (p0 dir0 / *error* fini p pts ens gecmis cizilen kat w r c sep cevap son a q boy yeni hata devam ek)
  (TAVA:Varsayilan)
  ;; Esc (or an error) must still finish the run: axis line + tags for TRAYEDIT / TRAYLEN / TRAYTEE
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\nError: " msg)))
    (if (and (null fini) cizilen (cdr pts))
      (progn
        (setq fini t)
        (TAVA:TagRun pts ens r c sep *TAVA_TIP* cizilen)))
    (TAVA:Restore)
    (princ)
  )
  (if (setq p (if p0 p0 (TAVA:PickStart "Start point")))
    (progn
      (setq w *TAVA_W*
            r (TAVA:R)
            c *TAVA_PAH*
            sep *TAVA_SEP*
            kat (TAVA:Katman *TAVA_TIP*)
            pts (list p)
            devam t)
      (while devam
        (setq son (last pts) yeni nil)
        (initget "Left Right Width Undo")
        (setq cevap (getpoint (TAVA:ToDr son) (strcat "\nNext point (width " (rtos w 2 0)
                                          ") or [Left/Right/Width/Undo] <finish>: ")))
        (cond
          ((null cevap) (setq devam nil))
          ((= cevap "Width")
           (setq w (TAVA:EnSor "Width of the next segments (mm)" w nil)
                 *TAVA_W* w)
           (if (null *TAVA_R*) (setq r w)))
          ((= cevap "Undo")
           (if gecmis
             (progn
               (setq pts (car (car gecmis))
                     ens (cadr (car gecmis))
                     gecmis (cdr gecmis))
               (TAVA:Sil cizilen)
               (setq cizilen (TAVA:CizHat pts ens r c kat sep))
             )
             (princ "\nNothing to undo.")
           ))
          ((= (type cevap) 'STR)
           (if (cdr pts)
             (progn
               (initget 6)
               (setq q (getreal "\nTurn angle (degrees) <90>: "))
               (if (null q) (setq q 90.0))
               (initget 6)
               (setq boy (getdist (TAVA:ToDr son) "\nLength after the corner: "))
               (if boy
                 (progn
                   (setq boy (/ boy *TAVA_SC*))
                   (setq a (angle (cadr (reverse pts)) son)
                         q (/ (* q pi) 180.0))
                   (if (= cevap "Right") (setq q (- q)))
                   (if (> (abs q) (* 0.751 pi))
                     (princ "\nTurn cannot exceed 135 degrees.")
                     (setq yeni (polar son (+ a q) boy))
                   )
                 )
               )
             )
             (princ "\nDraw the first straight segment first.")
           ))
          (t
           ;; the whole run stays at the start elevation
           (setq yeni (list (/ (car cevap) *TAVA_SC*) (/ (cadr cevap) *TAVA_SC*) (caddr p)))
           ;; the first segment of a branch leaves the run at right angles
           (if (and dir0 (null (cdr pts)))
             (progn
               (setq boy (+ (* (- (car yeni) (car p)) (cos dir0))
                            (* (- (cadr yeni) (cadr p)) (sin dir0))))
               (if (< boy 1.0)
                 (progn (princ "\nDraw the branch away from the run.") (setq yeni nil))
                 (setq yeni (polar p dir0 boy))
               )
             )
           ))
        )
        (if yeni
          (if (setq hata (TAVA:Kontrol pts ens yeni w r c))
            (princ (strcat "\n" hata))
            (progn
              (setq gecmis (cons (list pts ens) gecmis)
                    ek (TAVA:NoktaEkle pts ens yeni w)
                    pts (car ek)
                    ens (cadr ek))
              (TAVA:Sil cizilen)
              (setq cizilen (TAVA:CizHat pts ens r c kat sep))
            )
          )
        )
      )
      ;; axis line + tags so the run can be edited later (TRAYEDIT)
      (if (and (null fini) cizilen (cdr pts))
        (progn
          (setq fini t)
          (TAVA:TagRun pts ens r c sep *TAVA_TIP* cizilen)
        )
      )
    )
  )
  nil
)

(defun c:TRAY ()
  (TAVA:Draw nil nil)
  (princ)
)

;; Custom piece: branch (different width on each arm), taper, or Rise / Drop
(defun c:TRAYCUSTOM (/ kind g sol duz sag o len dz q pk kollar al dl)
  (TAVA:Varsayilan)
  (initget "Branch Taper Rise Drop")
  (setq kind (getkword "\nElement [Branch/Taper/Rise/Drop] <Branch>: "))
  (if (null kind) (setq kind "Branch"))
  (setq g (TAVA:EnSor "Inlet width" *TAVA_W* nil))
  (cond
    ;; ---- taper (reducer), flush on one side ----
    ((= kind "Taper")
     (setq o (TAVA:EnSor "Outlet width" g nil))
     (initget "Center Left Right")
     (setq al (getkword "\nFlush side [Center/Left/Right] <Center>: "))
     (if (null al) (setq al "Center"))
     (setq dl (max 300.0 (* 2.0 (abs (- o g)))))
     (initget 6)
     (setq len (getreal (strcat "\nTaper length, mm <" (rtos dl 2 0) ">: ")))
     (if (null len) (setq len dl))
     (if (setq pk (TAVA:PickAt "Inlet mouth midpoint"))
       (TAVA:Taper (car pk) (cadr pk) g o len al (caddr pk))
     )
    )
    ;; ---- rise / drop ----
    ((/= kind "Branch")
     (setq o (TAVA:EnSor "Outlet width" g nil))
     (initget 6)
     (setq len (getreal (strcat "\nElement length, mm <" (rtos (max 300.0 (* 2.0 (max g o))) 2 0) ">: ")))
     (if (null len) (setq len (max 300.0 (* 2.0 (max g o)))))
     (initget 4)
     (setq dz (getreal "\nHeight change in mm, 0 = not shown <0>: "))
     (if (null dz) (setq dz 0.0))
     (if (setq pk (TAVA:PickAt "Inlet mouth midpoint"))
       (TAVA:Rise (car pk) (cadr pk) g o len (= kind "Rise") (abs dz) (caddr pk))
     )
    )
    ;; ---- branch ----
    (t
     (setq sol (TAVA:EnSor "LEFT arm width (0 = none)" 0.0 t)
           duz (TAVA:EnSor "STRAIGHT arm width (0 = none)" 0.0 t)
           sag (TAVA:EnSor "RIGHT arm width (0 = none)" 0.0 t)
           q 90.0)
     (if (= 0.0 (+ sol duz sag))
       (princ "\nEnter at least one outlet arm.")
       (progn
         ;; a single side arm can have any angle
         (if (and (= duz 0.0) (or (= sol 0.0) (= sag 0.0)))
           (progn
             (initget 6)
             (setq q (getreal "\nTurn angle (15-135) <90>: "))
             (if (null q) (setq q 90.0))
             (setq q (max 15.0 (min 135.0 q)))
           )
         )
         (TAVA:PahSor)
         (setq q (/ (* q pi) 180.0)
               kollar (list (list pi g)))
         (if (> sag 0.0) (setq kollar (append kollar (list (list (- q) sag)))))
         (if (> duz 0.0) (setq kollar (append kollar (list (list 0.0 duz)))))
         (if (> sol 0.0) (setq kollar (append kollar (list (list q sol)))))
         (if (setq pk (TAVA:PickAt "Inlet mouth midpoint"))
           (TAVA:Ozel (car pk) (cadr pk) kollar *TAVA_PAH* (caddr pk) nil)
         )
       )
     )
    )
  )
  (princ)
)

;; Single piece: Elbow (chamfered) / Tee / Cross
(defun c:TRAYPIECE (/ tur pk p a yon q w r kat)
  (TAVA:Varsayilan)
  (initget "Elbow Tee Cross")
  (setq tur (getkword "\nPiece [Elbow/Tee/Cross] <Elbow>: "))
  (if (null tur) (setq tur "Elbow"))
  (if (setq pk (TAVA:PickAt "Inlet mouth midpoint"))
    (progn
      (setq p (car pk) a (cadr pk) kat (caddr pk)
            w *TAVA_W* r (TAVA:R))
      (cond
        ((= tur "Elbow")
         (initget "Left Right")
         (setq yon (getkword "\nTurn [Left/Right] <Left>: "))
         (initget 6)
         (setq q (getreal "\nTurn angle (degrees) <90>: "))
         (if (null q) (setq q 90.0))
         (if (> q 135.0)
           (princ "\nTurn cannot exceed 135 degrees.")
           (progn
             (setq q (/ (* q pi) 180.0))
             (if (= yon "Right") (setq q (- q)))
             (TAVA:DirsekC p a q w *TAVA_SEP* kat)
           )
         ))
        ((= tur "Tee")
         (initget "Left Right Both")
         (setq yon (getkword "\nBranch side [Left/Right/Both] <Left>: "))
         (setq q (TAVA:EnSor "Branch (outlet) width" w nil))
         (cond
           ((= yon "Right") (TAVA:TeePiece p a w q w 0.0 r *TAVA_PAH* kat *TAVA_TIP*))
           ((= yon "Both") (TAVA:TeePiece p a w q 0.0 q r *TAVA_PAH* kat *TAVA_TIP*))
           (t (TAVA:TeePiece p a w 0.0 w q r *TAVA_PAH* kat *TAVA_TIP*))
         ))
        (t
         (setq q (TAVA:EnSor "Side arms (outlet) width" w nil))
         (TAVA:TeePiece p a w q w q r *TAVA_PAH* kat *TAVA_TIP*))
      )
    )
  )
  (princ)
)

;; Move selected tray pieces to another tray type (layer)
(defun c:TRAYTYPE (/ tip kat ss i ent x)
  (initget "Weak Power Ups")
  (setq tip (getkword "\nNew tray type [Weak/Power/UPS] <Power>: "))
  (if (null tip) (setq tip "Power"))
  (if (setq ss (ssget '((0 . "INSERT") (2 . "TRAY-*,TR_*,TV2_*"))))
    (progn
      (setq kat (TAVA:Katman tip) i 0)
      (repeat (sslength ss)
        (setq ent (entget (ssname ss i))
              ent (subst (cons 8 kat) (assoc 8 ent) ent))
        (entmod ent)
        ;; keep the run's axis line in step, so TRAYEDIT keeps the new type
        (setq x (TAVA:XD (ssname ss i)))
        (if (and x (= (cdr (car x)) "PC"))
          (TAVA:AxisTip (handent (cdr (assoc 1005 x))) (if (= (strcase tip) "UPS") "UPS" tip)))
        (setq i (1+ i))
      )
      (princ (strcat "\n" (itoa i) " piece(s) moved to layer " kat "."))
    )
  )
  (princ)
)

;; Rebuild a run after its axis line was edited
(defun c:TRAYEDIT (/ sel ss i n)
  (TAVA:Varsayilan)
  (initget "All")
  (setq sel (TAVA:SelRun "\nSelect a tray piece, a tee/cross or the axis line of a run [All]: " 'TEE))
  (cond
    ((null sel) nil)
    ((and (listp sel) (null (car sel))) (TAVA:EditTee (caddr sel)))
    ((= (type sel) 'STR)
     (setq n 0 i 0)
     (if (setq ss (ssget "X" '((0 . "LWPOLYLINE") (8 . "TRAY-AXIS") (-3 ("TRAY")))))
       (while (< i (sslength ss))
         (if (TAVA:Regen (ssname ss i)) (setq n (1+ n)))
         (setq i (1+ i))
       )
     )
     (princ (strcat "\n" (itoa n) " run(s) rebuilt.")))
    (t (TAVA:Regen (car sel)))
  )
  (princ)
)

;; Lengthen / shorten the end of a run
(defun c:TRAYLEN (/ sel ax pk d pts n ds de e nb ep np ln dir r2 del tot wp old new k wc pr)
  (TAVA:Varsayilan)
  (setq sel (TAVA:SelRun "\nSelect the run (or a straight piece) near the end you want to lengthen or shorten: " t))
  (if (and sel (null (car sel)))
    (progn (TAVA:LenStraight (caddr sel) (cadr sel)) (setq sel nil))
  )
  (if sel
    (progn
      (setq ax (car sel)
            pk (cadr sel)
            d (TAVA:ReadAxis ax)
            pts (car d)
            n (length pts))
      (if (< n 2)
        (princ "\nThe axis line needs at least two vertices.")
        (progn
          (setq ds (distance (TAVA:XY pk) (TAVA:XY (car pts)))
                de (distance (TAVA:XY pk) (TAVA:XY (last pts))))
          (if (<= ds de)
            (setq e 0 nb 1)
            (setq e (1- n) nb (- n 2)))
          (setq ep (nth e pts)
                np (nth nb pts)
                ln (distance (TAVA:XY ep) (TAVA:XY np))
                dir (list (/ (- (car ep) (car np)) ln) (/ (- (cadr ep) (cadr np)) ln)))
          (princ (strcat "\nCurrent length of the end segment: " (rtos ln 2 2)))
          (initget "Delta Total")
          (setq r2 (getpoint np "\nNew end point or [Delta/Total]: "))
          (cond
            ((null r2) nil)
            ((= r2 "Delta")
             (setq del (getreal "\nChange in length (negative shortens): "))
             (if del
               (setq wp (list (+ (car ep) (* del (car dir))) (+ (cadr ep) (* del (cadr dir))) (caddr ep)))))
            ((= r2 "Total")
             (setq tot (getreal "\nNew length of the end segment: "))
             (if tot
               (setq wp (list (+ (car np) (* tot (car dir))) (+ (cadr np) (* tot (cadr dir))) (caddr ep)))))
            (t (setq wp (list (car r2) (cadr r2) (caddr ep))))
          )
          (cond
            ((null wp) nil)
            ((< (distance (TAVA:XY wp) (TAVA:XY np)) 0.001)
             (princ "\nThe end segment cannot have zero length."))
            (t
             ;; move the vertex, rebuild, and put the axis back if the run does not fit
             (setq old (entget ax)
                   wc (trans wp 1 0)
                   k 0)
             (foreach pr old
               (if (= (car pr) 10)
                 (progn
                   (setq new (append new (list (if (= k e) (list 10 (car wc) (cadr wc)) pr)))
                         k (1+ k)))
                 (setq new (append new (list pr)))
               )
             )
             (entmod new)
             (if (not (TAVA:Regen ax)) (entmod old))
            )
          )
        )
      )
    )
  )
  (princ)
)

;; Change the arms / widths of a tee or cross
(defun c:TRAYTEEEDIT (/ sel)
  (TAVA:Varsayilan)
  (setq sel (TAVA:SelRun "\nSelect the tee or cross piece to change: " 'TEE))
  (if (and sel (listp sel) (null (car sel)))
    (TAVA:EditTee (caddr sel))
  )
  (princ)
)

;; Branch off the middle of a run with a tee
(defun c:TRAYTEE (/ sel)
  (TAVA:Varsayilan)
  (setq sel (TAVA:SelRun "\nSelect the run (or a straight piece) to branch from: " t))
  (cond
    ((null sel) nil)
    ((car sel) (TAVA:MakeTee (car sel) (cadr sel)))
    (t (TAVA:TeeStraight (caddr sel) (cadr sel)))
  )
  (princ)
)

;; old command names
(defun c:TAVA () (c:TRAY))
(defun c:TAVAPARCA () (c:TRAYPIECE))
(defun c:TAVAOZEL () (c:TRAYCUSTOM))
(defun c:TAVARENK () (c:TRAYTYPE))

(princ "\nTRAY.lsp loaded. Commands: TRAY, TRAYTEE, TRAYTEEEDIT, TRAYLEN, TRAYEDIT, TRAYPIECE, TRAYCUSTOM, TRAYTYPE")
(princ)
