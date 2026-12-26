;;; ============================================================
;;; TOPLUSCALE.LSP
;;; AutoCAD 2021 uyumlu (ActiveX/COM kullanmaz)
;;; ============================================================

(defun ts:pt-xform (pt ins sc rot / x y xr yr cs sn)
  (setq x  (* (car pt) (car sc))
        y  (* (cadr pt) (cadr sc))
        cs (cos rot)
        sn (sin rot)
        xr (- (* x cs) (* y sn))
        yr (+ (* x sn) (* y cs)))
  (list (+ (car ins) xr) (+ (cadr ins) yr) 0.0)
)

(defun ts:get-pts (ent depth / ed etype pts p1 p2 cen rad ang1 ang2
                             majx majy minorr ins sc rot blkname btbl bent subpts)
  (setq pts '())
  (if (and ent (< depth 16))
    (progn
      (setq ed    (entget ent)
            etype (cdr (assoc 0 ed)))
      (cond
        ((= etype "LWPOLYLINE")
         (foreach d ed
           (if (= (car d) 10)
             (setq pts (cons (list (cadr d) (caddr d) 0.0) pts))
           )
         )
        )
        ((= etype "LINE")
         (setq p1 (cdr (assoc 10 ed))
               p2 (cdr (assoc 11 ed)))
         (if p1 (setq pts (cons (list (car p1) (cadr p1) 0.0) pts)))
         (if p2 (setq pts (cons (list (car p2) (cadr p2) 0.0) pts)))
        )
        ((= etype "POINT")
         (setq p1 (cdr (assoc 10 ed)))
         (if p1 (setq pts (cons (list (car p1) (cadr p1) 0.0) pts)))
        )
        ((member etype '("SOLID" "TRACE" "3DFACE"))
         (foreach code '(10 11 12 13)
           (setq p1 (cdr (assoc code ed)))
           (if p1 (setq pts (cons (list (car p1) (cadr p1) 0.0) pts)))
         )
        )
        ((= etype "CIRCLE")
         (setq cen (cdr (assoc 10 ed))
               rad (cdr (assoc 40 ed)))
         (if (and cen rad)
           (setq pts
             (list
               (list (- (car cen) rad) (- (cadr cen) rad) 0.0)
               (list (+ (car cen) rad) (+ (cadr cen) rad) 0.0)
             )
           )
         )
        )
        ((= etype "ARC")
         (setq cen  (cdr (assoc 10 ed))
               rad  (cdr (assoc 40 ed))
               ang1 (cdr (assoc 50 ed))
               ang2 (cdr (assoc 51 ed)))
         (if (and cen rad ang1 ang2)
           (progn
             (setq pts
               (list
                 (list (+ (car cen) (* rad (cos ang1))) (+ (cadr cen) (* rad (sin ang1))) 0.0)
                 (list (+ (car cen) (* rad (cos ang2))) (+ (cadr cen) (* rad (sin ang2))) 0.0)
               )
             )
             (if (< ang2 ang1) (setq ang2 (+ ang2 (* 2.0 pi))))
             (foreach qang (list 0.0 (* 0.5 pi) pi (* 1.5 pi))
               (if (or (and (>= qang ang1) (<= qang ang2))
                       (and (>= (+ qang (* 2.0 pi)) ang1) (<= (+ qang (* 2.0 pi)) ang2)))
                 (setq pts
                   (cons
                     (list (+ (car cen) (* rad (cos qang))) (+ (cadr cen) (* rad (sin qang))) 0.0)
                     pts
                   )
                 )
               )
             )
           )
         )
        )
        ((= etype "ELLIPSE")
         (setq cen    (cdr (assoc 10 ed))
               majx   (cdr (assoc 11 ed))
               minorr (cdr (assoc 40 ed)))
         (if (and cen majx minorr)
           (progn
             (setq majy (list (* (- (cadr majx)) minorr) (* (car majx) minorr) 0.0))
             (foreach s1 '(-1.0 1.0)
               (foreach s2 '(-1.0 1.0)
                 (setq pts
                   (cons
                     (list
                       (+ (car cen) (* s1 (car majx)) (* s2 (car majy)))
                       (+ (cadr cen) (* s1 (cadr majx)) (* s2 (cadr majy)))
                       0.0
                     )
                     pts
                   )
                 )
               )
             )
           )
         )
        )
        ((= etype "POLYLINE")
         (setq bent (entnext ent))
         (while (and bent (/= (cdr (assoc 0 (entget bent))) "SEQEND"))
           (if (= (cdr (assoc 0 (entget bent))) "VERTEX")
             (progn
               (setq p1 (cdr (assoc 10 (entget bent))))
               (if p1 (setq pts (cons (list (car p1) (cadr p1) 0.0) pts)))
             )
           )
           (setq bent (entnext bent))
         )
        )
        ((= etype "INSERT")
         (setq blkname (cdr (assoc 2 ed))
               ins     (cdr (assoc 10 ed))
               sc      (list
                         (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0)
                         (if (assoc 42 ed) (cdr (assoc 42 ed)) 1.0)
                         (if (assoc 43 ed) (cdr (assoc 43 ed)) 1.0)
                       )
               rot     (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0))
         (if (not ins) (setq ins '(0.0 0.0 0.0)))
         (setq btbl (tblsearch "BLOCK" blkname))
         (if btbl
           (progn
             (setq bent (cdr (assoc -2 btbl)))
             (while bent
               (setq subpts (ts:get-pts bent (1+ depth)))
               (foreach sp subpts
                 (setq pts (cons (ts:pt-xform sp ins sc rot) pts))
               )
               (setq bent (entnext bent))
             )
           )
         )
        )
      )
    )
  )
  pts
)

(defun ts:center (ent / pts minx maxx miny maxy)
  (setq pts (ts:get-pts ent 0))
  (if pts
    (progn
      (setq minx (apply 'min (mapcar 'car  pts))
            maxx (apply 'max (mapcar 'car  pts))
            miny (apply 'min (mapcar 'cadr pts))
            maxy (apply 'max (mapcar 'cadr pts)))
      (list (/ (+ minx maxx) 2.0) (/ (+ miny maxy) 2.0) 0.0)
    )
    nil
  )
)

(defun c:TOPLUSCALE (/ *error* ss mode-s mode-p del-old ref-d new-d fac pt-fix
                       i n ent new-ent cen oldos cnt)
  (setq oldos (getvar "OSMODE"))

  (defun *error* (msg)
    (if oldos (setvar "OSMODE" oldos))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*EXIT*,*QUIT*")))
      (princ (strcat "\nHata: " msg))
    )
    (princ)
  )

  (princ "\nOlceklenecek nesneleri secin: ")
  (setq ss (ssget))

  (if (not ss)
    (princ "\nNesne secilmedi.")
    (progn
      (initget "Carpan Referans")
      (setq mode-s (getkword "\nOlcek yontemi [Carpan/Referans] <Carpan>: "))
      (if (not mode-s) (setq mode-s "Carpan"))

      (setq fac nil)
      (if (= mode-s "Carpan")
        (progn
          (setq fac (getreal "\nOlcek carpani girin (orn. 1.2 veya 0.8): "))
          (if (or (not fac) (<= fac 0.0)) (setq fac nil))
        )
        (progn
          (setq ref-d (getdist "\nReferans (mevcut) uzunlugu girin veya 2 nokta gosterin: "))
          (if (and ref-d (> ref-d 0.0))
            (progn
              (setq new-d (getdist "\nYeni (hedef) uzunlugu girin veya 2 nokta gosterin: "))
              (if (and new-d (> new-d 0.0))
                (setq fac (/ new-d ref-d))
              )
            )
          )
        )
      )

      (if (not fac)
        (princ "\nGecersiz olcek degeri.")
        (progn
          (initget "Merkez Nokta")
          (setq mode-p (getkword "\nTaban noktasi [Merkez/Nokta] <Merkez>: "))
          (if (not mode-p) (setq mode-p "Merkez"))

          (initget "Evet Hayir")
          (setq del-old (getkword "\nEskisi silinsin mi [Evet/Hayir] <Hayir>: "))
          (if (not del-old) (setq del-old "Hayir"))

          (setq pt-fix nil)
          (if (= mode-p "Nokta")
            (setq pt-fix (getpoint "\nOrtak taban noktasini secin: "))
          )

          (if (and (= mode-p "Nokta") (not pt-fix))
            (princ "\nTaban noktasi secilmedi.")
            (progn
              (setvar "OSMODE" 0)
              (setq n   (sslength ss)
                    i   0
                    cnt 0)
              (repeat n
                (setq ent (ssname ss i))
                (setq cen (if (= mode-p "Merkez") (ts:center ent) pt-fix))
                (if cen
                  (if (= del-old "Evet")
                    (progn
                      (command "_.COPY" ent "" "0,0,0" "0,0,0")
                      (setq new-ent (entlast))
                      (if new-ent
                        (progn
                          (command "_.SCALE" new-ent "" cen fac)
                          (entdel ent)
                          (setq cnt (1+ cnt))
                        )
                      )
                    )
                    (progn
                      (command "_.SCALE" ent "" cen fac)
                      (setq cnt (1+ cnt))
                    )
                  )
                )
                (setq i (1+ i))
              )
              (setvar "OSMODE" oldos)
              (princ (strcat "\n" (itoa cnt) " nesne islenedi."))
            )
          )
        )
      )
    )
  )
  (princ)
)

(princ "\nTOPLUSCALE yuklendi. Calistirmak icin TOPLUSCALE yazin.")
(princ)