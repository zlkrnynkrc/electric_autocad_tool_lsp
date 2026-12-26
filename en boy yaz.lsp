;;; ============================================================
;;; OLCUYAZ.LSP
;;; AutoCAD 2021 ve LT uyumlu (ActiveX/COM kullanmaz)
;;;
;;; Secilen nesnelerin (LWPOLYLINE, LINE, CIRCLE, ARC, ELLIPSE,
;;; POLYLINE, INSERT/Blok vb.) sinirlayici kutu (bounding box)
;;; olculerini GENISLIKxYUKSEKLIK-KullaniciDegeri formatinda
;;; nesnenin merkezine yazar.
;;; ============================================================

(defun oz:pt-transform (pt ins scale rot / x y xr yr cs sn)
  (setq x (* (car pt) (car scale)))
  (setq y (* (cadr pt) (cadr scale)))
  (setq cs (cos rot)
        sn (sin rot))
  (setq xr (- (* x cs) (* y sn))
        yr (+ (* x sn) (* y cs)))
  (list (+ (car ins) xr)
        (+ (cadr ins) yr)
        0.0)
)

(defun oz:collect-from-ent (ent depth / ed etype pts blkname btbl bent subpts
                                   cen rad ang1 ang2 p1 p2 majx majy minorr
                                   ins sc rot)
  (setq pts '())
  (if (and ent (< depth 16))
    (progn
      (setq ed (entget ent))
      (setq etype (cdr (assoc 0 ed)))

      (cond
        ;; LWPOLYLINE
        ((= etype "LWPOLYLINE")
         (foreach x ed
           (if (= (car x) 10)
             (setq pts (cons (list (cadr x) (caddr x) 0.0) pts))
           )
         )
        )

        ;; LINE
        ((= etype "LINE")
         (setq p1 (cdr (assoc 10 ed))
               p2 (cdr (assoc 11 ed)))
         (if p1 (setq pts (cons (list (car p1) (cadr p1) 0.0) pts)))
         (if p2 (setq pts (cons (list (car p2) (cadr p2) 0.0) pts)))
        )

        ;; POINT
        ((= etype "POINT")
         (setq p1 (cdr (assoc 10 ed)))
         (if p1 (setq pts (cons (list (car p1) (cadr p1) 0.0) pts)))
        )

        ;; SOLID / TRACE / 3DFACE
        ((member etype '("SOLID" "TRACE" "3DFACE"))
         (foreach code '(10 11 12 13)
           (setq p1 (cdr (assoc code ed)))
           (if p1 (setq pts (cons (list (car p1) (cadr p1) 0.0) pts)))
         )
        )

        ;; CIRCLE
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

        ;; ARC (merkez +/- yaricap ve uclar/kadranlar)
        ((= etype "ARC")
         (setq cen (cdr (assoc 10 ed))
               rad (cdr (assoc 40 ed)))
         (if (and cen rad)
           (progn
             (setq ang1 (cdr (assoc 50 ed))
                   ang2 (cdr (assoc 51 ed)))
             (setq pts
               (list
                 (list (+ (car cen) (* rad (cos ang1))) (+ (cadr cen) (* rad (sin ang1))) 0.0)
                 (list (+ (car cen) (* rad (cos ang2))) (+ (cadr cen) (* rad (sin ang2))) 0.0)
               )
             )
             ;; Kadran acilarinin yay araliginda olup olmadigini kontrol et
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

        ;; ELLIPSE
        ((= etype "ELLIPSE")
         (setq cen  (cdr (assoc 10 ed))
               majx (cdr (assoc 11 ed))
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

        ;; Eski tip POLYLINE (VERTEX -> SEQEND)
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

        ;; INSERT (Blok Referansi)
        ((= etype "INSERT")
         (setq blkname (cdr (assoc 2 ed)))
         (setq ins (cdr (assoc 10 ed)))
         (setq sc (list
                    (cond ((cdr (assoc 41 ed))) (1.0))
                    (cond ((cdr (assoc 42 ed))) (1.0))
                    (cond ((cdr (assoc 43 ed))) (1.0))
                  ))
         (setq rot (cond ((cdr (assoc 50 ed))) (0.0)))
         (if (not ins) (setq ins '(0.0 0.0 0.0)))

         (setq btbl (tblsearch "BLOCK" blkname))
         (if btbl
           (progn
             (setq bent (cdr (assoc -2 btbl)))
             (while bent
               (setq subpts (oz:collect-from-ent bent (1+ depth)))
               (foreach sp subpts
                 (setq pts (cons (oz:pt-transform sp ins sc rot) pts))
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

(defun c:OLCUYAZ (/ *error* ss i n ent vlist minx miny maxx maxy
                    w h uservalue txt-h ip txt oldos skipped)

  (setq oldos (getvar "OSMODE"))

  (defun *error* (msg)
    (if oldos (setvar "OSMODE" oldos))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*EXIT*,*QUIT*")))
      (princ (strcat "\nHata: " msg))
    )
    (princ)
  )

  (princ "\nOlculeri yazilacak nesneleri (blok, polyline, cizgi, dikdortgen vb.) secin: ")
  (setq ss (ssget))

  (if (not ss)
    (princ "\nUygun nesne secilmedi.")
    (progn
      (setq uservalue (getstring T "\nEklenecek kullanici degerini/etiketini girin: "))
      (if (= uservalue "") (setq uservalue "-"))

      ;; Yazi yuksekligi sabit - sormaz
      (setq txt-h 8.0)

      (setvar "OSMODE" 0)

      (setq n (sslength ss)
            i 0
            skipped 0)

      (repeat n
        (setq ent (ssname ss i))
        (setq vlist (oz:collect-from-ent ent 0))

        (if vlist
          (progn
            (setq minx (apply 'min (mapcar 'car  vlist)))
            (setq maxx (apply 'max (mapcar 'car  vlist)))
            (setq miny (apply 'min (mapcar 'cadr vlist)))
            (setq maxy (apply 'max (mapcar 'cadr vlist)))

            (setq w (- maxx minx))
            (setq h (- maxy miny))

            (setq txt (strcat (rtos w 2 0) "x" (rtos h 2 0) "-" uservalue))
            (setq ip  (list (/ (+ minx maxx) 2.0) (/ (+ miny maxy) 2.0) 0.0))

            (entmake
              (list
                '(0 . "TEXT")
                '(100 . "AcDbEntity")
                '(100 . "AcDbText")
                (cons 10 ip)
                (cons 40 txt-h)
                (cons 1 txt)
                (cons 72 1)
                (cons 73 2)
                (cons 11 ip)
              )
            )
          )
          (setq skipped (1+ skipped))
        )
        (setq i (1+ i))
      )

      (setvar "OSMODE" oldos)
      (princ
        (strcat "\n" (itoa (- n skipped)) " nesne icin olcu yazisi eklendi."
                (if (> skipped 0)
                  (strcat " (" (itoa skipped) " nesne geometrik nokta icermedigi icin atlandi.)")
                  ""
                )
        )
      )
    )
  )
  (princ)
)

(princ "\nOLCUYAZ komutu yuklendi. Calistirmak icin komut satirina OLCUYAZ yazip Enter'a basin.")
(princ)