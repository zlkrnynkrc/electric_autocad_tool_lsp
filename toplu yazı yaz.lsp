;;; ============================================================
;;; TOPLUYAZI.LSP
;;; AutoCAD 2021 ve LT uyumlu (ActiveX/COM kullanmaz)
;;;
;;; Varsayilan: Secilen nesnelerin MERKEZINE, 8.0 yukseklikte,
;;; sira numarasi vermeden (SABIT metin) hizli yazar.
;;; Istenirse [Opsiyonlar] ile degistirilebilir.
;;; ============================================================

(setq *ty:mode-loc* "Merkez")   ;; "Merkez" veya "Nokta"
(setq *ty:mode-txt* "Sabit")    ;; "Sabit" veya "Artan"
(setq *ty:height*   8.0)        ;; Varsayilan yazi yuksekligi
(setq *ty:prefix*   "")         ;; Artan mod icin on ek
(setq *ty:start-no* 1)          ;; Artan mod icin baslangic sayisi

(defun ty:pt-xform (pt ins sc rot / x y xr yr cs sn)
  (setq x  (* (car pt) (car sc))
        y  (* (cadr pt) (cadr sc))
        cs (cos rot)
        sn (sin rot)
        xr (- (* x cs) (* y sn))
        yr (+ (* x sn) (* y cs)))
  (list (+ (car ins) xr) (+ (cadr ins) yr) 0.0)
)

(defun ty:get-pts (ent depth / ed etype pts p1 p2 cen rad ang1 ang2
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
               (setq subpts (ty:get-pts bent (1+ depth)))
               (foreach sp subpts
                 (setq pts (cons (ty:pt-xform sp ins sc rot) pts))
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

(defun ty:center (ent / pts minx maxx miny maxy)
  (setq pts (ty:get-pts ent 0))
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

(defun ty:make-text (pt str h / ip)
  (setq ip (list (car pt) (cadr pt) 0.0))
  (entmake
    (list
      '(0 . "TEXT")
      '(100 . "AcDbEntity")
      '(100 . "AcDbText")
      (cons 10 ip)
      (cons 40 h)
      (cons 1 str)
      '(72 . 1)
      '(73 . 2)
      (cons 11 ip)
    )
  )
)

(defun ty:edit-options (/ v-loc v-txt v-h v-pre v-no)
  (initget "Merkez Nokta")
  (setq v-loc (getkword (strcat "\nYerlestirme [Merkez/Nokta] <" *ty:mode-loc* ">: ")))
  (if v-loc (setq *ty:mode-loc* v-loc))

  (setq v-h (getdist (strcat "\nYazi yuksekligi <" (rtos *ty:height* 2 1) ">: ")))
  (if (and v-h (> v-h 0.0)) (setq *ty:height* v-h))

  (initget "Sabit Artan")
  (setq v-txt (getkword (strcat "\nMetin tipi [Sabit/Artan] <" *ty:mode-txt* ">: ")))
  (if v-txt (setq *ty:mode-txt* v-txt))

  (if (= *ty:mode-txt* "Artan")
    (progn
      (setq v-pre (getstring T (strcat "\nOn ek <" *ty:prefix* ">: ")))
      (if v-pre (setq *ty:prefix* v-pre))
      (setq v-no (getint (strcat "\nBaslangic sayisi <" (itoa *ty:start-no*) ">: ")))
      (if v-no (setq *ty:start-no* v-no))
    )
  )
  (princ
    (strcat "\nAktif ayarlar -> Yer: " *ty:mode-loc*
            " | Yukseklik: " (rtos *ty:height* 2 1)
            " | Tip: " *ty:mode-txt*)
  )
)

(defun c:TOPLUYAZI (/ *error* txt-val done-txt cur-no cnt pt ss i n ent cen cur-str)
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*EXIT*,*QUIT*")))
      (princ (strcat "\nHata: " msg))
    )
    (princ)
  )

  (setq txt-val  nil
        done-txt nil)

  (if (= *ty:mode-txt* "Sabit")
    (while (not done-txt)
      (initget "Opsiyonlar")
      (setq txt-val (getstring T "\nYazilacak metni girin veya [Opsiyonlar]: "))
      (cond
        ((= (strcase (if txt-val txt-val "")) "OPSIYONLAR")
         (ty:edit-options)
         (if (/= *ty:mode-txt* "Sabit")
           (setq done-txt t)
         )
        )
        (t
         (if (or (not txt-val) (= txt-val "")) (setq txt-val "YAZI"))
         (setq done-txt t)
        )
      )
    )
    (progn
      (initget "Opsiyonlar")
      (setq txt-val (getkword (strcat "\nArtan mod aktif (On ek: \"" *ty:prefix*
                                      "\", Baslangic: " (itoa *ty:start-no*)
                                      "). Devam etmek icin Enter veya [Opsiyonlar]: ")))
      (if (= txt-val "Opsiyonlar")
        (ty:edit-options)
      )
    )
  )

  (setq cur-no *ty:start-no*
        cnt    0)

  (if (= *ty:mode-loc* "Nokta")
    (progn
      (princ "\nYazinin yazilacagi noktalari tiklayin (cikmak icin Enter veya ESC): ")
      (while (setq pt (getpoint "\nNokta secin: "))
        (setq cur-str
          (if (= *ty:mode-txt* "Sabit")
            txt-val
            (strcat *ty:prefix* (itoa cur-no))
          )
        )
        (ty:make-text pt cur-str *ty:height*)
        (if (= *ty:mode-txt* "Artan") (setq cur-no (1+ cur-no)))
        (setq cnt (1+ cnt))
      )
      (princ (strcat "\n" (itoa cnt) " adet yazi eklendi."))
    )
    (progn
      (princ "\nMerkezine yazi yazilacak nesneleri secin: ")
      (setq ss (ssget))
      (if (not ss)
        (princ "\nNesne secilmedi.")
        (progn
          (setq n (sslength ss)
                i 0)
          (repeat n
            (setq ent (ssname ss i))
            (setq cen (ty:center ent))
            (if cen
              (progn
                (setq cur-str
                  (if (= *ty:mode-txt* "Sabit")
                    txt-val
                    (strcat *ty:prefix* (itoa cur-no))
                  )
                )
                (ty:make-text cen cur-str *ty:height*)
                (if (= *ty:mode-txt* "Artan") (setq cur-no (1+ cur-no)))
                (setq cnt (1+ cnt))
              )
            )
            (setq i (1+ i))
          )
          (princ (strcat "\n" (itoa cnt) " nesneye yazi eklendi."))
        )
      )
    )
  )
  (princ)
)

(princ "\nTOPLUYAZI yuklendi. Varsayilan: Merkez / Yukseklik 8 / Sabit. Ayar icin [Opsiyonlar].")
(princ)