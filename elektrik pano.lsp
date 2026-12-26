;;; PANO.LSP - Pano ic yerlesim taslagi (birim: mm)
;;; Komutlar:  PANO       yeni pano (elle giris veya CSV)
;;;            PANOEKLE   mevcut panoya parca ekle
;;;            PANODIZ    cizimdeki parcalarla yeniden diz (ayar degistirilebilir)
;;;            PANORAPOR  malzeme listesi
;;; Parca cikarmak icin AutoCAD SIL (ERASE), tasimak icin TASI (MOVE) kullanin.

(vl-load-com)
(setq *pn-app* "PANOLSP")

;; Turkce Windows'ta i/I sorunu olmasin diye yalniz ASCII buyutme
(defun pn-up (s)
  (vl-string-translate "abcdefghijklmnopqrstuvwxyz" "ABCDEFGHIJKLMNOPQRSTUVWXYZ" s))

;; ---------- genel yardimcilar ----------
(defun pn-str (x) (rtos x 2 1))

(defun pn-real (msg def / v)
  (initget 6) ; sifir ve negatif yasak
  (setq v (getreal (strcat "\n" msg " <" (pn-str def) ">: ")))
  (if v v def))

(defun pn-yedek (def / v)
  (initget 4)
  (setq v (getreal (strcat "\nYedek yuzdesi <" (pn-str def) ">: ")))
  (if (not v) (setq v def))
  (if (>= v 90) (progn (princ "\nEn fazla 90 olabilir.") (setq v 90.0)))
  v)

(defun pn-text (msg def / v)
  (setq v (getstring T (strcat "\n" msg " <" def ">: ")))
  (if (= v "") def v))

(defun pn-split (s d / p r)
  (while (setq p (vl-string-search d s))
    (setq r (cons (substr s 1 p) r)
          s (substr s (+ p 2))))
  (reverse (cons s r)))

(defun pn-num (s def)
  (setq s (vl-string-trim " " (vl-string-translate "," "." s)))
  (if (> (atof s) 0) (atof s) def))

;; ---------- parca: (tip etiket kutup akim gen yuk grup sira) ----------
(defun pn-tip (p) (nth 0 p))
(defun pn-lbl (p) (nth 1 p))
(defun pn-w (p) (atof (nth 4 p)))
(defun pn-h (p) (atof (nth 5 p)))
(defun pn-grp (p) (nth 6 p))
(defun pn-seq (p) (atoi (nth 7 p)))

;; Tipik degerler. Kullandiginiz markanin katalogundan kontrol edin.
(defun pn-defw (tip kutup)
  (cond ((= tip "KONTAKTOR") 45.0)
        ((= tip "ROLE") 18.0)
        ((= tip "DIGER") 36.0)
        (T (* 18.0 (max 1 (atoi kutup))))))
(defun pn-defh (tip)
  (cond ((= tip "PARAFUDR") 90.0)
        ((= tip "ROLE") 90.0)
        (T 85.0)))
(defun pn-defkutup (tip)
  (cond ((= tip "SIGORTA") "1")
        ((or (= tip "ANA") (= tip "KACAK") (= tip "PARAFUDR")) "4")
        (T "1")))
(defun pn-onek (tip)
  (cond ((= tip "ANA") "Q") ((= tip "PARAFUDR") "FP")
        ((= tip "KACAK") "KA") ((= tip "SIGORTA") "F")
        ((= tip "KONTAKTOR") "KM") ((= tip "ROLE") "KR") (T "X")))

;; ---------- katman, blok, cizim ----------
(defun pn-layer (n c)
  (if (not (tblsearch "LAYER" n))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord")
                   (cons 2 n) '(70 . 0) (cons 62 c)))))

(defun pn-init ()
  (regapp *pn-app*)
  (pn-layer "PNL-GOVDE" 7)
  (pn-layer "PNL-KANAL" 8)
  (pn-layer "PNL-RAY" 9)
  (pn-layer "PNL-CIHAZ" 3)
  (pn-layer "PNL-YAZI" 2)
  (pn-layer "PNL-HATA" 1))

(defun pn-xd (strs)
  (list -3 (cons *pn-app* (mapcar '(lambda (s) (cons 1000 s)) strs))))

(defun pn-getxd (e / x)
  (setq x (assoc -3 (entget e (list *pn-app*))))
  (if x (mapcar 'cdr (cdr (cadr x)))))

(defun pn-rect (x y w h lay xd)
  (entmake
    (append
      (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay)
            '(100 . "AcDbPolyline") '(90 . 4) '(70 . 1)
            (list 10 x y) (list 10 (+ x w) y)
            (list 10 (+ x w) (+ y h)) (list 10 x (+ y h)))
      (if xd (list (pn-xd xd))))))

(defun pn-yazi (x y th s rot lay xd)
  (entmake
    (append
      (list '(0 . "TEXT") (cons 8 lay) (list 10 x y 0.0) (cons 40 th)
            (cons 1 s) (cons 50 rot) '(72 . 1) (list 11 x y 0.0) '(73 . 2))
      (if xd (list (pn-xd xd))))))

;; ---------- renkli cizim parcaciklari (renk: RGB sayisi) ----------
(defun pn-dolgu (x y w h rgb lay xd)
  (entmake
    (append
      (list '(0 . "SOLID") (cons 8 lay) (cons 420 rgb)
            (list 10 x y 0.0) (list 11 (+ x w) y 0.0)
            (list 12 x (+ y h) 0.0) (list 13 (+ x w) (+ y h) 0.0))
      (if xd (list (pn-xd xd))))))

(defun pn-cizgi (x1 y1 x2 y2 rgb lay xd)
  (entmake
    (append (list '(0 . "LINE") (cons 8 lay) (cons 420 rgb)
                  (list 10 x1 y1 0.0) (list 11 x2 y2 0.0))
            (if xd (list (pn-xd xd))))))

(defun pn-kutu (x y w h dolgu cizgi lay xd)
  (pn-dolgu x y w h dolgu lay xd)
  (pn-cizgi x y (+ x w) y cizgi lay xd)
  (pn-cizgi (+ x w) y (+ x w) (+ y h) cizgi lay xd)
  (pn-cizgi (+ x w) (+ y h) x (+ y h) cizgi lay xd)
  (pn-cizgi x (+ y h) x y cizgi lay xd))

(defun pn-vida (x y r)
  (entmake (list '(0 . "CIRCLE") '(8 . "PNL-CIHAZ") (cons 420 5263440)
                 (list 10 x y 0.0) (cons 40 r)))
  (pn-cizgi (- x (* r 0.7)) (- y (* r 0.7)) (+ x (* r 0.7)) (+ y (* r 0.7))
            5263440 "PNL-CIHAZ" nil))

;; ortali, genislige sigan, renkli yazi (blok icin)
(defun pn-et (x y th maxw s rgb)
  (if (and (/= s "") (/= s "-"))
    (entmake
      (list '(0 . "TEXT") '(8 . "PNL-YAZI") (cons 420 rgb) (list 10 x y 0.0)
            (cons 40 (min th (/ maxw (* 0.85 (strlen s))))) (cons 1 s)
            '(72 . 1) (list 11 x y 0.0) '(73 . 2)))))

;; etiket seridi: sari zemin, siyah yazi
(defun pn-serit (x y w s)
  (pn-kutu x y w 8.0 16769126 5263440 "PNL-CIHAZ" nil)
  (pn-et (+ x (/ w 2.0)) (+ y 4.0) 5.0 (- w 2.0) s 0))

;; sigorta, kacak akim, ana salter
(defun pn-salter (tip lbl amp w h / n m i x kol)
  (setq n (max 1 (fix (+ 0.5 (/ w 18.0))))
        m (/ w n)
        kol (cond ((= tip "ANA") 13639712) ((= tip "KACAK") 2062260) (T 3158064))
        i 0)
  (pn-kutu 0.0 0.0 w h 14277081 5263440 "PNL-CIHAZ" nil)
  ;; on yuz (kapaktan disari cikan kisim)
  (pn-kutu 0.0 (* h 0.22) w (* h 0.56) 16448250 5263440 "PNL-CIHAZ" nil)
  (repeat n
    (setq x (+ (* i m) (/ m 2.0)))
    (if (> i 0) (pn-cizgi (* i m) 0.0 (* i m) h 10526880 "PNL-CIHAZ" nil))
    (pn-vida x (- h 8.0) 3.5)
    (pn-vida x 8.0 3.5)
    (setq i (1+ i)))
  ;; kol: tum kutuplari birlestirir
  (pn-kutu 3.0 (* h 0.43) (- w 6.0) (* h 0.17) kol 0 "PNL-CIHAZ" nil)
  (pn-cizgi 4.0 (* h 0.515) (- w 4.0) (* h 0.515) 16777215 "PNL-CIHAZ" nil)
  (pn-et (/ w 2.0) (* h 0.69) 5.5 (- w 3.0) (if (= amp "-") "" (strcat amp "A")) 0)
  ;; kacak akim test butonu
  (if (= tip "KACAK")
    (progn
      (pn-kutu (- w 11.0) (- (* h 0.78) 8.0) 8.0 6.0 16761095 0 "PNL-CIHAZ" nil)
      (pn-et (- w 7.0) (- (* h 0.78) 5.0) 4.0 6.0 "T" 0)))
  (pn-serit 1.5 (* h 0.27) (- w 3.0) lbl))

(defun pn-parafudr (lbl w h / n m i)
  (setq n (max 1 (fix (+ 0.5 (/ w 18.0)))) m (/ w n) i 0)
  (pn-kutu 0.0 0.0 w h 14277081 5263440 "PNL-CIHAZ" nil)
  (repeat n
    (pn-vida (+ (* i m) (/ m 2.0)) (- h 7.0) 3.5)
    (pn-vida (+ (* i m) (/ m 2.0)) 7.0 3.5)
    ;; degistirilebilir kartus ve yesil durum penceresi
    (pn-kutu (+ (* i m) 1.5) (* h 0.18) (- m 3.0) (* h 0.64) 15087942 5263440 "PNL-CIHAZ" nil)
    (pn-kutu (+ (* i m) 4.0) (* h 0.62) (- m 8.0) 8.0 3129689 0 "PNL-CIHAZ" nil)
    (setq i (1+ i)))
  (pn-serit 1.5 (* h 0.30) (- w 3.0) lbl))

(defun pn-kontaktor (lbl amp w h / i m)
  (setq m (/ w 3.0) i 0)
  (pn-kutu 0.0 0.0 w h 4871528 0 "PNL-CIHAZ" nil)
  (pn-kutu 2.0 (- h 17.0) (- w 4.0) 15.0 10066329 0 "PNL-CIHAZ" nil)
  (pn-kutu 2.0 2.0 (- w 4.0) 15.0 10066329 0 "PNL-CIHAZ" nil)
  (repeat 3
    (pn-vida (+ (* i m) (/ m 2.0)) (- h 9.5) 4.0)
    (pn-vida (+ (* i m) (/ m 2.0)) 9.5 4.0)
    (setq i (1+ i)))
  (pn-kutu 5.0 (* h 0.28) (- w 10.0) (* h 0.44) 15132390 0 "PNL-CIHAZ" nil)
  (pn-et (/ w 2.0) (* h 0.62) 6.0 (- w 14.0) (if (= amp "-") "" (strcat amp "A")) 0)
  (pn-serit 7.0 (* h 0.36) (- w 14.0) lbl))

(defun pn-role (lbl w h)
  (pn-kutu 0.0 0.0 w h 7042964 0 "PNL-CIHAZ" nil)
  (pn-vida (* w 0.28) (- h 8.0) 2.8)
  (pn-vida (* w 0.72) (- h 8.0) 2.8)
  (pn-vida (* w 0.28) 8.0 2.8)
  (pn-vida (* w 0.72) 8.0 2.8)
  (pn-kutu 2.0 (* h 0.22) (- w 4.0) (* h 0.56) 15132390 0 "PNL-CIHAZ" nil)
  (pn-kutu (- (/ w 2.0) 2.5) (* h 0.62) 5.0 5.0 3129689 0 "PNL-CIHAZ" nil)
  (pn-serit 3.0 (* h 0.32) (- w 6.0) lbl))

(defun pn-blok (p / n w h tip lbl amp)
  (setq w (pn-w p) h (pn-h p) tip (pn-tip p) lbl (pn-lbl p) amp (nth 3 p)
        n (vl-string-translate "<>/\\\":;?*|,=`'" "______________"
            (strcat "PNL2_" tip "_" lbl "_" amp "_" (nth 2 p) "_"
                    (nth 4 p) "x" (nth 5 p))))
  (if (not (tblsearch "BLOCK" n))
    (progn
      (entmake (list '(0 . "BLOCK") (cons 2 n) '(70 . 0) '(10 0.0 0.0 0.0)))
      (cond
        ((member tip '("SIGORTA" "KACAK" "ANA")) (pn-salter tip lbl amp w h))
        ((= tip "PARAFUDR") (pn-parafudr lbl w h))
        ((= tip "KONTAKTOR") (pn-kontaktor lbl amp w h))
        ((= tip "ROLE") (pn-role lbl w h))
        (T (pn-kutu 0.0 0.0 w h 13421772 5263440 "PNL-CIHAZ" nil)
           (pn-serit 2.0 (- (/ h 2.0) 4.0) (- w 4.0) lbl)))
      (entmake '((0 . "ENDBLK")))))
  n)

;; delikli kablo kanali
(defun pn-kanal (x y w h xd / t1 dik)
  (setq dik (> h w) t1 6.0)
  (pn-kutu x y w h 9413552 4212304 "PNL-KANAL" xd)
  (while (< t1 (- (if dik h w) 3.0))
    (if dik
      (progn
        (pn-dolgu x (+ y t1) (* w 0.22) 5.0 5595750 "PNL-KANAL" xd)
        (pn-dolgu (+ x (* w 0.78)) (+ y t1) (* w 0.22) 5.0 5595750 "PNL-KANAL" xd))
      (progn
        (pn-dolgu (+ x t1) y 5.0 (* h 0.22) 5595750 "PNL-KANAL" xd)
        (pn-dolgu (+ x t1) (+ y (* h 0.78)) 5.0 (* h 0.22) 5595750 "PNL-KANAL" xd)))
    (setq t1 (+ t1 12.0))))

;; 35 mm DIN ray
(defun pn-ray (x cy w xd / t1)
  (pn-kutu x (- cy 17.5) w 35.0 12105912 4210752 "PNL-RAY" xd)
  (pn-cizgi x (- cy 12.5) (+ x w) (- cy 12.5) 4210752 "PNL-RAY" xd)
  (pn-cizgi x (+ cy 12.5) (+ x w) (+ cy 12.5) 4210752 "PNL-RAY" xd)
  (setq t1 8.0)
  (while (< (+ t1 15.0) w)
    (pn-kutu (+ x t1) (- cy 3.0) 15.0 6.0 7368816 4210752 "PNL-RAY" xd)
    (setq t1 (+ t1 25.0))))

(defun pn-koy (p id x y / n)
  (setq n (pn-blok p))
  (entmake (list '(0 . "INSERT") '(8 . "PNL-CIHAZ") (cons 2 n)
                 (list 10 x y 0.0)
                 (pn-xd (append (list "PART" id) p)))))

;; ---------- ayarlar: (W H kanal yedek mod bosluk) ----------
(defun pn-ayar (a / w h k y m b)
  (setq w (pn-real "Pano ic genisligi (mm)" (nth 0 a))
        h (pn-real "Pano ic yuksekligi (mm)" (nth 1 a))
        k (pn-real "Kablo kanali genisligi (mm)" (nth 2 a))
        y (pn-yedek (nth 3 a)))
  (initget "Standart Kompakt")
  (setq m (getkword (strcat "\nYerlesim [Standart/Kompakt] <" (nth 4 a) ">: ")))
  (if (not m) (setq m (nth 4 a)))
  (setq b (pn-real "Cihaz ile kanal arasi dikey bosluk (mm)" (nth 5 a)))
  (list w h k y m b))

;; ---------- parca girisi ----------
(defun pn-sor (no sonkacak / tip lbl kutup akim w h grp)
  (initget "Anasalter Parafudr Kacak Sigorta KOntaktor Role Diger Bitti")
  (setq tip (getkword
    "\nParca [Anasalter/Parafudr/Kacak/Sigorta/KOntaktor/Role/Diger/Bitti] <Bitti>: "))
  (if (and tip (/= tip "Bitti"))
    (progn
      (setq tip (pn-up tip))
      (if (= tip "ANASALTER") (setq tip "ANA"))
      (setq lbl (pn-text "Etiket" (strcat (pn-onek tip) (itoa no)))
            kutup (pn-text "Kutup sayisi" (pn-defkutup tip))
            akim (pn-text "Akim (A), yoksa -" "-")
            w (pn-real "Genislik (mm)" (pn-defw tip kutup))
            h (pn-real "Yukseklik (mm)" (pn-defh tip))
            grp "-")
      (if (= tip "SIGORTA")
        (setq grp (pn-text "Bagli kacak akim etiketi, yoksa -" sonkacak)))
      (list tip lbl kutup akim (pn-str w) (pn-str h) grp (itoa no)))))

(defun pn-elle ( / p liste no adet i son)
  (setq no 1 son "-")
  (while (setq p (pn-sor no son))
    (initget 6)
    (setq adet (getint "\nAdet <1>: ") i 0)
    (if (not adet) (setq adet 1))
    (repeat adet
      (setq liste (append liste
              (list (list (pn-tip p)
                          (if (= i 0) (pn-lbl p) (strcat (pn-onek (pn-tip p)) (itoa no)))
                          (nth 2 p) (nth 3 p) (nth 4 p) (nth 5 p) (pn-grp p) (itoa no))))
            i (1+ i)
            no (1+ no)))
    (if (= (pn-tip p) "KACAK") (setq son (pn-lbl (nth (- (length liste) adet) liste)))))
  liste)

;; CSV: tip;etiket;kutup;akim;adet;genislik;yukseklik;grup
(defun pn-csv ( / fn f s c liste no tip kutup adet i lbl)
  (setq fn (getfiled "Malzeme listesi" "" "csv" 0) no 1)
  (if (and fn (setq f (open fn "r")))
    (progn
      (read-line f) ; baslik satiri
      (while (setq s (read-line f))
        (setq c (mapcar '(lambda (x) (vl-string-trim " \t\r" x)) (pn-split s ";")))
        (while (< (length c) 8) (setq c (append c (list ""))))
        (setq tip (pn-up (nth 0 c)))
        (cond
          ((member tip '("ANA" "PARAFUDR" "KACAK" "SIGORTA" "KONTAKTOR" "ROLE" "DIGER"))
            (setq kutup (if (= (nth 2 c) "") (pn-defkutup tip) (nth 2 c))
                  adet (fix (pn-num (nth 4 c) 1))
                  i 0)
            (repeat adet
              (setq lbl (cond ((= (nth 1 c) "") (strcat (pn-onek tip) (itoa no)))
                              ((= adet 1) (nth 1 c))
                              (T (strcat (nth 1 c) "." (itoa (1+ i))))))
              (setq liste (append liste (list (list tip lbl kutup
                            (if (= (nth 3 c) "") "-" (nth 3 c))
                            (pn-str (pn-num (nth 5 c) (pn-defw tip kutup)))
                            (pn-str (pn-num (nth 6 c) (pn-defh tip)))
                            (if (= (nth 7 c) "") "-" (nth 7 c))
                            (itoa no))))
                    i (1+ i)
                    no (1+ no))))
          ((/= s "") (princ (strcat "\nAtlanan satir: " s)))))
      (close f)))
  liste)

;; ---------- yerlesim ----------
(defun pn-sec (liste tipler)
  (vl-remove-if-not '(lambda (p) (member (pn-tip p) tipler)) liste))

(defun pn-sirala (liste)
  (mapcar '(lambda (i) (nth i liste))
          (vl-sort-i (mapcar 'pn-seq liste) '<)))

;; bolum = birim listesi; birim = birlikte kalmasi istenen parcalar
(defun pn-bolumler (liste mod / kacaklar adlar tek)
  (setq kacaklar (pn-sec liste '("KACAK"))
        adlar (mapcar '(lambda (k) (strcase (pn-lbl k))) kacaklar))
  (if (= mod "Kompakt")
    (list (mapcar 'list
      (append
        (pn-sec liste '("ANA"))
        (pn-sec liste '("PARAFUDR"))
        (apply 'append
          (mapcar '(lambda (k)
                     (cons k (vl-remove-if-not
                               '(lambda (s) (= (strcase (pn-grp s)) (strcase (pn-lbl k))))
                               (pn-sec liste '("SIGORTA")))))
                  kacaklar))
        (vl-remove-if '(lambda (s) (member (strcase (pn-grp s)) adlar))
                      (pn-sec liste '("SIGORTA")))
        (pn-sec liste '("KONTAKTOR"))
        (pn-sec liste '("ROLE"))
        (pn-sec liste '("DIGER")))))
    (list
      (mapcar 'list (append (pn-sec liste '("ANA")) (pn-sec liste '("PARAFUDR"))))
      (mapcar '(lambda (k)
                 (cons k (vl-remove-if-not
                           '(lambda (s) (= (strcase (pn-grp s)) (strcase (pn-lbl k))))
                           (pn-sec liste '("SIGORTA")))))
              kacaklar)
      (mapcar 'list (vl-remove-if '(lambda (s) (member (strcase (pn-grp s)) adlar))
                                  (pn-sec liste '("SIGORTA"))))
      (mapcar 'list (append (pn-sec liste '("KONTAKTOR")) (pn-sec liste '("ROLE"))))
      (mapcar 'list (pn-sec liste '("DIGER"))))))

(defun pn-satirlar (bolumler kap / rows cur used uw)
  (setq used 0.0)
  (foreach bol bolumler
    (if cur (setq rows (cons (reverse cur) rows) cur nil used 0.0))
    (foreach birim bol
      (setq uw (apply '+ (mapcar 'pn-w birim)))
      (if (and cur (> (+ used uw) kap) (<= uw kap))
        (setq rows (cons (reverse cur) rows) cur nil used 0.0))
      (foreach p birim
        (if (and cur (> (+ used (pn-w p)) (+ kap 0.001)))
          (setq rows (cons (reverse cur) rows) cur nil used 0.0))
        (setq cur (cons p cur) used (+ used (pn-w p))))))
  (if cur (setq rows (cons (reverse cur) rows)))
  (reverse rows))

(defun pn-ciz (liste a id x0 y0 / w h k yedek mod bos gap net kap rows y rh cy x
                                   dolu no d genis uyari)
  (setq w (nth 0 a) h (nth 1 a) k (nth 2 a) yedek (nth 3 a)
        mod (nth 4 a) bos (nth 5 a)
        gap (if (= mod "Kompakt") 0.0 10.0)
        net (- w (* 2 k) (* 2 gap))
        kap (if (= mod "Kompakt") net (* net (- 1.0 (/ yedek 100.0))))
        d (list "DECO" id))
  (if (<= net 0)
    (princ "\nHATA: Pano genisligi kanallara bile yetmiyor.")
    (progn
      (setq rows (pn-satirlar (pn-bolumler (pn-sirala liste) mod) kap))
      (pn-dolgu x0 y0 w h 15921122 "PNL-GOVDE" d)
      (pn-rect (- x0 8.0) (- y0 8.0) (+ w 16.0) (+ h 16.0) "PNL-GOVDE" d)
      (pn-rect x0 y0 w h "PNL-GOVDE"
        (list "FRAME" id (pn-str w) (pn-str h) (pn-str k) (pn-str yedek) mod (pn-str bos)))
      (pn-kanal x0 y0 k h d)
      (pn-kanal (- (+ x0 w) k) y0 k h d)
      (setq y (- (+ y0 h) k) no 1)
      (pn-kanal (+ x0 k) y (- w (* 2 k)) k d)
      (foreach row rows
        (setq rh (+ (apply 'max (mapcar 'pn-h row)) (* 2 bos))
              cy (- y (/ rh 2.0))
              x (+ x0 k gap)
              dolu (apply '+ (mapcar 'pn-w row))
              genis nil)
        (pn-ray (+ x0 k) cy (- w (* 2 k)) d)
        (foreach p row
          (pn-koy p id x (- cy (/ (pn-h p) 2.0)))
          (if (> (pn-w p) (+ net 0.001)) (setq genis T))
          (setq x (+ x (pn-w p))))
        (if genis (setq uyari (cons (strcat "Ray " (itoa no) ": cihaz raya sigmiyor") uyari)))
        (pn-yazi (+ x0 w 90.0) cy 10.0
          (strcat "Ray " (itoa no) ": bos %" (pn-str (* 100.0 (- 1.0 (/ dolu net)))))
          0.0 "PNL-YAZI" d)
        (setq y (- y rh k) no (1+ no))
        (pn-kanal (+ x0 k) y (- w (* 2 k)) k d))
      (if (< y (- y0 0.001))
        (setq uyari (cons (strcat "Yukseklik yetmiyor. En az " (pn-str (+ h (- y0 y)))
                                  " mm gerekli") uyari)))
      (setq y (+ y0 h 20.0))
      (foreach u uyari
        (pn-yazi (+ x0 (/ w 2.0)) y 12.0 u 0.0 "PNL-HATA" d)
        (princ (strcat "\nUYARI: " u))
        (setq y (+ y 20.0)))
      (princ (strcat "\n" (itoa (length liste)) " parca, " (itoa (length rows)) " ray.")))))

;; ---------- cizimden okuma ----------
(defun pn-hepsi (id / ss i e x r)
  (if (setq ss (ssget "_X" (list (list -3 (list *pn-app*)))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) x (pn-getxd e) i (1+ i))
        (if (= (cadr x) id) (setq r (cons (cons e x) r))))))
  r)

(defun pn-parcalar (hepsi / r)
  (foreach o hepsi
    (if (= (cadr o) "PART") (setq r (cons (cdddr o) r))))
  r)

(defun pn-panosec ( / s x)
  (setq s (entsel "\nPanonun dis cercevesini secin: "))
  (if s (setq x (pn-getxd (car s))))
  (if (= (car x) "FRAME")
    (list (car s) x)
    (progn (princ "\nBu bir PANO cercevesi degil.") nil)))

(defun pn-ayaroku (x)
  (list (atof (nth 2 x)) (atof (nth 3 x)) (atof (nth 4 x))
        (atof (nth 5 x)) (nth 6 x) (atof (nth 7 x))))

;; ---------- komutlar ----------
(defun c:PANO ( / a m liste pt id)
  (pn-init)
  (setq a (pn-ayar (list 600.0 800.0 50.0 20.0 "Standart" 20.0)))
  (initget "Elle Csv")
  (setq m (getkword "\nMalzeme girisi [Elle/Csv] <Elle>: "))
  (setq liste (if (= m "Csv") (pn-csv) (pn-elle)))
  (cond
    ((not liste) (princ "\nMalzeme yok."))
    ((setq pt (getpoint "\nPanonun sol alt kosesi: "))
      (setq pt (trans pt 1 0)
            id (rtos (getvar "CDATE") 2 8))
      (pn-ciz liste a id (car pt) (cadr pt))))
  (princ))

(defun c:PANOEKLE ( / s x id p pt no)
  (pn-init)
  (if (setq s (pn-panosec))
    (progn
      (setq x (cadr s) id (cadr x) no 1)
      (foreach q (pn-parcalar (pn-hepsi id))
        (setq no (max no (1+ (pn-seq q)))))
      (if (and (setq p (pn-sor no "-"))
               (setq pt (getpoint "\nYerlestirme noktasi (sol alt): ")))
        (progn
          (setq pt (trans pt 1 0))
          (pn-koy p id (car pt) (cadr pt))
          (princ "\nEklendi. Otomatik hizalamak icin PANODIZ.")))))
  (princ))

(defun c:PANODIZ ( / s x id hepsi liste a p0)
  (pn-init)
  (if (setq s (pn-panosec))
    (progn
      (setq x (cadr s) id (cadr x)
            p0 (cdr (assoc 10 (entget (car s))))
            a (pn-ayar (pn-ayaroku x))
            hepsi (pn-hepsi id)
            liste (pn-parcalar hepsi))
      (if (and liste (> (car a) (+ (* 2 (caddr a)) 20.0)))
        (progn
          (foreach o hepsi (entdel (car o)))
          (pn-ciz liste a id (car p0) (cadr p0)))
        (princ "\nParca yok veya olculer gecersiz; cizim degistirilmedi."))))
  (princ))

(defun c:PANORAPOR ( / s liste anahtar sayim k)
  (if (setq s (pn-panosec))
    (progn
      (setq liste (pn-parcalar (pn-hepsi (cadr (cadr s)))))
      (foreach p liste
        (setq anahtar (strcat (pn-tip p) "  " (nth 2 p) "P  " (nth 3 p) "A  "
                              (nth 4 p) "x" (nth 5 p) " mm")
              k (assoc anahtar sayim))
        (setq sayim (if k
                      (subst (cons anahtar (1+ (cdr k))) k sayim)
                      (cons (cons anahtar 1) sayim))))
      (textscr)
      (princ "\n--- MALZEME LISTESI ---")
      (foreach k (reverse sayim)
        (princ (strcat "\n" (itoa (cdr k)) " adet  " (car k))))))
  (princ))

(princ "\nPANO.LSP yuklendi. Komutlar: PANO, PANOEKLE, PANODIZ, PANORAPOR")
(princ)
