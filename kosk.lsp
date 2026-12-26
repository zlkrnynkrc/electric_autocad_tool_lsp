;;; KOSK.LSP v3 - Trafo kosku: plan, gorunusler, kesit, topraklama, tek hat
;;; Komut: KOSK    Birim: mm    CSV ayirici: ;
;;; Model ve olculer ORNEK degerlerdir (resmi TEDAS tip projesi degildir).
;;; Imalatci katalogu, sartname ve yonetmelige gore dogrulayin.
;;; Hucre: (tip ad cihaz akim genislik derinlik AT GT)

;; =============== cizim yardimcilari ===============
(defun kk:layer (ad renk)
  (if (not (tblsearch "LAYER" ad))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 ad) '(70 . 0) (cons 62 renk)))))

(defun kk:ltype ()
  (if (not (tblsearch "LTYPE" "KOSK-KESIK"))
    (entmake (list '(0 . "LTYPE") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLinetypeTableRecord") '(2 . "KOSK-KESIK") '(70 . 0)
                   '(3 . "Kesik") '(72 . 65) '(73 . 2) '(40 . 150.0)
                   '(49 . 100.0) '(74 . 0) '(49 . -50.0) '(74 . 0)))))

(defun kk:pt (x y) (list (+ (car kk:org) x) (+ (cadr kk:org) y) 0.0))

(defun kk:line (la x1 y1 x2 y2)
  (entmake (list '(0 . "LINE") (cons 8 la) (cons 10 (kk:pt x1 y1)) (cons 11 (kk:pt x2 y2)))))

(defun kk:dline (la x1 y1 x2 y2)
  (entmake (list '(0 . "LINE") (cons 8 la) '(6 . "KOSK-KESIK")
                 (cons 10 (kk:pt x1 y1)) (cons 11 (kk:pt x2 y2)))))

(defun kk:rect (la x1 y1 x2 y2)
  (kk:line la x1 y1 x2 y1) (kk:line la x2 y1 x2 y2)
  (kk:line la x2 y2 x1 y2) (kk:line la x1 y2 x1 y1))

(defun kk:drect (la x1 y1 x2 y2)
  (kk:dline la x1 y1 x2 y1) (kk:dline la x2 y1 x2 y2)
  (kk:dline la x2 y2 x1 y2) (kk:dline la x1 y2 x1 y1))

;; dolu dikdortgen (beton duvar)
(defun kk:dolu (la x1 y1 x2 y2)
  (entmake (list '(0 . "SOLID") (cons 8 la) (cons 10 (kk:pt x1 y1)) (cons 11 (kk:pt x2 y1))
                 (cons 12 (kk:pt x1 y2)) (cons 13 (kk:pt x2 y2)))))

(defun kk:circle (la x y r)
  (entmake (list '(0 . "CIRCLE") (cons 8 la) (cons 10 (kk:pt x y)) (cons 40 r))))

(defun kk:arc (la x y r a1 a2)
  (entmake (list '(0 . "ARC") (cons 8 la) (cons 10 (kk:pt x y)) (cons 40 r)
                 (cons 50 a1) (cons 51 a2))))

;; hizalama: 0 sol, 1 orta, 2 sag
(defun kk:yazi (x y h s hz)
  (entmake (list '(0 . "TEXT") '(8 . "KOSK-YAZI") (cons 10 (kk:pt x y)) (cons 40 h)
                 (cons 1 s) (cons 72 hz) (cons 11 (kk:pt x y)) '(73 . 2))))
(defun kk:text (x y h s) (kk:yazi x y h s 1))

;; yatay ve dusey olcu cizgileri
(defun kk:olcuy (x1 x2 y)
  (kk:line "KOSK-OLCU" x1 y x2 y)
  (foreach x (list x1 x2)
    (kk:line "KOSK-OLCU" x (- y 80) x (+ y 80))
    (kk:line "KOSK-OLCU" (- x 50) (- y 50) (+ x 50) (+ y 50)))
  (kk:text (/ (+ x1 x2) 2.0) (+ y 90) 80.0 (kk:fmt (- x2 x1))))

(defun kk:olcud (y1 y2 x)
  (kk:line "KOSK-OLCU" x y1 x y2)
  (foreach y (list y1 y2)
    (kk:line "KOSK-OLCU" (- x 80) y (+ x 80) y)
    (kk:line "KOSK-OLCU" (- x 50) (- y 50) (+ x 50) (+ y 50)))
  (kk:yazi (- x 90) (/ (+ y1 y2) 2.0) 80.0 (kk:fmt (- y2 y1)) 2))

;; =============== genel yardimcilar ===============
(defun kk:split (s / p l)
  (while (setq p (vl-string-search ";" s))
    (setq l (cons (substr s 1 p) l)
          s (substr s (+ p 2))))
  (mapcar '(lambda (a) (vl-string-trim " \t\r\"" a)) (reverse (cons s l))))

(defun kk:num (s def / v)
  (if (and s (/= s ""))
    (progn
      (setq v (distof (vl-string-translate "," "." s) 2))
      (if (and v (>= v 0))
        v
        (progn (prompt (strcat "\nUYARI: gecersiz sayi '" s "'")) def)))
    def))

(defun kk:str (s def) (if (and s (/= s "")) s def))

(defun kk:fmt (v / dz r)
  (setq dz (getvar "DIMZIN"))
  (setvar "DIMZIN" 8)
  (setq r (rtos v 2 1))
  (setvar "DIMZIN" dz)
  r)

(defun kk:std (i / l)
  (setq l '(100 160 250 400 630 800 1000 1250 1600 2000 2500 3200 4000 5000))
  (while (and (cdr l) (< (car l) i)) (setq l (cdr l)))
  (car l))

(defun kk:uyar (msg) (setq kk:uyarilar (append kk:uyarilar (list msg))))

(defun kk:topla (l) (apply '+ (cons 0.0 l)))

;; =============== varsayilanlar ve modeller ===============
;; hucre genislik / derinlik, gerilim sinifina gore (tipik)
(defun kk:gen (cih tip)
  (if (> kk:U1 24.0)
    (cond ((= cih "KES") 1000.0) (T 750.0))
    (cond ((= cih "KES") 750.0) ((= tip "OLCU") 750.0) (T 500.0))))
(defun kk:der () (if (> kk:U1 24.0) 1400.0 950.0))
(defun kk:um () (cond ((> kk:U1 24.0) "36") ((> kk:U1 12.0) "24") (T "12")))

(defun kk:hucre (tip ad cih akim at gt)
  (list tip ad cih akim (kk:gen cih tip) (kk:der) at gt))

(defun kk:sifirla ()
  (setq kk:pre nil
        kk:proje "TRAFO KOSKU"
        kk:L 0.0 kk:W 2500.0 kk:H 2600.0 kk:duvar 100.0
        kk:U1 34.5 kk:U2 0.4 kk:koridor 1000.0
        kk:hucreler nil
        kk:trafo (list "TR1" 1000.0 1800.0 1100.0)
        kk:ag (list "AG PANO" 1400.0 500.0)
        kk:cikislar nil))

(defun kk:cikis-yap (n a / i)
  (setq i 1 kk:cikislar nil)
  (while (<= i n)
    (setq kk:cikislar (append kk:cikislar (list (list (strcat "F" (itoa i)) a "YEDEK")))
          i (1+ i))))

(defun kk:model (no / kva)
  (kk:sifirla)
  (setq kva (nth (1- no) '(400.0 630.0 1000.0 1600.0 1000.0 0.0))
        kk:proje (nth (1- no) '("M1 400 KVA KOSK" "M2 630 KVA KOSK" "M3 1000 KVA KOSK"
                                "M4 1600 KVA KOSK" "M5 1000 KVA ABONE OLCULU"
                                "M6 DAGITIM MERKEZI")))
  (setq kk:hucreler (list (kk:hucre "GIRIS" "H01" "YA" 630.0 "-" "-")
                          (kk:hucre "CIKIS" "H02" "YA" 630.0 "-" "-")))
  (cond
    ((< no 3)
     (setq kk:hucreler (append kk:hucreler
             (list (kk:hucre "TRAFO" "H03" "SYA" (if (= no 1) 16.0 25.0) "-" "-")))))
    ((< no 5)
     (setq kk:hucreler (append kk:hucreler
             (list (kk:hucre "TRAFO" "H03" "KES" 630.0 "30/5-5" "-")))))
    ((= no 5)
     (setq kk:hucreler (append kk:hucreler
             (list (kk:hucre "OLCU" "H03" "AYR" 630.0 "20/5-5" "34.5/0.1")
                   (kk:hucre "TRAFO" "H04" "KES" 630.0 "30/5-5" "-")))))
    (T
     (setq kk:hucreler (append kk:hucreler
             (list (kk:hucre "GERILIM" "H03" "AYR" 630.0 "-" "34.5/0.1")
                   (kk:hucre "CIKIS" "H04" "KES" 630.0 "200/5-5" "-")
                   (kk:hucre "CIKIS" "H05" "KES" 630.0 "200/5-5" "-"))))))
  (if (> kva 0)
    (progn
      (setq kk:trafo (list "TR1" kva
                           (nth (1- no) '(1400.0 1500.0 1800.0 2100.0 1800.0))
                           (nth (1- no) '(850.0 950.0 1100.0 1300.0 1100.0))))
      (kk:cikis-yap (nth (1- no) '(4 4 6 8 6)) (nth (1- no) '(160.0 250.0 400.0 400.0 400.0))))))

;; =============== CSV ===============
(defun kk:csv (dosya / f s a tip cih)
  (if (setq f (open dosya "r"))
    (progn
      (kk:sifirla)
      (while (setq s (read-line f))
        (setq a (kk:split s)
              tip (strcase (car a)))
        (cond
          ((or (= tip "") (= (substr tip 1 1) "#")))
          ((= tip "PROJE") (setq kk:proje (kk:str (nth 1 a) kk:proje)))
          ((= tip "KOSK")
           (setq kk:L (kk:num (nth 1 a) kk:L) kk:W (kk:num (nth 2 a) kk:W)
                 kk:duvar (kk:num (nth 3 a) kk:duvar) kk:H (kk:num (nth 4 a) kk:H)))
          ((= tip "PREFAB")
           (setq kk:pre (list (kk:num (nth 1 a) 2850.0) (kk:num (nth 2 a) 1700.0) (kk:num (nth 3 a) 600.0))))
          ((= tip "GERILIM")
           (setq kk:U1 (kk:num (nth 1 a) kk:U1) kk:U2 (kk:num (nth 2 a) kk:U2)))
          ((= tip "KORIDOR") (setq kk:koridor (kk:num (nth 1 a) kk:koridor)))
          ((= tip "HUCRE")
           (setq tip (strcase (kk:str (nth 1 a) "GIRIS"))
                 cih (strcase (kk:str (nth 3 a) "YA")))
           (setq kk:hucreler
             (append kk:hucreler
               (list (list tip (kk:str (nth 2 a) "H") cih
                           (kk:num (nth 4 a) 630.0)
                           (kk:num (nth 5 a) (kk:gen cih tip))
                           (kk:num (nth 6 a) (kk:der))
                           (kk:str (nth 7 a) "-") (kk:str (nth 8 a) "-"))))))
          ((= tip "TRAFO")
           (setq kk:trafo (list (kk:str (nth 1 a) "TR1") (kk:num (nth 2 a) 1000.0)
                                (kk:num (nth 3 a) 1800.0) (kk:num (nth 4 a) 1100.0))))
          ((= tip "AGPANO")
           (setq kk:ag (list (kk:str (nth 1 a) "AG PANO") (kk:num (nth 2 a) 1400.0)
                             (kk:num (nth 3 a) 500.0))))
          ((= tip "AGCIKIS")
           (setq kk:cikislar
             (append kk:cikislar
               (list (list (kk:str (nth 1 a) "F") (kk:num (nth 2 a) 250.0) (kk:str (nth 3 a) "-"))))))
          (T (prompt (strcat "\nUYARI: bilinmeyen satir: " s)))))
      (close f)
      T)
    (progn (prompt "\nDosya acilamadi.") nil)))

(defun kk:yaz (f l / s)
  (setq s (car l))
  (foreach a (cdr l) (setq s (strcat s ";" a)))
  (write-line s f))

(defun kk:kaydet (/ dosya f)
  (if (and (setq dosya (getfiled "CSV kaydet" "kosk" "csv" 1))
           (setq f (open dosya "w")))
    (progn
      (kk:yaz f (list "PROJE" kk:proje))
      (kk:yaz f (list "GERILIM" (kk:fmt kk:U1) (kk:fmt kk:U2)))
      (kk:yaz f (list "KOSK" (kk:fmt kk:L) (kk:fmt kk:W) (kk:fmt kk:duvar) (kk:fmt kk:H)))
      (kk:yaz f (list "KORIDOR" (kk:fmt kk:koridor)))
      (if kk:pre (kk:yaz f (cons "PREFAB" (mapcar 'kk:fmt kk:pre))))
      (foreach h kk:hucreler
        (kk:yaz f (list "HUCRE" (nth 0 h) (nth 1 h) (nth 2 h) (kk:fmt (nth 3 h))
                        (kk:fmt (nth 4 h)) (kk:fmt (nth 5 h)) (nth 6 h) (nth 7 h))))
      (kk:yaz f (cons "TRAFO" (cons (car kk:trafo) (mapcar 'kk:fmt (cdr kk:trafo)))))
      (kk:yaz f (cons "AGPANO" (cons (car kk:ag) (mapcar 'kk:fmt (cdr kk:ag)))))
      (foreach c kk:cikislar
        (kk:yaz f (list "AGCIKIS" (car c) (kk:fmt (cadr c)) (caddr c))))
      (close f)
      (prompt "\nKaydedildi."))))

;; =============== elle giris / duzenleme ===============
(defun kk:ask-num (msg def / v)
  (initget 6)
  (setq v (getreal (strcat "\n" msg " <" (kk:fmt def) ">: ")))
  (if v v def))

(defun kk:ask-str (msg def / v)
  (setq v (getstring T (strcat "\n" msg " <" def ">: ")))
  (if (= v "") def v))

(defun kk:ask-kw (msg kws def / v)
  (initget kws)
  (setq v (getkword (strcat "\n" msg " [" (vl-string-translate " " "/" kws) "] <" def ">: ")))
  (if v (strcase v) def))

(defun kk:ask-sira (msg def max1 / v)
  (initget 6)
  (setq v (getint (strcat "\n" msg " (1-" (itoa max1) ") <" (itoa def) ">: ")))
  (if (and v (<= v max1)) v def))

;; listeye ekle / cikar / degistir (i: 1'den baslar)
(defun kk:ekle (l i x / k r)
  (setq k 1)
  (foreach e l
    (if (= k i) (setq r (cons x r)))
    (setq r (cons e r) k (1+ k)))
  (if (>= i k) (setq r (cons x r)))
  (reverse r))

(defun kk:sil (l i / k r)
  (setq k 1)
  (foreach e l
    (if (/= k i) (setq r (cons e r)))
    (setq k (1+ k)))
  (reverse r))

(defun kk:hucre-sor (h / tip ad cih akim gen der at gt)
  (setq tip (kk:ask-kw "Tip" "Giris Cikis Trafo Olcu Kuplaj geRilim Yedek" (nth 0 h))
        ad (kk:ask-str "Adi" (nth 1 h))
        cih (kk:ask-kw "Cihaz: YA=yuk ayirici SYA=sigortali KES=kesici AYR=ayirici"
              "Ya Sya Kes Ayr"
              (cond ((= tip (nth 0 h)) (nth 2 h))
                    ((= tip "TRAFO") "SYA")
                    ((or (= tip "OLCU") (= tip "GERILIM")) "AYR")
                    ((= tip "KUPLAJ") "KES")
                    (T "YA")))
        akim (kk:ask-num "Anma akimi veya sigorta (A)" (if (= cih "SYA") 25.0 630.0))
        gen (kk:ask-num "Genislik (mm)"
              (if (and (= cih (nth 2 h)) (= tip (nth 0 h))) (nth 4 h) (kk:gen cih tip)))
        der (kk:ask-num "Derinlik (mm)" (nth 5 h))
        at (kk:ask-str "Akim trafosu orani (yoksa -)"
             (cond ((/= (nth 6 h) "-") (nth 6 h))
                   ((or (= cih "KES") (= tip "OLCU")) "30/5-5") (T "-")))
        gt (kk:ask-str "Gerilim trafosu orani (yoksa -)"
             (cond ((/= (nth 7 h) "-") (nth 7 h))
                   ((or (= tip "OLCU") (= tip "GERILIM")) (strcat (kk:fmt kk:U1) "/0.1"))
                   (T "-"))))
  (list tip ad cih akim gen der at gt))

(defun kk:listele (/ i)
  (setq i 1)
  (prompt "\n No Ad    Tip     Cihaz  Gen.   AT / GT")
  (foreach h kk:hucreler
    (prompt (strcat "\n " (itoa i) "  " (nth 1 h) "  " (nth 0 h) "  " (nth 2 h) "  "
                    (kk:fmt (nth 4 h)) "  " (nth 6 h) " / " (nth 7 h)))
    (setq i (1+ i))))

(defun kk:hucre-menu (/ is n i h)
  (while (/= is "TAMAM")
    (kk:listele)
    (setq is (kk:ask-kw "Hucreler" "Ekle Sil Duzenle Kaydet Tamam" "TAMAM")
          n (length kk:hucreler))
    (cond
      ((= is "EKLE")
       (setq h (kk:hucre-sor (kk:hucre "CIKIS" (strcat "H0" (itoa (1+ n))) "YA" 630.0 "-" "-"))
             i (kk:ask-sira "Hangi siraya" (1+ n) (1+ n))
             kk:hucreler (kk:ekle kk:hucreler i h)))
      ((and (= is "SIL") (> n 0))
       (setq kk:hucreler (kk:sil kk:hucreler (kk:ask-sira "Silinecek no" n n))))
      ((and (= is "DUZENLE") (> n 0))
       (setq i (kk:ask-sira "Duzenlenecek no" 1 n)
             h (kk:hucre-sor (nth (1- i) kk:hucreler))
             kk:hucreler (kk:ekle (kk:sil kk:hucreler i) i h)))
      ((= is "KAYDET") (kk:kaydet)))))

(defun kk:trafo-ag-sor (/ n i eski)
  (setq kk:trafo (list (kk:ask-str "Trafo adi" (car kk:trafo))
                       (kk:ask-num "Trafo gucu (kVA)" (nth 1 kk:trafo))
                       (kk:ask-num "Trafo boyu (mm)" (nth 2 kk:trafo))
                       (kk:ask-num "Trafo eni (mm)" (nth 3 kk:trafo)))
        kk:ag (list (car kk:ag)
                    (kk:ask-num "AG pano genisligi (mm)" (nth 1 kk:ag))
                    (kk:ask-num "AG pano derinligi (mm)" (nth 2 kk:ag))))
  (initget 4)
  (setq n (getint (strcat "\nAG cikis sayisi <" (itoa (length kk:cikislar)) ">: "))
        eski kk:cikislar)
  (if (not n) (setq n (length eski)))
  (setq i 0 kk:cikislar nil)
  (while (< i n)
    (setq h (cond ((nth i eski)) (T (list (strcat "F" (itoa (1+ i))) 250.0 "YEDEK")))
          kk:cikislar (append kk:cikislar
            (list (list (kk:ask-str "Cikis adi" (car h))
                        (kk:ask-num "Salter (A)" (cadr h))
                        (kk:ask-str "Yuk tanimi" (caddr h)))))
          i (1+ i))))

;; =============== hesap ===============
(defun kk:trafolu () (assoc "TRAFO" kk:hucreler))
(defun kk:hucre-top () (kk:topla (mapcar '(lambda (h) (nth 4 h)) kk:hucreler)))
(defun kk:og-boy () (if kk:pre (car kk:pre) (+ 400.0 (kk:hucre-top))))
;; ilk hucrenin ve AG pano ekseninin x konumu
(defun kk:ilk-x () (if kk:pre (max 0.0 (/ (- (car kk:pre) (kk:hucre-top)) 2.0)) 200.0))
(defun kk:ag-x (L) (if kk:pre (- L (/ (caddr kk:pre) 2.0))
                     (+ (kk:og-boy) (kk:tr-boy) 200.0 (/ (nth 1 kk:ag) 2.0))))
(defun kk:tr-boy () (if kk:pre (cadr kk:pre) (if (kk:trafolu) (+ 600.0 (nth 2 kk:trafo)) 0.0)))
(defun kk:ag-boy () (if kk:pre (caddr kk:pre) (if (kk:trafolu) (+ 400.0 (nth 1 kk:ag)) 0.0)))
(defun kk:min-boy () (+ (kk:og-boy) (kk:tr-boy) (kk:ag-boy) (if kk:pre 80.0 0.0)))

;; =============== yerlesim plani ===============
;; on duvar kapisi: duvari keser, kanatlari disa acar
(defun kk:kapi (x1 x2 / g r d)
  (setq g (- x2 x1) r (/ g 2.0) d (- kk:duvar))
  (kk:line "KOSK-KAPI" x1 d x1 (- d r))
  (kk:arc "KOSK-KAPI" x1 d r (* 1.5 pi) 0.0)
  (kk:line "KOSK-KAPI" x2 d x2 (- d r))
  (kk:arc "KOSK-KAPI" x2 d r pi (* 1.5 pi)))

(defun kk:panjur-plan (x1 x2 y1 y2 / y)
  (kk:rect "KOSK-KAPI" x1 y1 x2 y2)
  (setq y (+ y1 (/ (- y2 y1) 3.0)))
  (kk:line "KOSK-KAPI" x1 y x2 y)
  (setq y (+ y (/ (- y2 y1) 3.0)))
  (kk:line "KOSK-KAPI" x1 y x2 y))

(defun kk:duvarlar (L bolum / d x son)
  (setq d kk:duvar)
  ;; arka ve yan duvarlar
  (kk:dolu "KOSK-DUVAR" (- d) kk:W (+ L d) (+ kk:W d))
  (kk:dolu "KOSK-DUVAR" (- d) 0.0 0.0 kk:W)
  (kk:dolu "KOSK-DUVAR" L 0.0 (+ L d) kk:W)
  ;; on duvar, kapi bosluklari haric
  (setq son (- d))
  (foreach b bolum
    (kk:dolu "KOSK-DUVAR" son (- d) (+ (car b) 100.0) 0.0)
    (kk:kapi (+ (car b) 100.0) (- (cadr b) 100.0))
    (setq son (- (cadr b) 100.0)))
  (kk:dolu "KOSK-DUVAR" son (- d) (+ L d) 0.0)
  (kk:rect "KOSK-DUVAR" (- d) (- d) (+ L d) (+ kk:W d))
  ;; ara bolmeler
  (foreach b (cdr bolum)
    (kk:dolu "KOSK-DUVAR" (- (car b) 25.0) 0.0 (+ (car b) 25.0) kk:W)))

(defun kk:hucre-plan (h x / g d y0 yb m)
  (setq g (nth 4 h) d (nth 5 h) y0 (- kk:W d) m (+ x (/ g 2.0)))
  (kk:rect "KOSK-HUCRE" x y0 (+ x g) kk:W)
  (kk:rect "KOSK-HUCRE" (+ x 40) y0 (- (+ x g) 40) (+ y0 60))       ; on kapak
  (kk:rect "KOSK-HUCRE" (- m 60) (- y0 40) (+ m 60) y0)             ; kumanda kolu
  (foreach yb (list (- kk:W 150) (- kk:W 300) (- kk:W 450))         ; bara R S T
    (kk:line "KOSK-BARA" x yb (+ x g) yb))
  (foreach k '(-0.25 0.0 0.25)                                      ; kablo girisleri
    (kk:circle "KOSK-KABLO" (+ m (* k g)) (+ y0 250) 45.0))
  (kk:text m (- kk:W (* d 0.45)) 100.0 (nth 1 h))
  (kk:text m (- kk:W (* d 0.57)) 70.0 (nth 0 h))
  (kk:text m (- kk:W (* d 0.67)) 60.0 (nth 2 h))
  (if (< y0 kk:koridor)
    (kk:uyar (strcat (nth 1 h) " onu koridor yetersiz: " (kk:fmt y0) " mm"))))

(defun kk:trafo-plan (x1 x2 / cx cy g d i x)
  (setq cx (/ (+ x1 x2) 2.0) cy (/ kk:W 2.0) g (nth 2 kk:trafo) d (nth 3 kk:trafo))
  (if (> d (- kk:W 400.0)) (kk:uyar "Trafo yan boslugu 200 mm altinda"))
  (kk:rect "KOSK-TRAFO" (- cx (* g 0.4)) (- cy (* d 0.32)) (+ cx (* g 0.4)) (+ cy (* d 0.32)))
  (kk:drect "KOSK-TRAFO" (- cx (/ g 2.0)) (- cy (/ d 2.0)) (+ cx (/ g 2.0)) (+ cy (/ d 2.0)))
  (setq i 0)
  (while (< i 9)                                                    ; radyator dilimleri
    (setq x (+ (- cx (* g 0.36)) (* i g 0.09)))
    (kk:line "KOSK-TRAFO" x (+ cy (* d 0.32)) x (+ cy (/ d 2.0)))
    (kk:line "KOSK-TRAFO" x (- cy (* d 0.32)) x (- cy (/ d 2.0)))
    (setq i (1+ i)))
  (foreach k '(-0.2 0.0 0.2)
    (kk:circle "KOSK-TRAFO" (+ cx (* k g)) (+ cy (* d 0.18)) 55.0))
  (foreach k '(-0.24 -0.08 0.08 0.24)
    (kk:circle "KOSK-TRAFO" (+ cx (* k g)) (- cy (* d 0.18)) 35.0))
  (kk:text cx (+ cy 50) 100.0 (car kk:trafo))
  (kk:text cx (- cy 80) 80.0 (strcat (kk:fmt (nth 1 kk:trafo)) " kVA")))

(defun kk:plan (L / x og tr bolum xk i g d yk)
  (setq og (kk:og-boy) tr (kk:tr-boy))
  (setq bolum (if (kk:trafolu)
                (list (list 0.0 og) (list og (+ og tr)) (list (+ og tr) L))
                (list (list 0.0 L))))
  (kk:duvarlar L bolum)
  (setq x 200.0 yk kk:W)
  (foreach h kk:hucreler
    (kk:hucre-plan h x)
    (setq yk (min yk (- kk:W (nth 5 h))) x (+ x (nth 4 h))))
  ;; kablo kanali: hucre onu
  (kk:drect "KOSK-KANAL" 100.0 (- yk 450) (if (kk:trafolu) (+ og 300) x) (- yk 50))
  (kk:text (/ og 2.0) (- yk 250) 70.0 "OG KABLO KANALI 400x600")
  (if (kk:trafolu)
    (progn
      (kk:trafo-plan og (+ og tr))
      (setq xk (+ og tr 200.0) g (nth 1 kk:ag) d (nth 2 kk:ag))
      (kk:rect "KOSK-AG" xk (- kk:W d) (+ xk g) kk:W)
      (kk:rect "KOSK-AG" (+ xk 40) (- kk:W d) (- (+ xk g) 40) (+ (- kk:W d) 50))
      (setq i 1)
      (while (< i 4)
        (kk:line "KOSK-AG" (+ xk (* i (/ g 4.0))) (- kk:W d) (+ xk (* i (/ g 4.0))) kk:W)
        (setq i (1+ i)))
      (kk:text (+ xk (/ g 2.0)) (- kk:W (/ d 2.0)) 90.0 (car kk:ag))
      (kk:drect "KOSK-KANAL" (- (+ og tr) 300) (- kk:W d 450) (+ xk g) (- kk:W d 50))
      (kk:text (+ xk (/ g 2.0)) (- kk:W d 250) 70.0 "AG KABLO KANALI 400x600")
      (if (< (- kk:W d) kk:koridor) (kk:uyar "AG pano onu koridor yetersiz"))
      (kk:panjur-plan (+ og (* tr 0.2)) (+ og (* tr 0.8)) kk:W (+ kk:W kk:duvar))))
  (kk:olcuy 0.0 L (- -350.0 kk:duvar (/ (apply (quote max) (mapcar (quote (lambda (b) (- (cadr b) (car b) 200.0))) bolum)) 2.0)))
  (kk:olcud 0.0 kk:W -600.0)
  (kk:text (/ L 2.0) (+ kk:W kk:duvar 350.0) 170.0 (strcat kk:proje " - YERLESIM PLANI")))

;; =============== on gorunus ===============
(defun kk:ikaz (x y)
  (kk:line "KOSK-KAPI" (- x 130) y (+ x 130) y)
  (kk:line "KOSK-KAPI" (+ x 130) y x (+ y 220))
  (kk:line "KOSK-KAPI" x (+ y 220) (- x 130) y)
  (kk:line "KOSK-KAPI" (+ x 20) (+ y 160) (- x 30) (+ y 80))
  (kk:line "KOSK-KAPI" (- x 30) (+ y 80) (+ x 30) (+ y 90))
  (kk:line "KOSK-KAPI" (+ x 30) (+ y 90) (- x 10) (+ y 25))
  (kk:text x (- y 80) 60.0 "OLUM TEHLIKESI"))

(defun kk:kapi-gor (x1 x2 y1 y2 / m y)
  (setq m (/ (+ x1 x2) 2.0))
  (kk:rect "KOSK-KAPI" x1 y1 x2 y2)
  (kk:line "KOSK-KAPI" m y1 m y2)
  (foreach p (list (list x1 m) (list m x2))
    (foreach taban (list (+ y1 150) (- y2 550))                     ; panjurlar
      (kk:rect "KOSK-KAPI" (+ (car p) 100) taban (- (cadr p) 100) (+ taban 400))
      (setq y (+ taban 80))
      (while (< y (+ taban 400))
        (kk:line "KOSK-KAPI" (+ (car p) 100) y (- (cadr p) 100) y)
        (setq y (+ y 80)))))
  (kk:circle "KOSK-KAPI" (- m 60) (+ y1 950) 30.0)
  (kk:circle "KOSK-KAPI" (+ m 60) (+ y1 950) 30.0)
  (kk:ikaz (+ x1 (/ (- m x1) 2.0)) (+ y1 1250)))

(defun kk:gorunus (L y0 / d og tr ust)
  (setq d kk:duvar og (kk:og-boy) tr (kk:tr-boy) ust (+ y0 kk:H))
  (kk:line "KOSK-DUVAR" (- -600 d) y0 (+ L d 600) y0)                       ; zemin
  (kk:rect "KOSK-DUVAR" (- -50 d) y0 (+ L d 50) (+ y0 250))                 ; kaide
  (kk:rect "KOSK-DUVAR" (- d) (+ y0 250) (+ L d) ust)                       ; govde
  (kk:rect "KOSK-DUVAR" (- -150 d) ust (+ L d 150) (+ ust 120))             ; cati
  (kk:line "KOSK-DUVAR" (- -150 d) (+ ust 120) (/ L 2.0) (+ ust 300))
  (kk:line "KOSK-DUVAR" (/ L 2.0) (+ ust 300) (+ L d 150) (+ ust 120))
  (if (kk:trafolu)
    (progn
      (kk:kapi-gor 100.0 (- og 100) (+ y0 280) (- ust 150))
      (kk:kapi-gor (+ og 100) (+ og tr -100) (+ y0 280) (- ust 150))
      (kk:kapi-gor (+ og tr 100) (- L 100) (+ y0 280) (- ust 150)))
    (kk:kapi-gor 100.0 (- L 100) (+ y0 280) (- ust 150)))
  (kk:olcuy (- d) (+ L d) (- y0 200))
  (kk:olcud y0 (+ ust 120) (- -450 d))
  (kk:text (/ L 2.0) (+ ust 550) 170.0 "ON GORUNUS"))

;; =============== kesit A-A (OG bolumu) ===============
(defun kk:kesit (x0 y0 / d h der xa ust zem)
  (setq d kk:duvar der (nth 5 (car kk:hucreler))
        zem y0 ust (+ y0 kk:H) xa (+ x0 (- kk:W der)) h 2250.0)
  (kk:dolu "KOSK-DUVAR" (- x0 d) (- zem 800) x0 ust)                        ; on duvar
  (kk:dolu "KOSK-DUVAR" (+ x0 kk:W) (- zem 800) (+ x0 kk:W d) ust)          ; arka duvar
  (kk:dolu "KOSK-DUVAR" (- x0 d) (- zem 900) (+ x0 kk:W d) (- zem 800))     ; bodrum tabani
  (kk:dolu "KOSK-DUVAR" (- x0 d 150) ust (+ x0 kk:W d 150) (+ ust 120))     ; cati
  (kk:line "KOSK-DUVAR" x0 zem (- xa 450) zem)
  (kk:line "KOSK-DUVAR" (- xa 50) zem (+ x0 kk:W) zem)
  (kk:drect "KOSK-KANAL" (- xa 450) (- zem 600) (- xa 50) zem)
  (kk:text (- xa 250) (- zem 700) 60.0 "KABLO KANALI")
  (kk:rect "KOSK-HUCRE" xa zem (+ x0 kk:W) (+ zem h))
  (kk:line "KOSK-HUCRE" xa (+ zem 1750) (+ x0 kk:W) (+ zem 1750))           ; bara bolmesi
  (kk:line "KOSK-HUCRE" xa (+ zem 850) (+ x0 kk:W) (+ zem 850))             ; kablo bolmesi
  (foreach k '(150 300 450)
    (kk:circle "KOSK-BARA" (- (+ x0 kk:W) k) (+ zem 2000) 30.0))
  (kk:line "KOSK-BARA" (- (+ x0 kk:W) 450) (+ zem 1970) (- (+ x0 kk:W) 450) (+ zem 1500))
  (kk:circle "KOSK-BARA" (- (+ x0 kk:W) 450) (+ zem 1470) 30.0)
  (kk:line "KOSK-BARA" (- (+ x0 kk:W) 450) (+ zem 1440) (- (+ x0 kk:W) 600) (+ zem 1150))
  (kk:circle "KOSK-BARA" (- (+ x0 kk:W) 600) (+ zem 1120) 30.0)
  (kk:line "KOSK-KABLO" (- (+ x0 kk:W) 600) (+ zem 1090) (- xa -250) (+ zem 400))
  (kk:line "KOSK-KABLO" (+ xa 250) (+ zem 400) (+ xa 250) (- zem 300))
  (kk:line "KOSK-KABLO" (+ xa 250) (- zem 300) (- xa 250) (- zem 500))
  (kk:text (+ xa (/ der 2.0)) (+ zem 1850) 60.0 (strcat (kk:um) " kV BARA"))
  (kk:olcuy x0 (+ x0 kk:W) (- zem 1100))
  (kk:olcud zem ust (- x0 d 250))
  (kk:text (+ x0 (/ kk:W 2.0)) (+ ust 550) 170.0 "KESIT A-A"))

;; =============== hucre on gorunusu ===============
(defun kk:hucre-gor (h x y / g m tip cih)
  (setq g (nth 4 h) m (+ x (/ g 2.0)) tip (nth 0 h) cih (nth 2 h))
  (kk:rect "KOSK-HUCRE" x y (+ x g) (+ y 2250))
  (kk:rect "KOSK-HUCRE" x y (+ x g) (+ y 100))                        ; baza
  (kk:rect "KOSK-HUCRE" (+ x 30) (+ y 1900) (- (+ x g) 30) (+ y 2220)) ; bara bolmesi
  (kk:text m (+ y 2060) 60.0 (strcat (kk:um) " kV BARA"))
  (kk:rect "KOSK-HUCRE" (+ x 30) (+ y 950) (- (+ x g) 30) (+ y 1870))  ; kumanda paneli
  (kk:rect "KOSK-HUCRE" (+ x 30) (+ y 130) (- (+ x g) 30) (+ y 920))   ; kablo kapagi
  (kk:text m (+ y 1800) 90.0 (nth 1 h))
  (kk:text m (+ y 1680) 55.0 tip)
  ;; mimik diyagram
  (kk:line "KOSK-BARA" (+ x 80) (+ y 1600) (- (+ x g) 80) (+ y 1600))
  (kk:line "KOSK-BARA" m (+ y 1600) m (+ y 1500))
  (kk:line "KOSK-BARA" m (+ y 1500) (- m 70) (+ y 1390))
  (kk:line "KOSK-BARA" m (+ y 1370) m (+ y 1100))
  (if (= cih "KES") (kk:rect "KOSK-BARA" (- m 40) (+ y 1230) (+ m 40) (+ y 1310)))
  (if (= cih "SYA") (kk:rect "KOSK-BARA" (- m 25) (+ y 1200) (+ m 25) (+ y 1330)))
  (foreach k '(-60 0 60) (kk:circle "KOSK-KAPI" (+ m k) (+ y 1040) 18.0))  ; gerilim lambalari
  (kk:circle "KOSK-KAPI" (+ x (* g 0.8)) (+ y 1350) 45.0)                  ; kol yuvasi
  (if (= cih "KES")
    (progn (kk:rect "KOSK-KAPI" (+ x 70) (+ y 1150) (+ x 230) (+ y 1350))
           (kk:text (+ x 150) (+ y 1250) 45.0 "ROLE")))
  (kk:rect "KOSK-KAPI" (- m 130) (+ y 450) (+ m 130) (+ y 700))            ; gozetleme cami
  (kk:line "KOSK-KAPI" (- m 80) (+ y 300) (+ m 80) (+ y 300))              ; tutamak
  (kk:olcuy x (+ x g) (- y 180)))

;; =============== topraklama ===============
(defun kk:kazik (x y)
  (kk:circle "KOSK-TOPRAK" x y 90.0)
  (kk:line "KOSK-TOPRAK" (- x 90) y (+ x 90) y)
  (kk:line "KOSK-TOPRAK" x (- y 90) x (+ y 90)))

(defun kk:topraklama (x0 L / a b c e x y i)
  (setq a (- x0 1000.0) b (+ x0 L 1000.0) c -1000.0 e (+ kk:W 1000.0))
  (kk:rect "KOSK-DUVAR" x0 0.0 (+ x0 L) kk:W)
  (kk:rect "KOSK-TOPRAK" a c b e)                                    ; cevre seridi
  (foreach p (list (list a c) (list b c) (list b e) (list a e)) (kk:kazik (car p) (cadr p)))
  (kk:rect "KOSK-TOPRAK" (+ x0 80) 80.0 (- (+ x0 L) 80) (- kk:W 80))  ; ic es potansiyel bara
  (foreach p (list (list x0 a) (list (+ x0 L) b))
    (kk:line "KOSK-TOPRAK" (car p) (/ kk:W 2.0) (cadr p) (/ kk:W 2.0)))
  (setq x (+ x0 (kk:ilk-x)))
  (foreach h kk:hucreler
    (setq i (+ x (/ (nth 4 h) 2.0)) x (+ x (nth 4 h)))
    (kk:line "KOSK-TOPRAK" i (- kk:W 80) i (- kk:W 400))
    (kk:circle "KOSK-TOPRAK" i (- kk:W 400) 40.0)
    (kk:text i (- kk:W 550) 70.0 (nth 1 h)))
  (if (kk:trafolu)
    (progn
      (setq x (+ x0 (kk:og-boy) (/ (kk:tr-boy) 2.0)))
      (kk:line "KOSK-TOPRAK" x 80.0 x 700.0)
      (kk:text x 800.0 80.0 "TRAFO GOVDE")
      (kk:dline "KOSK-TOPRAK" (+ x 200) (/ kk:W 2.0) (+ x 200) (+ e 900))
      (kk:kazik (+ x 200) (+ e 900))
      (kk:yazi (+ x 350) (+ e 900) 80.0 "ISLETME (NOTR) TOPRAKLAMASI - ayri elektrot" 0)
      (setq x (+ x0 (kk:ag-x L)))
      (kk:line "KOSK-TOPRAK" x (- kk:W 80) x (- kk:W 350))
      (kk:text x (- kk:W 450) 70.0 "AG PANO PE")))
  (setq y -1350.0)
  (foreach s '("Cevre: 30x3,5 mm galvanizli serit, derinlik min. 0,5 m"
               "Kosede topraklama kazigi; ic bara: 30x3 mm Cu"
               "Kapi, panjur, hasir celik ve metal kisimlar baraya baglanacak"
               "Kesitler ve gecis direnci hesap ve olcumle dogrulanacak")
    (kk:yazi a y 90.0 s 0)
    (setq y (- y 160.0)))
  ;; kazik detayi
  (setq x (+ b 1200.0))
  (kk:line "KOSK-DUVAR" (- x 500) 1800.0 (+ x 500) 1800.0)
  (kk:rect "KOSK-DUVAR" (- x 200) 1500.0 (+ x 200) 1800.0)
  (kk:rect "KOSK-TOPRAK" (- x 20) 0.0 (+ x 20) 1650.0)
  (kk:line "KOSK-TOPRAK" (- x 500) 1600.0 x 1600.0)
  (kk:circle "KOSK-TOPRAK" x 1600.0 50.0)
  (kk:yazi (+ x 250) 1730.0 70.0 "Muayene rogari" 0)
  (kk:yazi (+ x 100) 1450.0 60.0 "Klemens" 0)
  (kk:yazi (+ x 100) 700.0 70.0 "Kazik, L=1,5 m" 0)
  (kk:text x 2100.0 120.0 "KAZIK DETAYI")
  (kk:text (+ x0 (/ L 2.0)) (+ e 1350.0) 170.0 "TOPRAKLAMA PLANI"))

;; =============== tek hat semasi ===============
(defun kk:sl (x1 y1 x2 y2) (kk:line "KOSK-SEMA" x1 y1 x2 y2))
(defun kk:sc (x y r) (kk:circle "KOSK-SEMA" x y r))

(defun kk:toprak (x y)
  (kk:sl x y (+ x 180) y)
  (kk:sl (+ x 180) y (+ x 180) (- y 80))
  (kk:sl (+ x 110) (- y 80) (+ x 250) (- y 80))
  (kk:sl (+ x 135) (- y 110) (+ x 225) (- y 110))
  (kk:sl (+ x 160) (- y 140) (+ x 200) (- y 140)))

;; anahtar elemanlari 300 birim yuksek, y ust uc
(defun kk:anahtar (x y tip)
  (kk:sl x (- y 300) (- x 130) (- y 80))
  (cond
    ((= tip "KES")
     (kk:sl (- x 40) (- y 100) (+ x 40) (- y 20))
     (kk:sl (- x 40) (- y 20) (+ x 40) (- y 100)))
    (T (kk:sl (- x 60) (- y 60) (+ x 60) (- y 60))
       (if (= tip "YA") (kk:sc x (- y 85) 25.0)))))

;; hucre ici: x, y=ust nokta; alt ucun y degerini dondurur
(defun kk:hucre-sema (h x y / tip cih at gt)
  (setq tip (nth 0 h) cih (nth 2 h) at (nth 6 h) gt (nth 7 h))
  (kk:sl x y x (- y 150))
  (setq y (- y 150))
  (if (= cih "KES")
    (progn (kk:anahtar x y "AYR") (kk:sl x (- y 300) x (- y 400))
           (kk:anahtar x (- y 400) "KES") (setq y (- y 700)))
    (progn (kk:anahtar x y (if (= cih "AYR") "AYR" "YA")) (setq y (- y 300))))
  (kk:yazi (+ x 120) (+ y 150) 60.0 (strcat cih " " (kk:fmt (nth 3 h)) "A") 0)
  (kk:sl x y x (- y 150))
  (setq y (- y 150))
  (if (= cih "SYA")
    (progn (kk:rect "KOSK-SEMA" (- x 40) (- y 200) (+ x 40) y)
           (kk:sl x y x (- y 250)) (setq y (- y 250))))
  (if (/= at "-")
    (progn (kk:sl x y x (- y 250))
           (kk:sc x (- y 125) 70.0)
           (kk:yazi (+ x 110) (- y 100) 60.0 "AT" 0)
           (kk:yazi (+ x 110) (- y 190) 50.0 at 0)
           (if (= cih "KES")
             (progn (kk:sl (- x 70) (- y 125) (- x 250) (- y 125))
                    (kk:rect "KOSK-SEMA" (- x 450) (- y 200) (- x 250) (- y 50))
                    (kk:text (- x 350) (- y 125) 50.0 "50/51")))
           (setq y (- y 250))))
  (if (/= gt "-")
    (progn (kk:sl x y x (- y 100))
           (kk:sl x (- y 100) (- x 300) (- y 100))
           (kk:sl (- x 300) (- y 100) (- x 300) (- y 150))
           (kk:rect "KOSK-SEMA" (- x 330) (- y 270) (- x 270) (- y 150))
           (kk:sl (- x 300) (- y 150) (- x 300) (- y 320))
           (kk:sc (- x 300) (- y 390) 70.0)
           (kk:sc (- x 300) (- y 480) 70.0)
           (kk:text (- x 300) (- y 620) 60.0 (strcat "GT " gt))
           (setq y (- y 100))))
  (kk:sl x y x (- y 100))
  (setq y (- y 100))
  (if (not (member tip '("OLCU" "GERILIM" "KUPLAJ")))
    (progn (kk:anahtar-toprak x y) (kk:sl x y x (- y 250)) (setq y (- y 250))))
  y)

;; topraklama ayiricisi
(defun kk:anahtar-toprak (x y)
  (kk:sl x (- y 100) (+ x 130) (- y 30))
  (kk:toprak (+ x 150) (- y 100)))

(defun kk:kablo-ucu (x y)
  (kk:sl x y x (- y 150))
  (kk:sl (- x 60) (- y 150) (+ x 60) (- y 150))
  (kk:sl (- x 60) (- y 150) x (- y 260))
  (kk:sl (+ x 60) (- y 150) x (- y 260))
  (kk:sl x (- y 260) x (- y 350)))

(defun kk:sema (ust / ara n i x bx alt h tip trx son I1 I2 ana y x0 x1 adet)
  (setq ara 1400.0 n (length kk:hucreler) i 0 bx -500.0)
  (kk:text (/ (* ara (1- n)) 2.0) (+ ust 650) 170.0 (strcat kk:proje " - TEK HAT SEMASI"))
  (kk:yazi -500.0 (+ ust 300) 90.0 (strcat (kk:fmt kk:U1) " kV BARA (" (kk:um) " kV sinifi)") 0)
  (foreach h kk:hucreler
    (setq x (* ara i) tip (nth 0 h))
    (kk:text x (+ ust 80) 70.0 (strcat (nth 1 h) " " tip))
    (if (and (member tip '("OLCU" "KUPLAJ")) (> i 0) (< i (1- n)))
      (progn                                   ; bara bolunur, akim hucreden gecer
        (kk:sl bx ust (- x 500) ust)
        (kk:sl (- x 500) ust (- x 500) (- ust 100))
        (kk:sl (- x 500) (- ust 100) x (- ust 100))
        (setq alt (kk:hucre-sema h x (- ust 100)))
        (kk:sl x alt (+ x 500) alt)
        (kk:sl (+ x 500) alt (+ x 500) ust)
        (setq bx (+ x 500)))
      (progn
        (setq alt (kk:hucre-sema h x ust))
        (cond
          ((= tip "TRAFO") (setq trx x son alt))
          ((member tip '("GIRIS" "CIKIS"))
           (kk:kablo-ucu x alt)
           (kk:text x (- alt 450) 70.0 tip)))))
    (setq i (1+ i)))
  (kk:sl bx ust (+ (* ara (1- n)) 500) ust)
  (if trx
    (progn
      (setq I1 (/ (nth 1 kk:trafo) (* (sqrt 3.0) kk:U1))
            I2 (/ (nth 1 kk:trafo) (* (sqrt 3.0) kk:U2))
            ana (kk:std I2)
            y (- ust 3400))
      (kk:sl trx son trx y)
      (kk:sc trx (- y 200) 200.0)
      (kk:sc trx (- y 450) 200.0)
      (kk:yazi (+ trx 300) (- y 200) 80.0
               (strcat (car kk:trafo) " " (kk:fmt (nth 1 kk:trafo)) " kVA Dyn11") 0)
      (kk:yazi (+ trx 300) (- y 350) 70.0 (strcat (kk:fmt kk:U1) "/" (kk:fmt kk:U2) " kV") 0)
      (kk:yazi (+ trx 300) (- y 500) 70.0 (strcat "In=" (kk:fmt I1) " / " (kk:fmt I2) " A") 0)
      (setq y (- y 650))
      (kk:sl trx y trx (- y 200))
      (kk:anahtar trx (- y 200) "KES")
      (kk:yazi (+ trx 150) (- y 350) 70.0 (strcat "ANA SALTER " (itoa ana) " A") 0)
      (kk:sl trx (- y 500) trx (- y 950))
      (kk:sc trx (- y 700) 70.0)
      (kk:yazi (+ trx 150) (- y 700) 60.0 (strcat "AT " (itoa ana) "/5 + SAYAC") 0)
      (setq y (- y 950)
            adet (1+ (length kk:cikislar))
            x0 (- trx (* 350.0 (1- adet)))
            x1 (+ x0 (* 700.0 (1- adet))))
      (kk:sl (- x0 300) y (+ x1 300) y)
      (kk:yazi (+ x1 400) y 80.0 (strcat (kk:fmt kk:U2) " kV AG BARA") 0)
      (setq x x0)
      (foreach c kk:cikislar
        (kk:sl x y x (- y 200))
        (kk:anahtar x (- y 200) "KES")
        (kk:kablo-ucu x (- y 500))
        (kk:text x (- y 950) 80.0 (car c))
        (kk:text x (- y 1080) 70.0 (strcat (kk:fmt (cadr c)) " A"))
        (kk:text x (- y 1200) 60.0 (caddr c))
        (setq x (+ x 700.0)))
      ;; kompanzasyon
      (kk:sl x y x (- y 200))
      (kk:anahtar x (- y 200) "YA")
      (kk:sl x (- y 500) x (- y 650))
      (kk:sl (- x 100) (- y 650) (+ x 100) (- y 650))
      (kk:sl (- x 100) (- y 710) (+ x 100) (- y 710))
      (kk:text x (- y 950) 70.0 "KOMPANZASYON"))))

;; =============== prefabrik kosk ===============
;; kk:pre = (a b c) : OG, trafo, AG bolum boylari
(defun kk:prefab (no / t1)
  (kk:sifirla)
  (setq t1 (nth (1- no) '((1750.0 1700.0 600.0) (2850.0 1700.0 600.0) (3400.0 1700.0 600.0)
                          (3890.0 1700.0 600.0) (4900.0 1700.0 600.0)))
        kk:pre t1
        kk:L (+ (apply '+ t1) 80.0) kk:W 2280.0 kk:H 2510.0 kk:duvar 110.0
        kk:proje (strcat "PREFABRIK KOSK " (kk:fmt (+ kk:L 220.0)) "x2500x3530")
        kk:ag (list "AG PANO" 1800.0 400.0))
  (setq kk:hucreler
    (cond
      ((= no 1) (list (list "GIRIS" "H01" "YA" 630.0 500.0 950.0 "-" "-")
                      (list "CIKIS" "H02" "YA" 630.0 500.0 950.0 "-" "-")
                      (list "TRAFO" "H03" "SYA" 25.0 500.0 950.0 "-" "-")))
      (T (list (list "GIRIS" "H01" "YA" 630.0 750.0 950.0 "-" "-")
               (list "CIKIS" "H02" "YA" 630.0 750.0 950.0 "-" "-")))))
  (if (> no 1)
    (progn
      (if (= no 5)
        (setq kk:hucreler (append kk:hucreler
               (list (list "CIKIS" "H03" "YA" 630.0 750.0 950.0 "-" "-")))))
      (if (> no 2)
        (setq kk:hucreler (append kk:hucreler
               (list (list "OLCU" (if (= no 5) "H04" "H03") "AYR" 630.0 750.0 950.0 "20/5-5" "34.5/0.1")))))
      (setq kk:hucreler (append kk:hucreler
             (list (list "TRAFO" (cond ((= no 5) "H05") ((> no 2) "H04") (T "H03"))
                         "KES" 630.0 1000.0 950.0 "30/5-5" "-"))))))
  (setq kk:trafo (if (= no 1) (list "TR1" 630.0 1500.0 950.0) (list "TR1" 1000.0 1800.0 1100.0)))
  (kk:cikis-yap (if (= no 1) 4 6) (if (= no 1) 250.0 400.0)))

(defun kk:pre-trafo (x1 x2 / cx cy g d)
  (setq cx (/ (+ x1 x2) 2.0) cy (/ kk:W 2.0)
        g (nth 3 kk:trafo) d (nth 2 kk:trafo))       ; 90 derece dondurulmus
  (if (> g (- x2 x1 200.0)) (kk:uyar "Trafo eni trafo bolumune sigmiyor"))
  (if (> d (- kk:W 150.0)) (kk:uyar "Trafo boyu ic genislige sigmiyor"))
  (kk:drect "KOSK-TRAFO" (- cx (/ g 2.0)) (- cy (/ d 2.0)) (+ cx (/ g 2.0)) (+ cy (/ d 2.0)))
  (kk:rect "KOSK-TRAFO" (- cx (* g 0.32)) (- cy (* d 0.4)) (+ cx (* g 0.32)) (+ cy (* d 0.4)))
  (foreach k '(-0.3 -0.2 -0.1 0.0 0.1 0.2 0.3)
    (kk:line "KOSK-TRAFO" (+ cx (* g 0.32)) (+ cy (* k d)) (+ cx (/ g 2.0)) (+ cy (* k d)))
    (kk:line "KOSK-TRAFO" (- cx (* g 0.32)) (+ cy (* k d)) (- cx (/ g 2.0)) (+ cy (* k d))))
  (foreach k '(-0.2 0.0 0.2)
    (kk:circle "KOSK-TRAFO" (+ cx (* g 0.16)) (+ cy (* k d)) 55.0))
  (kk:text cx (+ cy (* d 0.3)) 100.0 (car kk:trafo))
  (kk:text cx (- cy (* d 0.3)) 80.0 (strcat (kk:fmt (nth 1 kk:trafo)) " kVA")))

;; sag yan duvarda AG kapisi (disa acilir)
(defun kk:yan-kapi (x y1 y2 / r)
  (setq r (/ (- y2 y1) 2.0))
  (kk:line "KOSK-KAPI" x y1 (+ x r) y1)
  (kk:arc "KOSK-KAPI" x y1 r 0.0 (* 0.5 pi))
  (kk:line "KOSK-KAPI" x y2 (+ x r) y2)
  (kk:arc "KOSK-KAPI" x y2 r (* 1.5 pi) 0.0))

(defun kk:pre-plan (L / d a b x yk ag g der r)
  (setq d kk:duvar a (car kk:pre) b (cadr kk:pre))
  ;; duvarlar
  (kk:dolu "KOSK-DUVAR" (- d) kk:W (+ L d) (+ kk:W d))
  (kk:dolu "KOSK-DUVAR" (- d) 0.0 0.0 kk:W)
  (kk:dolu "KOSK-DUVAR" (- d) (- d) 80.0 0.0)
  (kk:dolu "KOSK-DUVAR" (- a 60.0) (- d) (+ a 100.0) 0.0)
  (kk:dolu "KOSK-DUVAR" (+ a b -20.0) (- d) (+ L d) 0.0)
  (kk:dolu "KOSK-DUVAR" L 0.0 (+ L d) 100.0)
  (kk:dolu "KOSK-DUVAR" L (- kk:W 100.0) (+ L d) kk:W)
  (kk:rect "KOSK-DUVAR" (- d) (- d) (+ L d) (+ kk:W d))
  (kk:dolu "KOSK-DUVAR" a 0.0 (+ a 40.0) kk:W)
  (kk:dolu "KOSK-DUVAR" (+ a b 40.0) 0.0 (+ a b 80.0) kk:W)
  (kk:kapi 80.0 (- a 60.0))
  (kk:kapi (+ a 100.0) (+ a b -20.0))
  (kk:yan-kapi (+ L d) 100.0 (- kk:W 100.0))
  ;; OG hucreleri
  (if (> (kk:hucre-top) a)
    (kk:uyar (strcat "Hucreler OG bolumune sigmiyor: " (kk:fmt (kk:hucre-top)) " / " (kk:fmt a))))
  (setq x (kk:ilk-x) yk kk:W)
  (foreach h kk:hucreler
    (kk:hucre-plan h x)
    (setq yk (min yk (- kk:W (nth 5 h))) x (+ x (nth 4 h))))
  (kk:drect "KOSK-KANAL" 50.0 (- yk 450) (+ a 340.0) (- yk 50))
  (kk:text (/ a 2.0) (- yk 250) 70.0 "OG KABLO KANALI")
  (if (kk:trafolu)
    (progn
      (kk:pre-trafo (+ a 40.0) (+ a b 40.0))
      (setq g (nth 1 kk:ag) der (nth 2 kk:ag)
            x (- (kk:ag-x L) (/ der 2.0)) ag (/ (- kk:W g) 2.0))
      (if (or (> der (caddr kk:pre)) (> g (- kk:W 100.0)))
        (kk:uyar "AG pano AG bolumune sigmiyor"))
      (kk:rect "KOSK-AG" x ag (+ x der) (+ ag g))
      (foreach k '(0.25 0.5 0.75)
        (kk:line "KOSK-AG" x (+ ag (* k g)) (+ x der) (+ ag (* k g))))
      (kk:text (+ x (/ der 2.0)) (+ ag (* g 0.62)) 80.0 "AG PANO")))
  ;; arka duvarda trafo havalandirmasi
  (kk:panjur-plan (+ a 300.0) (+ a b -220.0) kk:W (+ kk:W d))
  ;; olculer (kapi yaylari ile cakismamasi icin planin ustunde)
  (setq r (+ kk:W d))
  (kk:olcuy 0.0 a (+ r 250.0))
  (kk:olcuy (+ a 40.0) (+ a b 40.0) (+ r 250.0))
  (kk:olcuy (+ a b 80.0) L (+ r 250.0))
  (kk:olcuy 0.0 L (+ r 500.0))
  (kk:olcuy (- d) (+ L d) (+ r 750.0))
  (kk:olcud 0.0 kk:W -450.0)
  (kk:olcud (- d) (+ kk:W d) -750.0)
  (kk:text (/ a 2.0) 250.0 80.0 "a: OG")
  (kk:text (+ a 40.0 (/ b 2.0)) 250.0 80.0 "b: TRAFO")
  (kk:text (- L 300.0) 250.0 80.0 "c: AG")
  (kk:text (/ L 2.0) (+ r 1100.0) 170.0 (strcat kk:proje " - YERLESIM PLANI")))

;; govde dis hatti: zemin ustu H+120, gomulu 900, toplam 3530
(defun kk:pre-govde (x1 x2 y0 / ust)
  (setq ust (+ y0 kk:H))
  (kk:line "KOSK-DUVAR" (- x1 500) y0 (+ x2 500) y0)
  (kk:drect "KOSK-DUVAR" x1 (- y0 900) x2 y0)
  (kk:rect "KOSK-DUVAR" x1 y0 x2 ust)
  (kk:rect "KOSK-DUVAR" (- x1 60) ust (+ x2 60) (+ ust 120))
  (kk:olcud (- y0 900) (+ ust 120) (- x1 350)))

(defun kk:pre-gorunus (L y0 / d a b ust x)
  (setq d kk:duvar a (car kk:pre) b (cadr kk:pre) ust (+ y0 kk:H))
  (kk:pre-govde (- d) (+ L d) y0)
  (kk:kapi-gor 80.0 (- a 60) (+ y0 120) (- ust 120))
  (kk:kapi-gor (+ a 100) (+ a b -20) (+ y0 120) (- ust 120))
  (kk:olcuy (- d) (+ L d) (- y0 1100))
  (kk:text (/ L 2.0) (+ ust 450) 170.0 "ON GORUNUS")
  ;; AG tarafi yan gorunus
  (setq x (+ L 8500.0))
  (kk:pre-govde x (+ x 2500.0) y0)
  (kk:kapi-gor (+ x 210) (+ x 2290) (+ y0 120) (- ust 120))
  (kk:olcuy x (+ x 2500.0) (- y0 1100))
  (kk:text (+ x 1250.0) (+ ust 450) 170.0 "YAN GORUNUS (AG)"))

;; =============== cizim ===============
(defun kk:ciz (/ L x y)
  (setq kk:uyarilar nil
        L (if (and (not kk:pre) (> kk:L 0)) kk:L (kk:min-boy)))
  (if kk:pre (setq kk:L L))
  (if (< L (kk:min-boy))
    (kk:uyar (strcat "Uzunluk yetersiz, gereken: " (kk:fmt (kk:min-boy)) " mm")))
  (foreach l '(("KOSK-DUVAR" 8) ("KOSK-KAPI" 9) ("KOSK-HUCRE" 1) ("KOSK-TRAFO" 3)
               ("KOSK-AG" 5) ("KOSK-SEMA" 4) ("KOSK-YAZI" 7) ("KOSK-BARA" 30)
               ("KOSK-KANAL" 6) ("KOSK-KABLO" 2) ("KOSK-TOPRAK" 92) ("KOSK-OLCU" 2))
    (kk:layer (car l) (cadr l)))
  (kk:ltype)
  (if kk:pre (kk:pre-plan L) (kk:plan L))
  (kk:topraklama (+ L 4000.0) L)
  (if kk:pre (kk:pre-gorunus L -6000.0) (kk:gorunus L -6000.0))
  (kk:kesit (+ L 4000.0) -6000.0)
  (kk:text (/ (- (kk:og-boy) 400.0) 2.0) -7900.0 170.0 "HUCRE ON GORUNUSLERI")
  (setq x 0.0)
  (foreach h kk:hucreler
    (kk:hucre-gor h x -10500.0)
    (setq x (+ x (nth 4 h))))
  (kk:sema -12500.0)
  (setq y (+ kk:W kk:duvar (if kk:pre 1400.0 700.0)))
  (foreach u kk:uyarilar
    (prompt (strcat "\nUYARI: " u))
    (kk:text (/ L 2.0) y 100.0 (strcat "UYARI: " u))
    (setq y (+ y 170.0))))

;; =============== ana komut ===============
(defun c:KOSK (/ mod dosya ok p n nt kk:org kk:uyarilar)
  ;; veriler bilerek global: "Son" secenegi ile tekrar duzenlenir
  (setq mod (kk:ask-kw "Veri girisi" "Model Prefab Csv Elle Son" "PREFAB") ok T)
  (cond
    ((= mod "MODEL")
     (prompt "\n1) 400 kVA  2) 630 kVA  3) 1000 kVA  4) 1600 kVA")
     (prompt "\n5) 1000 kVA abone, olcu hucreli  6) Dagitim merkezi (trafosuz)")
     (kk:model (kk:ask-sira "Model no" 3 6)))
    ((= mod "PREFAB")
     (prompt "\nDis olcu:  1) 4350  2) 5450  3) 6000  4) 6490  5) 7500  (x2500x3530)")
     (kk:prefab (kk:ask-sira "Prefabrik tip" 2 5)))
    ((= mod "CSV")
     (if (setq dosya (getfiled "Kosk CSV dosyasi" "" "csv" 0))
       (setq ok (kk:csv dosya))
       (setq ok nil)))
    ((= mod "ELLE")
     (kk:sifirla)
     (setq kk:proje (kk:ask-str "Proje adi" kk:proje)
           kk:U1 (kk:ask-num "OG gerilimi (kV)" kk:U1)
           kk:U2 (kk:ask-num "AG gerilimi (kV)" kk:U2))
     (kk:cikis-yap 4 250.0))
    (T (if (not kk:hucreler) (progn (prompt "\nOnceki veri yok, M3 yuklendi.") (kk:model 3)))))
  (if ok
    (progn
      (kk:hucre-menu)
      (setq nt (length (vl-remove-if-not '(lambda (h) (= (car h) "TRAFO")) kk:hucreler)))
      (cond
        ((not kk:hucreler) (prompt "\nHATA: en az 1 hucre gerekli."))
        ((> nt 1) (prompt "\nHATA: en fazla 1 TRAFO hucresi destekleniyor."))
        (T
         (if (and (= nt 1) (= (kk:ask-kw "Trafo/AG pano degistirilsin mi" "Evet Hayir" "HAYIR") "EVET"))
           (kk:trafo-ag-sor))
         (if (not kk:pre)
           (progn
             (initget 4)
             (setq n (getreal (strcat "\nKosk ic uzunlugu (mm), 0=otomatik (en az " (kk:fmt (kk:min-boy))
                                      ") <" (kk:fmt kk:L) ">: ")))
             (if n (setq kk:L n))
             (setq kk:W (kk:ask-num "Kosk ic genisligi (mm)" kk:W)
                   kk:H (kk:ask-num "Kosk yuksekligi (mm)" kk:H)
                   kk:duvar (kk:ask-num "Duvar kalinligi (mm)" kk:duvar))))
         (if (setq p (getpoint "\nPlanin sol alt ic kosesi: "))
           (progn
             (setq kk:org (trans p 1 0))
             (kk:ciz)
             (prompt "\nCizim tamam. ZOOM E ile goruntuleyin."))))))) 
  (princ))

(prompt "\nKOSK.LSP v3 yuklendi. Komut: KOSK")
(princ)
