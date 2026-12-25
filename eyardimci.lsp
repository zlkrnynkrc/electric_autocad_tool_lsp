;;; eyardimci.lsp - metraj, kablo cinsi, sembol, numara, yuk ve kontrol komutlari
;;; ONCE ekablo.lsp yuklenmeli.
(vl-load-com)

;; imlec yanindaki secenek listesi acilmasin diye DYNMODE kapatilir
(defun ek:quiet (fn / dyn res)
  (setq dyn (getvar "DYNMODE"))
  (setvar "DYNMODE" 0)
  (setq res (vl-catch-all-apply fn nil))
  (setvar "DYNMODE" dyn)
  (if (and (vl-catch-all-error-p res)
           (not (wcmatch (strcase (vl-catch-all-error-message res)) "*CANCEL*,*QUIT*,*BREAK*,*EXIT*")))
    (princ (strcat "\nHata: " (vl-catch-all-error-message res))))
  (princ))

;; ================= ortak =================
(defun ek:ready ()
  (if (and ek:types ek:layer)
    (progn (ek:defaults) T)
    (progn (princ "\nOnce ekablo.lsp dosyasini yukleyin.") nil)))

;; bir cizim biriminin metre karsiligi (bir kez sorulur)
(defun ek:unit (/ k)
  (if (not ek:bf)
    (progn
      (initget "Mm Cm Metre")
      (setq k (getkword "\nCizim birimi [Mm/Cm/Metre] <Cm>: "))
      (setq ek:bf (cond ((= k "Mm") 0.001) ((= k "Metre") 1.0) (T 0.01)))))
  ek:bf)

(defun ek:laycode (lay / out)
  (foreach x ek:types
    (if (= (strcase lay) (strcat "EK-" (cadr x))) (setq out (car x))))
  out)

(defun ek:name (code) (cadr (assoc code ek:types)))

(defun ek:len (e) (vlax-curve-getDistAtParam e (vlax-curve-getEndParam e)))

(defun ek:sslist (ss / i out)
  (if ss
    (progn
      (setq i (sslength ss))
      (while (> i 0)
        (setq i (1- i) out (cons (ssname ss i) out)))))
  out)

;; secim yap; Enter = model uzayinin tamami
(defun ek:select (filter / ss)
  (princ "\nNesneleri secin <Enter = tum model>: ")
  (setq ss (ssget filter))
  (if (not ss) (setq ss (ssget "_X" (append filter '((410 . "Model"))))))
  (ek:sslist ss))

;; anahtara gore toplama
(defun ek:add (key val al / old)
  (if (setq old (assoc key al))
    (subst (cons key (+ (cdr old) val)) old al)
    (append al (list (cons key val)))))

(defun ek:num (v dec) (vl-string-subst "," "." (rtos v 2 dec)))

(defun ek:csv (suffix rows / file f)
  (setq file (strcat (getvar "DWGPREFIX")
                     (vl-filename-base (getvar "DWGNAME")) suffix ".csv"))
  (if (setq f (open file "w"))
    (progn
      (foreach r rows
        (write-line (apply 'strcat (mapcar '(lambda (c) (strcat c ";")) r)) f))
      (close f)
      (princ (strcat "\nCSV yazildi: " file)))
    (princ "\nCSV yazilamadi (dosya Excel'de acik olabilir).")))

(defun ek:plainlayer (name color)
  (if (not (tblsearch "LAYER" name))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 name) '(70 . 0)
                   (cons 62 color))))
  name)

(defun ek:text (p h str lay)
  (entmake (list '(0 . "TEXT") (cons 8 lay) (cons 10 p) (cons 40 h) (cons 1 str))))

;; satirlardan cizime tablo yazar; widths: harf yuksekligi cinsinden
(defun ek:table (p rows widths / y x w h)
  (setq h (* ek:yh 1.5) y (cadr p))
  (ek:plainlayer "EK-TABLO" 7)
  (foreach r rows
    (setq x (car p) w widths)
    (foreach c r
      (ek:text (list x y 0.0) h c "EK-TABLO")
      (setq x (+ x (* h (car w))) w (cdr w)))
    (setq y (- y (* h 1.8)))))

;; ================= metraj =================
(defun ek:emetraj (/ ents code total count blocks name fire pay rows p k brut sum)
  (if (ek:ready)
    (progn
      (ek:unit)
      (if (not ek:fire) (setq ek:fire 10.0))
      (if (not ek:pay) (setq ek:pay 0.0))
      (if (setq fire (getreal (strcat "\nFire yuzdesi <" (rtos ek:fire 2 1) ">: ")))
        (setq ek:fire fire))
      (if (setq pay (getreal (strcat "\nHat basina inis/cikis payi, metre <" (rtos ek:pay 2 2) ">: ")))
        (setq ek:pay pay))
      (foreach e (ek:select '((0 . "LWPOLYLINE,LINE,ARC,INSERT")))
        (cond
          ((= (cdr (assoc 0 (entget e))) "INSERT")
           (setq name (vla-get-effectivename (vlax-ename->vla-object e)))
           ;; xref'ler sayilmaz
           (if (= 0 (logand 4 (cdr (assoc 70 (tblsearch "BLOCK" (cdr (assoc 2 (entget e))))))))
             (setq blocks (ek:add name 1 blocks))))
          ((setq code (ek:laycode (cdr (assoc 8 (entget e)))))
           (setq total (ek:add code (* (ek:len e) ek:bf) total)
                 count (ek:add code 1 count)))))
      (setq rows (list (list "KABLO CINSI" "PARCA" "BOY (m)" "TOPLAM (m)"))
            sum 0.0)
      (foreach x total
        (setq k (cdr (assoc (car x) count))
              brut (* (+ (cdr x) (* k ek:pay)) (+ 1.0 (/ ek:fire 100.0)))
              sum (+ sum brut)
              rows (append rows (list (list (ek:name (car x)) (itoa k)
                                            (ek:num (cdr x) 2) (ek:num brut 2))))))
      (setq rows (append rows (list (list "GENEL TOPLAM" "" "" (ek:num sum 2)))))
      (if blocks
        (progn
          (setq rows (append rows (list (list "SEMBOL / BLOK" "ADET" "" ""))))
          (foreach x blocks
            (setq rows (append rows (list (list (car x) (itoa (cdr x)) "" "")))))))
      (foreach r rows
        (princ "\n")
        (foreach c r (princ (strcat c "    "))))
      (initget "Tablo Csv Ikisi Yok")
      (setq k (getkword "\nCikti [Tablo/Csv/Ikisi/Yok] <Yok>: "))
      (if (member k '("Csv" "Ikisi")) (ek:csv "-metraj" rows))
      (if (member k '("Tablo" "Ikisi"))
        (if (setq p (getpoint "\nTablonun sol ust noktasi: "))
          (ek:table (trans p 1 0) rows '(16 8 10 10))))))
  (princ))

;; ================= kablo cinsi =================
;; tiklanan kablonun cinsini ve boyunu soyler
(defun ek:ecins (/ sel e code)
  (if (ek:ready)
    (progn
      (ek:unit)
      (while (setq sel (entsel "\nKabloya tiklayin <bitir>: "))
        (setq e (car sel)
              code (ek:laycode (cdr (assoc 8 (entget e)))))
        (if code
          (princ (strcat "\n" (ek:name code) " (" code ")  boy: "
                         (ek:num (* (ek:len e) ek:bf) 2) " m"))
          (princ "\nBu nesne kablo katmaninda degil.")))))
  (princ))

;; secilen cizgileri istenen kablo cinsine cevirir
(defun ek:ecevir (/ ents code lay lt ed n)
  (if (ek:ready)
    (progn
      (princ "\nCevrilecek cizgi/kablolari secin: ")
      (if (setq ents (ek:sslist (ssget "_:L" '((0 . "LWPOLYLINE,LINE,ARC")))))
        (progn
          (setq code (ek:askcode "Q") lay (ek:layer code) lt (ek:ltype code) n 0)
          (foreach e ents
            (setq ed (entget e)
                  ed (vl-remove-if '(lambda (g) (member (car g) '(6 48 62))) ed)
                  ed (subst (cons 8 lay) (assoc 8 ed) ed))
            (entmod (append ed (list (cons 6 lt) (cons 62 (caddr (assoc code ek:types)))
                                     (cons 48 (ek:ltscale)))))
            (setq n (1+ n)))
          (princ (strcat "\n" (itoa n) " hat " (ek:name code) " yapildi."))))))
  (princ))

;; yalnizca istenen cinsi gosterir; "Tumu" hepsini geri acar
(defun ek:egoster (/ k name ed col)
  (if (ek:ready)
    (progn
      (ek:legend)
      (initget "Q L O A S H M T K E Y X D TUmu")
      (setq k (getkword "\nGosterilecek cins [Q/L/O/A/S/H/M/T/K/E/Y/X/D/TUmu] <TUmu>: "))
      (if (or (not k) (= k "TUmu")) (setq k nil))
      (if k (setvar "CLAYER" "0"))
      (foreach x ek:types
        (setq name (strcat "EK-" (cadr x)))
        (if (tblsearch "LAYER" name)
          (progn
            (setq ed (entget (tblobjname "LAYER" name))
                  col (abs (cdr (assoc 62 ed))))
            (if (and k (/= k (car x))) (setq col (- col)))
            (entmod (subst (cons 62 col) (assoc 62 ed) ed)))))
      (command-s "_.REGEN")))
  (princ))

;; cizimde kullanilan cinslerin lejanti
(defun ek:elejant (/ used p x y h)
  (if (ek:ready)
    (progn
      (foreach e (ek:sslist (ssget "_X" '((0 . "LWPOLYLINE,LINE,ARC") (8 . "EK-*") (410 . "Model"))))
        (setq x (ek:laycode (cdr (assoc 8 (entget e)))))
        (if (and x (not (member x used))) (setq used (cons x used))))
      (cond
        ((not used) (princ "\nCizimde kablo yok."))
        ((setq p (getpoint "\nLejantin sol ust noktasi: "))
         (setq p (trans p 1 0) x (car p) y (cadr p) h (* ek:yh 1.5))
         (ek:plainlayer "EK-TABLO" 7)
         (ek:text (list x y 0.0) h "KABLO LEJANTI" "EK-TABLO")
         (foreach code (reverse used)
           (setq y (- y (* h 2.0)))
           (entmake (list '(0 . "LINE") '(8 . "EK-TABLO") (cons 6 (ek:ltype code))
                          (cons 62 (caddr (assoc code ek:types))) (cons 48 (ek:ltscale))
                          (list 10 x y 0.0) (list 11 (+ x (* ek:yh 16.0)) y 0.0)))
           (ek:text (list (+ x (* ek:yh 18.0)) (- y (* h 0.4)) 0.0) h (ek:name code) "EK-TABLO"))))))
  (princ))

(defun ek:ekatman ()
  (if (ek:ready)
    (progn
      (foreach x ek:types (ek:layer (car x)))
      (princ "\nTum kablo katmanlari hazir.")))
  (princ))

;; ================= semboller (IEC 60617 / TR uygulamasina yakin) =================
;; kod, ad, blok, duvar tipi mi, guc (W)   -- cizim olculeri cm
(setq ek:syms
  '(("P"    "Priz"              "EK2S_PRIZ"      T   "300")
    ("TP"   "Toprakli priz"     "EK2S_TPRIZ"     T   "300")
    ("UPS"  "UPS priz"          "EK2S_UPSPRIZ"   T   "300")
    ("SES"  "Ses prizi"         "EK2S_SESPRIZ"   T   "0")
    ("A"    "Anahtar"           "EK2S_ANAHTAR"   T   "0")
    ("KOM"  "Komutator"         "EK2S_KOMUTATOR" T   "0")
    ("VAV"  "Vaviyen"           "EK2S_VAVIYEN"   T   "0")
    ("DATA" "Data prizi"        "EK2S_DATA"      T   "0")
    ("HDMI" "HDMI prizi"        "EK2S_HDMI"      T   "0")
    ("TEL"  "Telefon prizi"     "EK2S_TEL"       T   "0")
    ("MIC"  "Mikrofon prizi"    "EK2S_MIC"       T   "0")
    ("ARK"  "Armatur kare"      "EK2S_ARM_KARE"  nil "36")
    ("ARY"  "Armatur yuvarlak"  "EK2S_ARM_YUV"   nil "24")
    ("ARD"  "Armatur dikdortgen" "EK2S_ARM_DIK"  nil "40")
    ("HOP"  "Hoparlor"          "EK2S_HOPARLOR"  nil "0")
    ("WIFI" "Wifi erisim noktasi" "EK2S_WIFI"    nil "0")
    ("GAZ"  "Gaz dedektoru"     "EK2S_GAZDED"    nil "0")
    ("DUM"  "Duman dedektoru"   "EK2S_DUMANDED"  nil "0")
    ("KOMB" "Kombine dedektor"  "EK2S_KOMBDED"   nil "0")
    ("BUAT" "Buat"              "EK2S_BUAT"      nil "0")))

(defun ek:l (x1 y1 x2 y2)
  (entmake (list '(0 . "LINE") '(8 . "0") (list 10 x1 y1 0.0) (list 11 x2 y2 0.0))))
(defun ek:c (x y r)
  (entmake (list '(0 . "CIRCLE") '(8 . "0") (list 10 x y 0.0) (cons 40 r))))
(defun ek:a (x y r a1 a2)   ; acilar derece
  (entmake (list '(0 . "ARC") '(8 . "0") (list 10 x y 0.0) (cons 40 r)
                 (cons 50 (/ (* a1 pi) 180.0)) (cons 51 (/ (* a2 pi) 180.0)))))
(defun ek:box (x1 y1 x2 y2)
  (ek:l x1 y1 x2 y1) (ek:l x2 y1 x2 y2) (ek:l x2 y2 x1 y2) (ek:l x1 y2 x1 y1))
(defun ek:mtext (x y h str)   ; ortali yazi
  (entmake (list '(0 . "TEXT") '(8 . "0") (list 10 x y 0.0) (cons 40 h) (cons 1 str)
                 '(72 . 1) (list 11 x y 0.0) '(73 . 2))))

(defun ek:socket ()             ; duvardan sap + yarim daire
  (ek:l 0.0 0.0 0.0 6.0)
  (ek:a 0.0 14.0 8.0 180.0 360.0))
(defun ek:earth () (ek:l -8.0 6.0 8.0 6.0))
(defun ek:switch ()
  (ek:c 0.0 16.0 4.0)
  (ek:l 2.8 18.8 11.0 27.0)
  (ek:l 11.0 27.0 15.0 23.0))
(defun ek:tri ()
  (ek:l 0.0 0.0 0.0 5.0)
  (ek:l -8.0 5.0 8.0 5.0) (ek:l 8.0 5.0 0.0 19.0) (ek:l 0.0 19.0 -8.0 5.0))

(defun ek:geom (code)
  (cond
    ((= code "P") (ek:socket))
    ((= code "TP") (ek:socket) (ek:earth))
    ((= code "UPS") (ek:socket) (ek:earth) (ek:mtext 0.0 19.0 6.0 "UPS"))
    ((= code "SES") (ek:socket) (ek:mtext 0.0 19.0 6.0 "SES"))
    ((= code "A") (ek:switch))
    ((= code "KOM") (ek:switch) (ek:l 8.5 24.5 12.5 20.5))
    ((= code "VAV") (ek:switch) (ek:l -2.8 13.2 -11.0 5.0) (ek:l -11.0 5.0 -15.0 9.0))
    ((= code "DATA") (ek:tri) (ek:mtext 0.0 10.0 5.0 "D"))
    ((= code "TEL") (ek:tri))
    ((= code "HDMI") (ek:l 0.0 0.0 0.0 5.0) (ek:box -12.0 5.0 12.0 15.0) (ek:mtext 0.0 10.0 5.0 "HDMI"))
    ((= code "MIC") (ek:l 0.0 0.0 0.0 5.0) (ek:c 0.0 12.0 7.0) (ek:l -7.0 19.0 7.0 19.0))
    ((= code "ARK") (ek:box -10.0 -10.0 10.0 10.0) (ek:l -10.0 -10.0 10.0 10.0) (ek:l -10.0 10.0 10.0 -10.0))
    ((= code "ARY") (ek:c 0.0 0.0 10.0) (ek:l -7.07 -7.07 7.07 7.07) (ek:l -7.07 7.07 7.07 -7.07))
    ((= code "ARD") (ek:box -20.0 -6.0 20.0 6.0) (ek:l -20.0 0.0 20.0 0.0))
    ((= code "HOP") (ek:box -8.0 -4.0 -2.0 4.0)
                    (ek:l -2.0 4.0 7.0 10.0) (ek:l 7.0 10.0 7.0 -10.0) (ek:l 7.0 -10.0 -2.0 -4.0))
    ((= code "WIFI") (ek:c 0.0 -6.0 1.5) (ek:a 0.0 -6.0 6.0 45.0 135.0)
                     (ek:a 0.0 -6.0 11.0 45.0 135.0) (ek:a 0.0 -6.0 16.0 45.0 135.0))
    ((= code "GAZ") (ek:box -9.0 -9.0 9.0 9.0) (ek:mtext 0.0 0.0 8.0 "G"))
    ((= code "DUM") (ek:box -9.0 -9.0 9.0 9.0) (ek:mtext 0.0 0.0 8.0 "D"))
    ((= code "KOMB") (ek:box -9.0 -9.0 9.0 9.0) (ek:mtext 0.0 0.0 8.0 "K"))
    ((= code "BUAT") (ek:c 0.0 0.0 5.0))))

(defun ek:attdef (tag def y flag)
  (entmake (list '(0 . "ATTDEF") '(8 . "0") (list 10 14.0 y 0.0) '(40 . 5.0)
                 (cons 1 def) (cons 3 tag) (cons 2 tag) (cons 70 flag))))

(defun ek:defsym (info / name)
  (setq name (caddr info))
  (if (not (tblsearch "BLOCK" name))
    (progn
      (entmake (list '(0 . "BLOCK") (cons 2 name) '(70 . 2) '(10 0.0 0.0 0.0)))
      (ek:geom (car info))
      (ek:attdef "PANO" "" 14.0 1)
      (ek:attdef "GUC" (nth 4 info) 22.0 1)
      (ek:attdef "LINYE" "" 0.0 0)
      (ek:attdef "SORTI" "" -7.0 0)
      (entmake '((0 . "ENDBLK")))))
  name)

(defun ek:insert (name p sc rot / os ar)
  (setq os (getvar "OSMODE") ar (getvar "ATTREQ"))
  (setvar "OSMODE" 0)
  (setvar "ATTREQ" 0)
  (command-s "_.-INSERT" name "_non" p sc sc rot)
  (setvar "ATTREQ" ar)
  (setvar "OSMODE" os))

(defun ek:symlist ()
  (princ "\n--- SEMBOLLER (numara veya kod yazin) ---")
  (princ "\nPRIZ   : 1=P Priz   2=TP Toprakli priz   3=UPS UPS priz   4=SES Ses prizi")
  (princ "\nANAHTAR: 5=A Anahtar   6=KOM Komutator   7=VAV Vaviyen")
  (princ "\nZAYIF  : 8=DATA Data   9=HDMI HDMI   10=TEL Telefon   11=MIC Mikrofon")
  (princ "\nARMATUR: 12=ARK Kare   13=ARY Yuvarlak   14=ARD Dikdortgen")
  (princ "\nTAVAN  : 15=HOP Hoparlor  16=WIFI Wifi  17=GAZ Gaz ded.  18=DUM Duman ded.  19=KOMB Kombine  20=BUAT Buat")
  (princ "\nDIGER  : BLOK = kendi blogunuz"))

;; komut satirina kod yazilir; Enter = son sembol, ? = liste
;; donus: (blok-adi olcek duvar-tipi)
(defun ek:asksym (/ k info name out done)
  (if (not ek:sym) (setq ek:sym "P"))
  (if (not ek:olc) (setq ek:olc 1.0))
  (while (not done)
    (ek:symlist)
    (setq k (strcase (getstring (strcat "\nSembol no veya kodu <" ek:sym " " (cond ((cadr (assoc ek:sym ek:syms))) (T "kendi blogunuz")) ">: "))))
    (if (= k "") (setq k ek:sym))
    (if (and (> (atoi k) 0) (<= (atoi k) (length ek:syms)))
      (setq k (car (nth (1- (atoi k)) ek:syms))))
    (cond
      ((= k "?"))
      ((= k "BLOK")
       (setq name (getstring T "\nBlok adi: "))
       (if (tblsearch "BLOCK" name)
         (setq ek:sym k out (list name ek:olc nil) done T)
         (princ "\nBu adda blok yok.")))
      ((setq info (assoc k ek:syms))
       (setq ek:sym k
             out (list (ek:defsym info) (* ek:olc (/ 0.01 ek:bf)) (cadddr info))
             done T))
      (T (princ "\nBilinmeyen kod."))))
  out)

(defun ek:askolc (/ v)
  (initget 6)
  (if (setq v (getreal (strcat "\nSembol olcegi (1 = normal, 0.5 = yari) <" (rtos ek:olc 2 2) ">: ")))
    (setq ek:olc v)))

(defun ek:esem (/ s p a go)
  (if (ek:ready)
    (progn
      (ek:unit)
      (if (not ek:olc) (setq ek:olc 1.0))
      (setq s (ek:asksym) go T)
      (while go
        (initget "Sembol Olcek")
        (setq p (getpoint (strcat "\n" ek:sym " yerlestirme noktasi [Sembol/Olcek] <bitir>: ")))
        (cond
          ((not p) (setq go nil))
          ((equal p "Sembol") (setq s (ek:asksym)))
          ((equal p "Olcek") (ek:askolc) (setq s (ek:asksym)))
          (T
           (if (caddr s)
             (progn
               (setq a (getangle p "\nOdaya dogru yon <yukari>: "))
               (setq a (if a (- a (/ pi 2.0)) 0.0)))
             (setq a 0.0))
           (ek:insert (car s) p (cadr s) (angtos a 0 6)))))))
  (princ))

(defun ek:ediz (/ s p1 p2 nr nc dx dy i j)
  (if (ek:ready)
    (progn
      (ek:unit)
      (if (not ek:olc) (setq ek:olc 1.0))
      (ek:askolc)
      (if (and (setq s (ek:asksym))
               (setq p1 (getpoint "\nOdanin ilk kosesi: "))
               (setq p2 (getcorner p1 "\nKarsi kose: ")))
        (progn
          (initget 7) (setq nr (getint "\nSatir sayisi: "))
          (initget 7) (setq nc (getint "\nSutun sayisi: "))
          (setq dx (/ (- (car p2) (car p1)) nc)
                dy (/ (- (cadr p2) (cadr p1)) nr)
                i 0)
          (repeat nr
            (setq j 0)
            (repeat nc
              (ek:insert (car s)
                         (list (+ (car p1) (* dx (+ j 0.5)))
                               (+ (cadr p1) (* dy (+ i 0.5))) 0.0)
                         (cadr s) "0")
              (setq j (1+ j)))
            (setq i (1+ i)))))))
  (princ))

;; yerlestirilmis sembolleri topluca buyutur / kucultur
(defun ek:eolcek (/ ents f p)
  (princ "\nOlceklenecek sembolleri secin <Enter = tum EK sembolleri>: ")
  (setq ents (ek:sslist (ssget '((0 . "INSERT") (2 . "EK_*,EK2S_*")))))
  (if (not ents)
    (setq ents (ek:sslist (ssget "_X" '((0 . "INSERT") (2 . "EK_*,EK2S_*") (410 . "Model"))))))
  (initget 6)
  (if (and ents (setq f (getreal "\nCarpan (0.5 = yariya indir): ")))
    (foreach e ents
      (setq p (trans (cdr (assoc 10 (entget e))) e 1))
      (command-s "_.SCALE" e "" "_non" p f)))
  (princ))

;; ================= numaralandirma (sembol ve kablo) =================
(defun ek:atts (e / a ed out)
  (if (= 1 (cdr (assoc 66 (entget e))))
    (progn
      (setq a (entnext e))
      (while (and a (= (cdr (assoc 0 (setq ed (entget a)))) "ATTRIB"))
        (setq out (cons (list (strcase (cdr (assoc 2 ed))) (cdr (assoc 1 ed)) a) out)
              a (entnext a)))))
  out)

(defun ek:getatt (atts tag) (cadr (assoc tag atts)))

(defun ek:setatt (atts tag val / x ed)
  (if (setq x (assoc tag atts))
    (progn
      (setq ed (entget (caddr x)))
      (entmod (subst (cons 1 val) (assoc 1 ed) ed))
      T)))

;; kablonun tiklanan yerine, hatta paralel etiket yazar
(defun ek:label (e pick str / p d ang q)
  (setq p (vlax-curve-getClosestPointTo e (trans pick 1 0))
        d (vlax-curve-getFirstDeriv e (vlax-curve-getParamAtPoint e p))
        ang (angle '(0.0 0.0 0.0) d))
  (if (and (> ang (/ pi 2.0)) (<= ang (* pi 1.5))) (setq ang (- ang pi)))
  (setq q (polar p (+ ang (/ pi 2.0)) (* ek:yh 0.9)))
  (ek:plainlayer "EK-ETIKET" 7)
  (entmake (list '(0 . "TEXT") '(8 . "EK-ETIKET") (cons 10 q) (cons 40 ek:yh)
                 (cons 1 str) (cons 50 ang) '(72 . 1) (cons 11 q))))

;; --- ENUM: ontakili numaralandirma (SES-1, DATA-1, AT-1 ...) ---
;; otomatik modda ontaki kablo / sembol cinsinden bulunur
(setq ek:pre-cable '(("S" . "SES") ("D" . "DATA") ("T" . "TV") ("K" . "KAM") ("Y" . "YNG")
                     ("X" . "EXIT") ("H" . "HIR") ("M" . "MIC") ("E" . "ENG")))
(setq ek:pre-block '(("EK2S_SESPRIZ" . "SES") ("EK2S_HOPARLOR" . "SES") ("EK2S_DATA" . "DATA")
                     ("EK2S_WIFI" . "DATA") ("EK2S_HDMI" . "HDMI") ("EK2S_TEL" . "TEL")
                     ("EK2S_MIC" . "MIC") ("EK2S_UPSPRIZ" . "UPS") ("EK2S_GAZDED" . "GAZ")
                     ("EK2S_DUMANDED" . "DED") ("EK2S_KOMBDED" . "DED")))

;; cizimde bu ontakiyle kullanilmis en buyuk numara + 1
(defun ek:scan (pre / key max1 check e)
  (setq key (strcat (strcase pre) "-") max1 0)
  (defun check (str)
    (if (and str (= (strcase (substr str 1 (strlen key))) key))
      (setq max1 (max max1 (atoi (substr str (1+ (strlen key))))))))
  (foreach e (ek:sslist (ssget "_X" '((0 . "TEXT") (8 . "EK-ETIKET"))))
    (check (cdr (assoc 1 (entget e)))))
  (foreach e (ek:sslist (ssget "_X" '((0 . "INSERT") (66 . 1))))
    (check (ek:getatt (ek:atts e) "SORTI")))
  (1+ max1))

(defun ek:next (pre)
  (cond ((cdr (assoc pre ek:counts))) (T (ek:scan pre))))

(defun ek:setno (pre n)
  (if (assoc pre ek:counts)
    (setq ek:counts (subst (cons pre n) (assoc pre ek:counts) ek:counts))
    (setq ek:counts (cons (cons pre n) ek:counts))))

;; bir nesneyi numaralar; donus: geri alma kaydi
(defun ek:number (e pick / code ins pre n atts old txt)
  (setq code (ek:laycode (cdr (assoc 8 (entget e))))
        ins (= (cdr (assoc 0 (entget e))) "INSERT"))
  (if (or code ins)
    (progn
      (setq pre (cond
                  (ek:fix)
                  (code (cond ((cdr (assoc code ek:pre-cable))) (T ek:pano)))
                  (T (cond ((cdr (assoc (strcase (cdr (assoc 2 (entget e)))) ek:pre-block)))
                           (T ek:pano))))
            n (ek:next pre)
            txt (strcat pre "-" (itoa n)))
      (cond
        (code
         (ek:label e pick txt)
         (ek:setno pre (1+ n))
         (princ (strcat "  " txt))
         (list "TEXT" (entlast) pre n))
        ((assoc "SORTI" (setq atts (ek:atts e)))
         (setq old (list (ek:getatt atts "PANO") (ek:getatt atts "LINYE") (ek:getatt atts "SORTI")))
         (ek:setatt atts "SORTI" txt)
         (ek:setatt atts "PANO" ek:pano)
         ;; linye yalnizca pano devresine yazilir
         (if (member pre (list ek:pano "UPS")) (ek:setatt atts "LINYE" (itoa ek:ln)))
         (entupd e)
         (ek:setno pre (1+ n))
         (princ (strcat "  " txt))
         (list "ATT" e pre n old))
        (T (princ "\nBu blokta SORTI ozniteligi yok.") nil)))
    (progn (princ "\nSembol veya EK kablosu degil.") nil)))

(defun ek:unnumber (rec / atts old)
  (if (= (car rec) "TEXT")
    (progn
      (if (entget (cadr rec)) (entdel (cadr rec)))
      (ek:setno (caddr rec) (cadddr rec)))
    (progn
      (setq atts (ek:atts (cadr rec)) old (nth 4 rec))
      (ek:setatt atts "PANO" (car old))
      (ek:setatt atts "LINYE" (cadr old))
      (ek:setatt atts "SORTI" (caddr old))
      (entupd (cadr rec))
      (ek:setno (caddr rec) (cadddr rec)))))

(defun ek:midpoint (e)
  (if (= (cdr (assoc 0 (entget e))) "INSERT")
    (cdr (assoc 10 (entget e)))
    (vlax-curve-getPointAtDist e (/ (ek:len e) 2.0))))

;; secilenleri yukaridan asagi, soldan saga numaralar
(defun ek:batch (/ items tol out rec)
  (ek:unit)
  (princ "\nNumaralanacak sembol / kablolari pencere ile secin: ")
  (foreach e (ek:sslist (ssget '((0 . "INSERT,LWPOLYLINE,LINE,ARC"))))
    (setq items (cons (cons e (ek:midpoint e)) items)))
  (setq tol (/ 0.5 ek:bf))   ; ayni satir toleransi 50 cm
  (setq items
    (vl-sort items
      '(lambda (a b / ra rb)
         (setq ra (fix (/ (caddr a) tol)) rb (fix (/ (caddr b) tol)))
         (if (= ra rb) (< (cadr a) (cadr b)) (> ra rb)))))
  (foreach it items
    (if (setq rec (ek:number (car it) (trans (cdr it) 0 1)))
      (setq out (cons rec out))))
  out)

(defun ek:enum (/ sel v go rec hist)
  (if (ek:ready)
    (progn
      (if (not ek:pano) (setq ek:pano "AT"))
      (if (not ek:ln) (setq ek:ln 1))
      (princ "\n--- ENUM SECENEKLERI ---")
      (princ "\nO=Ontaki yaz (SES, DATA, AT...)   A=Auto (ontaki cinse gore)   N=siradaki No")
      (princ "\nS=Sifirla   T=Toplu secim   G=Geri al   L=Linye no   P=Pano adi")
      (setq go T)
      (while go
        (initget "Ontaki Auto No Linye Pano Sifirla Toplu Geri")
        (setvar "ERRNO" 0)
        (setq sel (entsel (strcat "\nTiklayin ["
                                  (if ek:fix (strcat "siradaki " ek:fix "-" (itoa (ek:next ek:fix))) "auto")
                                  ", linye " (itoa ek:ln)
                                  "] [Ontaki/Auto/No/Linye/Pano/Sifirla/Toplu/Geri] <bitir>: ")))
        (cond
          ((equal sel "Ontaki")
           (if ek:counts
             (foreach c ek:counts (princ (strcat "\n  " (car c) " siradaki " (itoa (cdr c))))))
           (setq v (strcase (getstring "\nOntaki (orn. SES, DATA, AT): ")))
           (if (/= v "") (setq ek:fix v)))
          ((equal sel "Auto") (setq ek:fix nil))
          ((equal sel "No")
           (if (not ek:fix)
             (progn
               (setq v (strcase (getstring (strcat "\nHangi ontaki <" ek:pano ">: "))))
               (if (= v "") (setq v ek:pano)))
             (setq v ek:fix))
           (initget 6)
           (if (setq rec (getint "\nSiradaki numara: ")) (ek:setno v rec)))
          ((equal sel "Sifirla")
           (initget "Bu Tumu")
           (setq v (getkword "\nSifirla [Bu ontaki/Tumu] <Tumu>: "))
           (if (and (= v "Bu") ek:fix)
             (ek:setno ek:fix 1)
             (progn
               ;; bilinen tum ontakiler 1'den baslar
               (foreach p (append (list ek:pano) (mapcar 'cdr ek:pre-cable)
                                  (mapcar 'cdr ek:pre-block) (mapcar 'car ek:counts))
                 (ek:setno p 1))))
           (princ "\nSayac sifirlandi."))
          ((equal sel "Linye")
           (initget 6)
           (if (setq v (getint "\nLinye no: ")) (setq ek:ln v)))
          ((equal sel "Pano")
           (setq v (strcase (getstring "\nPano adi: ")))
           (if (/= v "") (setq ek:pano v)))
          ((equal sel "Toplu") (setq hist (append (ek:batch) hist)))
          ((equal sel "Geri")
           (if hist
             (progn (ek:unnumber (car hist)) (setq hist (cdr hist)))
             (princ "\nGeri alinacak numara yok.")))
          ((not sel)
           (if (/= (getvar "ERRNO") 7) (setq go nil)))
          (T
           (if (setq rec (ek:number (car sel) (cadr sel)))
             (setq hist (cons rec hist))))))))
  (princ))

;; tum komutlarin aciklamasi
(defun c:EYARDIM ()
  (princ "\nCIZIM : EKABLO tek kablo | EMULTI coklu kablo | ESEM sembol | EDIZ sembol dizme | EKIR kesisim")
  (princ "\nNUMARA: ENUM numaralandirma | EYUK yukleme cetveli | EKONTROL hata bulma")
  (princ "\nMETRAJ: EMETRAJ metraj | ECINS kablo cinsi | ECEVIR cins degistir | ELEJANT lejant")
  (princ "\nDUZEN : EGOSTER cins goster | EKATMAN katmanlar | EOLCEK sembol olcegi | EALTLIK mimari kilitle")
  (princ))

;; ================= yukleme cetveli =================
(defun ek:eyuk (/ atts pano linye guc loads key rows ph faz i hi lo)
  (if (ek:ready)
    (progn
      (foreach e (ek:select '((0 . "INSERT")))
        (setq atts (ek:atts e)
              linye (ek:getatt atts "LINYE")
              pano (ek:getatt atts "PANO")
              guc (ek:getatt atts "GUC"))
        (if (and linye (/= linye "") guc (> (atof guc) 0.0))
          (setq key (strcat (cond (pano) (T "")) "|" linye)
                loads (ek:add key (atof guc) loads))))
      (if (not loads)
        (princ "\nNumarali ve gucu olan sembol yok.")
        (progn
          ;; buyukten kucuge, en az yuklu faza
          (setq loads (vl-sort loads '(lambda (a b) (>= (cdr a) (cdr b))))
                ph (list 0.0 0.0 0.0)
                rows (list (list "PANO" "LINYE" "GUC (W)" "FAZ")))
          (foreach x loads
            (setq i (vl-position (apply 'min ph) ph)
                  faz (nth i '("R" "S" "T"))
                  ph (ek:setnth ph i (+ (nth i ph) (cdr x)))
                  key (car x)
                  i (vl-string-search "|" key)
                  rows (append rows (list (list (substr key 1 i) (substr key (+ i 2))
                                                (ek:num (cdr x) 0) faz)))))
          (setq hi (apply 'max ph) lo (apply 'min ph)
                rows (append rows
                       (list (list "TOPLAM" "R" (ek:num (car ph) 0) "")
                             (list "TOPLAM" "S" (ek:num (cadr ph) 0) "")
                             (list "TOPLAM" "T" (ek:num (caddr ph) 0) "")
                             (list "DENGESIZLIK %" "" (ek:num (* 100.0 (/ (- hi lo) hi)) 1) ""))))
          (foreach r rows
            (princ "\n")
            (foreach c r (princ (strcat c "    "))))
          (ek:csv "-yukleme" rows)))))
  (princ))

;; ================= kesisim, altlik, kontrol =================
;; alttaki hatta, tiklanan kesisimde bosluk acar
(defun ek:ekir (/ sel e p d total g a b)
  (if (ek:ready)
    (progn
      (setq g (* ek:yh 0.6))
      (while (setq sel (entsel "\nAlttaki hatta kesisim noktasinda tiklayin <bitir>: "))
        (setq e (car sel)
              p (trans (cadr sel) 1 0)
              p (vlax-curve-getClosestPointTo e p)
              d (vlax-curve-getDistAtPoint e p)
              total (ek:len e))
        (if (and (> d g) (< (+ d g) total))
          (progn
            (setq a (trans (vlax-curve-getPointAtDist e (- d g)) 0 1)
                  b (trans (vlax-curve-getPointAtDist e (+ d g)) 0 1))
            (command-s "_.BREAK" (list e a) "_non" b))
          (princ "\nHat ucuna cok yakin.")))))
  (princ))

;; xref katmanlarini soldurup kilitler / acar
(defun ek:ealtlik (/ k rec ed flag n)
  (initget "Kilitle Ac")
  (setq k (getkword "\nMimari altlik [Kilitle/Ac] <Kilitle>: ")
        n 0)
  (setq rec (tblnext "LAYER" T))
  (while rec
    (if (wcmatch (cdr (assoc 2 rec)) "*|*")
      (progn
        (setq ed (entget (tblobjname "LAYER" (cdr (assoc 2 rec))))
              flag (cdr (assoc 70 ed))
              flag (if (= k "Ac") (logand flag (~ 4)) (logior flag 4)))
        (entmod (subst (cons 70 flag) (assoc 70 ed) ed))
        (setq n (1+ n))))
    (setq rec (tblnext "LAYER")))
  (setvar "LAYLOCKFADECTL" 70)
  (command-s "_.REGEN")
  (princ (strcat "\n" (itoa n) " xref katmani islendi."))
  (princ))

;; numarasiz, ayni numarali ve ust uste sembolleri kirmizi daireyle isaretler
(defun ek:ekontrol (/ atts name pt key seen pts why n r)
  (if (ek:ready)
    (progn
      (ek:unit)
      (foreach e (ek:sslist (ssget "_X" '((8 . "EK-KONTROL"))))
        (entdel e))
      (ek:plainlayer "EK-KONTROL" 1)
      (setq n 0 r (/ 0.25 ek:bf))
      (foreach e (ek:sslist (ssget "_X" '((0 . "INSERT") (410 . "Model"))))
        (setq name (strcase (cdr (assoc 2 (entget e))))
              pt (cdr (assoc 10 (entget e)))
              atts (ek:atts e)
              why nil)
        (if (assoc "SORTI" atts)
          (progn
            (setq key (strcat (cond ((ek:getatt atts "PANO")) (T "")) "|"
                              (cond ((ek:getatt atts "LINYE")) (T "")) "|"
                              (ek:getatt atts "SORTI")))
            (cond
              ((= (ek:getatt atts "SORTI") "") (setq why "NUMARASIZ"))
              ((member key seen) (setq why "AYNI NO"))
              (T (setq seen (cons key seen))))))
        (if (vl-some '(lambda (q) (and (= (car q) name) (equal (cdr q) pt (/ 0.01 ek:bf)))) pts)
          (setq why "UST USTE"))
        (setq pts (cons (cons name pt) pts))
        (if why
          (progn
            (entmake (list '(0 . "CIRCLE") '(8 . "EK-KONTROL") (cons 10 pt) (cons 40 r)))
            (ek:text pt ek:yh why "EK-KONTROL")
            (setq n (1+ n)))))
      (princ (strcat "\n" (itoa n) " sorun isaretlendi. Temizlemek icin EK-KONTROL katmanini silin veya komutu yeniden calistirin."))))
  (princ))

(defun c:EMETRAJ () (ek:quiet 'ek:emetraj))
(defun c:ECINS () (ek:quiet 'ek:ecins))
(defun c:ECEVIR () (ek:quiet 'ek:ecevir))
(defun c:EGOSTER () (ek:quiet 'ek:egoster))
(defun c:ELEJANT () (ek:quiet 'ek:elejant))
(defun c:EKATMAN () (ek:quiet 'ek:ekatman))
(defun c:EYUK () (ek:quiet 'ek:eyuk))
(defun c:EKIR () (ek:quiet 'ek:ekir))
(defun c:EALTLIK () (ek:quiet 'ek:ealtlik))
(defun c:EKONTROL () (ek:quiet 'ek:ekontrol))
(defun c:ESEM () (ek:quiet 'ek:esem))
(defun c:EDIZ () (ek:quiet 'ek:ediz))
(defun c:EOLCEK () (ek:quiet 'ek:eolcek))
(defun c:ENUM () (ek:quiet 'ek:enum))

(princ "\nEMETRAJ ECINS ECEVIR EGOSTER ELEJANT EKATMAN EYUK EKIR EALTLIK EKONTROL ESEM EDIZ EOLCEK ENUM yuklendi (surum 3). Komut listesi icin EYARDIM yazin.")
(princ)
