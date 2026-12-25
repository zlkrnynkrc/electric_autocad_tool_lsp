;;; EKABLO.lsp - elektrik kablo cizim komutlari
;;; Komutlar:  EKABLO (tek kablo)   EMULTI (paralel coklu kablo)
;;; Yukleme :  APPLOAD ile bu dosyayi secin.

;; kod, ad, katman rengi (ACI)
(setq ek:types
  '(("Q" "KUVVET" 30)   ("L" "LINYE" 5)     ("O" "SORTI" 4)
    ("A" "AYDINLATMA" 2) ("S" "SES" 3)      ("H" "HIRSIZ" 6)
    ("M" "MIKROFON" 200) ("T" "TV" 8)       ("K" "KAMERA" 140)
    ("E" "ENGELLI" 92)  ("Y" "YANGIN" 1)    ("X" "EXIT" 72)
    ("D" "DATA" 230)))

;; ---------------- ayarlar ----------------
(defun ek:defaults ()
  (if (not ek:yh)  (setq ek:yh 10.0))   ; harf yuksekligi (cm cizim)
  (if (not ek:off) (setq ek:off 0.0))
  (if (not ek:dw)  (setq ek:dw 10.0))   ; duvardan ofset
  (if (not ek:gap) (setq ek:gap 15.0))) ; paralel hat araligi

;; ---------------- katman / cizgi tipi ----------------
(defun ek:style ()
  (if (not (tblsearch "STYLE" "EK_YAZI"))
    (entmake '((0 . "STYLE") (100 . "AcDbSymbolTableRecord")
               (100 . "AcDbTextStyleTableRecord") (2 . "EK_YAZI") (70 . 0)
               (40 . 0.0) (41 . 1.0) (50 . 0.0) (71 . 0) (42 . 1.0)
               (3 . "txt.shx") (4 . ""))))
  (tblobjname "STYLE" "EK_YAZI"))

;; cizgi tipi: gecici .lin dosyasi yazilip AutoCAD'e yukletilir
;;   ---- X ---- X ----
(defun ek:ltype (code / name file f)
  (setq name (strcat "EK2_" code))
  (if (not (tblsearch "LTYPE" name))
    (progn
      (setq ek:step "cizgi tipi yukleme")
      (ek:style)
      (setq file (strcat (getvar "TEMPPREFIX") name ".lin")
            f (open file "w"))
      (write-line (strcat "*" name ",---- " code " ----") f)
      (write-line
        (strcat "A,3,-1.2,[\"" code "\",EK_YAZI,S=1.0,U=0.0,X=-0.45,Y=-0.5],-1.2") f)
      (close f)
      (command-s "_.-LINETYPE" "_Load" name file "")))
  (if (tblsearch "LTYPE" name) name "Continuous"))

(defun ek:layer (code / info name lt)
  (setq info (assoc code ek:types)
        name (strcat "EK-" (cadr info))
        lt (ek:ltype code))
  (if (not (tblsearch "LAYER" name))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 name) '(70 . 0)
                   (cons 62 (caddr info)) (cons 6 lt))))
  name)

(defun ek:ltscale (/ s)
  (setq s (/ ek:yh (getvar "LTSCALE")))
  (if (and (= (getvar "MSLTSCALE") 1) (= (getvar "TILEMODE") 1))
    (setq s (* s (getvar "CANNOSCALEVALUE"))))
  s)

;; ---------------- geometri (WCS, 2B) ----------------
(defun ek:2d (p) (list (car p) (cadr p)))

(defun ek:clean (pts / out)
  (foreach p pts
    (if (or (not out) (not (equal p (car out) 1e-6)))
      (setq out (cons p out))))
  (reverse out))

;; nokta listesini d kadar paralel kaydirir (+ sol, - sag), koseler gonyeli
(defun ek:offset (pts d / segs a b an prev x out)
  (setq pts (ek:clean pts))
  (if (< (length pts) 2)
    nil
    (progn
      (setq a (car pts))
      (foreach b (cdr pts)
        (setq an (+ (angle a b) (/ pi 2.0))
              segs (cons (list (polar a an d) (polar b an d)) segs)
              a b))
      (setq segs (reverse segs)
            prev (car segs)
            out (list (car prev)))
      (foreach s (cdr segs)
        (setq x (inters (car prev) (cadr prev) (car s) (cadr s) nil))
        (if x
          (setq out (cons x out))
          (setq out (cons (car s) (cons (cadr prev) out))))
        (setq prev s))
      (ek:clean (reverse (cons (cadr prev) out))))))

(defun ek:side (a b p)
  (if (> (- (* (- (car b) (car a)) (- (cadr p) (cadr a)))
            (* (- (cadr b) (cadr a)) (- (car p) (car a))))
         0.0)
    1.0 -1.0))

;; p noktasinin a-b uzerindeki dik izdusumu (clamp: parca disina cikma)
(defun ek:foot (p a b clamp / dx dy len2 u)
  (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a))
        len2 (+ (* dx dx) (* dy dy))
        u (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) len2))
  (if clamp (setq u (max 0.0 (min 1.0 u))))
  (list (+ (car a) (* u dx)) (+ (cadr a) (* u dy))))

;; ---------------- cizim ----------------
(defun ek:pline (pts code / lay)
  (setq lay (ek:layer code)
        ek:step "hat cizimi")
  (entmakex
    (append
      (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity")
            (cons 8 lay) (cons 6 (ek:ltype code))
            (cons 62 (caddr (assoc code ek:types))) (cons 48 (ek:ltscale))
            '(100 . "AcDbPolyline") (cons 90 (length pts)) '(70 . 128))
      (mapcar '(lambda (p) (cons 10 p)) pts))))

(defun ek:erase (ents)
  (foreach e ents (if (and e (entget e)) (entdel e))))

;; guide: kilavuz noktalar, codes: her hat icin cins kodu
(defun ek:draw (guide codes off / i n d pts ents)
  (setq i 0 n (length codes))
  (foreach c codes
    (setq d (cond
              ((> off 0.0) (+ off (* i ek:gap)))
              ((< off 0.0) (- off (* i ek:gap)))
              (T (* ek:gap (- (/ (1- n) 2.0) i)))))
    (if (setq pts (ek:offset guide d))
      (setq ents (cons (ek:pline pts c) ents)))
    (setq i (1+ i)))
  ents)

;; ---------------- cins secimi ----------------
(defun ek:legend ()
  (princ "\n")
  (foreach x ek:types (princ (strcat (car x) "=" (cadr x) "  "))))

(defun ek:askcode (cur / k s)
  (ek:legend)
  (initget "Q L O A S H M T K E Y X D")
  (setq k (getkword (strcat "\nKablo cinsi [Q/L/O/A/S/H/M/T/K/E/Y/X/D] <" cur ">: ")))
  (if (not k) (setq k cur))
  (if (= k "Q")
    (progn
      (initget "Linye Sorti Genel")
      (setq s (getkword "\nKuvvet [Linye/Sorti/Genel] <Genel>: "))
      (cond ((= s "Linye") (setq k "L"))
            ((= s "Sorti") (setq k "O")))))
  k)

(defun ek:showcodes (codes / i)
  (setq i 1)
  (princ "\nHatlar:")
  (foreach c codes
    (princ (strcat "  " (itoa i) "=" (cadr (assoc c ek:types))))
    (setq i (1+ i))))

(defun ek:setnth (lst n val / i)
  (setq i -1)
  (mapcar '(lambda (x) (setq i (1+ i)) (if (= i n) val x)) lst))

(defun ek:editcodes (codes / no)
  (while
    (progn
      (ek:showcodes codes)
      (initget 6)
      (setq no (getint "\nCinsi degisecek hat no <Enter=devam>: ")))
    (if (<= no (length codes))
      (setq codes (ek:setnth codes (1- no) (ek:askcode (nth (1- no) codes))))
      (princ "\nBu numarada hat yok.")))
  codes)

(defun ek:resize (codes n / out)
  (repeat n
    (setq out (cons (if codes (car codes) "Q") out)
          codes (cdr codes)))
  (reverse out))

(defun ek:askoff (/ v s)
  (setq v (getdist (strcat "\nOfset mesafesi <" (rtos (abs ek:off)) ">: ")))
  (if (not v) (setq v (abs ek:off)))
  (if (> v 0.0)
    (progn
      (initget "SOl SAg")
      (setq s (getkword "\nCizim yonune gore taraf [SOl/SAg] <SOl>: "))
      (if (= s "SAg") (setq v (- v)))))
  (setq ek:off v))

;; ---------------- duvar / xref boyunca ----------------
;; tiklanan duvar parcasinin iki ucunu object snap ile bulur
;; (line, polyline, blok ve xref icinde calisir)
(defun ek:pickseg (msg / p n e m o)
  (setq ek:step "duvar secimi"
        ek:os (getvar "OSMODE"))
  (setvar "OSMODE" 512)
  (initget "Geri")
  (setq p (getpoint msg))
  (setvar "OSMODE" ek:os)
  (setq ek:os nil)
  (cond
    ((not p) nil)
    ((equal p "Geri") p)
    ((and (setq n (osnap p "_nea"))
          (setq e (osnap n "_end"))
          (setq m (osnap n "_mid"))
          (setq o (mapcar '(lambda (i j) (- (* 2.0 i) j)) m e))
          (> (distance (ek:2d e) (ek:2d o)) 1e-6)
          (< (distance (ek:2d n) (ek:foot (ek:2d n) (ek:2d e) (ek:2d o) nil))
             (* 0.01 (distance (ek:2d e) (ek:2d o)))))
     (list (ek:2d (trans e 1 0)) (ek:2d (trans o 1 0))))
    (T "Yok")))

(defun ek:far (seg p)
  (if (> (distance (car seg) p) (distance (cadr seg) p)) (car seg) (cadr seg)))

(defun ek:near (seg p)
  (if (> (distance (car seg) p) (distance (cadr seg) p)) (cadr seg) (car seg)))

;; sirayla secilen duvarlardan kilavuz guzergah
(defun ek:wallguide (segs / s prev x out mid)
  (if (not (cdr segs))
    (car segs)
    (progn
      (setq prev (car segs))
      (foreach s (cdr segs)
        (setq x (inters (car prev) (cadr prev) (car s) (cadr s) nil))
        (if x
          (progn
            (if (not out) (setq out (list (ek:far prev x))))
            (setq out (cons x out)))
          (progn
            (setq mid (mapcar '(lambda (i j) (/ (+ i j) 2.0)) (car s) (cadr s)))
            (if (not out) (setq out (list (ek:far prev mid))))
            (setq x (ek:near prev mid)
                  out (cons (ek:near s x) (cons x out)))))
        (setq prev s))
      (setq out (cons (ek:far prev (car out)) out))
      (reverse out))))

(defun ek:walls (codes / seg segs sp off guide ents go p a b n)
  (setq p (getdist (strcat "\nDuvardan ofset mesafesi <" (rtos ek:dw) ">: ")))
  (if p (setq ek:dw p))
  (setq go T)
  (while go
    (initget "Geri")
    (setq seg (ek:pickseg "\nDuvar cizgisinin ortasina sirayla tiklayin [Geri] <Enter=bitir>: "))
    (cond
      ((not seg) (setq go nil))
      ((equal seg "Geri") (setq segs (reverse (cdr (reverse segs)))))
      ((equal seg "Yok") (princ "\nDuvar cizgisi bulunamadi, cizginin ortasina tiklayin."))
      (T (setq segs (append segs (list seg)))))
    (if (and segs (not sp))
      (progn
        (setq sp (getpoint "\nKablonun gececegi tarafa tiklayin: "))
        (if sp (setq sp (ek:2d (trans sp 1 0))) (setq segs nil))))
    (ek:erase ents)
    (setq ents nil)
    (if segs
      (progn
        (setq guide (ek:wallguide segs)
              off (* ek:dw (ek:side (car guide) (cadr guide) sp))
              ents (ek:draw guide codes off)))
      (setq sp nil guide nil)))
  ;; istege bagli baslangic / bitis noktasi
  (if guide
    (progn
      (if (setq p (getpoint "\nBaslangic noktasi <duvar ucu>: "))
        (progn
          (setq p (ek:2d (trans p 1 0)))
          (setq guide (cons (ek:foot p (car guide) (cadr guide) nil) (cdr guide)))))
      (if (setq p (getpoint "\nBitis noktasi <duvar ucu>: "))
        (progn
          (setq p (ek:2d (trans p 1 0))
                n (length guide)
                a (nth (- n 2) guide)
                b (nth (- n 1) guide))
          (setq guide (ek:setnth guide (1- n) (ek:foot p a b nil)))))
      (ek:erase ents)
      (ek:draw guide codes off))))

;; ---------------- ana dongu ----------------
(defun ek:run (codes multi / *error* guide ents p go v done echo dyn)
  (defun *error* (msg)
    (if ek:os (progn (setvar "OSMODE" ek:os) (setq ek:os nil)))
    (command-s "_.UNDO" "_End")
    (setvar "CMDECHO" echo)
    (setvar "DYNMODE" dyn)
    (if (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*,*EXIT*"))
      (princ (strcat "\nHata: " msg "  [adim: " (cond (ek:step) (T "-")) "]")))
    (princ))
  (setq echo (getvar "CMDECHO") ek:step "baslangic")
  (setvar "CMDECHO" 0)
  (command-s "_.UNDO" "_Begin")
  (setq dyn (getvar "DYNMODE"))
  (setvar "DYNMODE" 0)
  (if multi (setq codes (ek:editcodes codes)))
  (setq go T)
  (while go
    (initget (if multi
               "Duvar Cins Ofset aRalik Adet Yazi Geri"
               "Duvar Cins Ofset Yazi Geri"))
    (setq p
      (if guide
        (getpoint (trans (append (last guide) '(0.0)) 0 1)
                  (strcat "\nSonraki nokta [Cins/Ofset"
                          (if multi "/aRalik/Adet" "") "/Yazi/Geri] <bitir>: "))
        (getpoint (strcat "\nIlk nokta [Duvar/Cins/Ofset"
                          (if multi "/aRalik/Adet" "") "/Yazi]"
                          (if multi "" (strcat " <" (cadr (assoc (car codes) ek:types)) ">"))
                          (if (= ek:off 0.0) "" (strcat " (ofset " (rtos ek:off) ")")) ": "))))
    (cond
      ((not p) (setq go nil))
      ((equal p "Duvar")
       (if guide
         (princ "\nDuvar modu ilk noktadan once secilir.")
         (progn (ek:walls codes) (setq go nil done T))))
      ((equal p "Geri") (setq guide (reverse (cdr (reverse guide)))))
      ((equal p "Cins")
       (setq codes (if multi (ek:editcodes codes) (list (ek:askcode (car codes))))))
      ((equal p "Ofset") (ek:askoff))
      ((equal p "aRalik")
       (if (setq v (getdist (strcat "\nHat araligi <" (rtos ek:gap) ">: ")))
         (if (> v 0.0) (setq ek:gap v))))
      ((equal p "Adet")
       (initget 6)
       (if (setq v (getint "\nHat adedi: "))
         (setq codes (ek:editcodes (ek:resize codes v)))))
      ((equal p "Yazi")
       (if (setq v (getdist (strcat "\nYazi yuksekligi <" (rtos ek:yh) ">: ")))
         (if (> v 0.0) (setq ek:yh v))))
      (T (setq guide (append guide (list (ek:2d (trans p 1 0)))))))
    ;; her degisiklikte bastan ciz
    (if (not done)
      (progn
        (ek:erase ents)
        (setq ents (if (cdr guide) (ek:draw guide codes ek:off))))))
  (command-s "_.UNDO" "_End")
  (setvar "CMDECHO" echo)
  (setvar "DYNMODE" dyn)
  (princ))

(defun c:EKABLO ()
  (ek:defaults)
  (ek:run (list "Q") nil))

(defun c:EMULTI (/ n)
  (ek:defaults)
  (initget 6)
  (setq n (getint (strcat "\nHat adedi <" (itoa (cond (ek:n) (T 3))) ">: ")))
  (setq ek:n (cond (n) (ek:n) (T 3)))
  (ek:run (ek:resize nil ek:n) T))

(princ "\nEKABLO ve EMULTI yuklendi (surum 3).")
(princ)
