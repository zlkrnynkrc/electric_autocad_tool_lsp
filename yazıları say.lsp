(defun c:TEXTSAY ( / ss i ent txt textList uniqueList count item totalCount)
  (vl-load-com)
  (princ "\nSayılacak metinleri (Text / MText) seçin: ")
  (if (setq ss (ssget '((0 . "TEXT,MTEXT"))))
    (progn
      (setq textList '()
            totalCount (sslength ss))
      
      (repeat (setq i totalCount)
        (setq ent (ssname ss (setq i (1- i))))
        (setq txt (vla-get-TextString (vlax-ename->vla-object ent)))
        ;; Baştaki ve sondaki boşlukları temizle
        (setq txt (vl-string-trim " \t\n\r" txt))
        ;; Eğer metin boşsa "BOS_YAZI" olarak adlandır
        (if (= txt "") (setq txt "[BOS_YA_DA_GECERSIZ_TEXT]"))
        (setq textList (cons txt textList))
      )
      
      ;; Benzersiz metinleri ayıkla
      (setq uniqueList '())
      (foreach item textList
        (if (not (member item uniqueList))
          (setq uniqueList (cons item uniqueList))
        )
      )
      
      ;; Metin ekranını aç ve yazdır
      (textscr)
      (princ "\n----------------------------------------")
      (princ (strcat "\nSEÇİLEN TOPLAM NESNE ADEDİ: " (itoa totalCount)))
      (princ "\n----------------------------------------")
      (foreach item uniqueList
        (setq count (length (vl-remove-if-not '(lambda (x) (= x item)) textList)))
        (princ (strcat "\n" item " -> " (itoa count) " tane"))
      )
      (princ "\n----------------------------------------\n")
    )
    (princ "\nHiçbir metin seçilmedi.")
  )
  (princ)
)