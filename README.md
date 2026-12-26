# AutoCAD Elektrik & Teknik Çizim AutoLISP Araçları



AutoCAD ortamında elektrik projelendirme, kablo tava çizimi, hat/sembol yönetimi, metraj, yükleme cetveli ve toplu düzenleme iş akışlarını hızlandırmak için hazırlanmış AutoLISP rutinleri koleksiyonudur[cite: 1, 2, 3, 4, 5, 6, 7].



## İçerik



| Dosya | Komutlar | Açıklama | Bağımlılık / Uyumluluk |

| :--- | :--- | :--- | :--- |

| `tray.lsp` | `TRAY`, `TRAYPIECE`, `TRAYCUSTOM`, `TRAYLEN`, `TRAYTEE`, `TRAYTEEEDIT`, `TRAYEDIT`, `TRAYTYPE` *(eski adlar: `TAVA`, `TAVAPARCA`, `TAVAOZEL`, `TAVARENK`)* | mm tabanlı delikli kablo tavası çizimi, blok üretimi, eksen çizgisi (`TRAY-AXIS`) üzerinden düzenleme, dirsek/T/çapraz/redüksiyon/iniş-çıkış parçaları ve katman renklendirme | AutoLISP; UCS dünya XY düzlemine paralel olmalı[cite: 1] |

| `ekablo.lsp` | `EKABLO`, `EMULTI` | Tekli ve paralel çoklu kablo çizimi, özel çizgi tipleri (`EK2_*`), duvar/Xref boyunca ofsetli güzergâh oluşturma | `eyardimci.lsp` ile birlikte kullanılır[cite: 2, 3] |

| `eyardimci.lsp` | `ENUM`, `EYUK`, `EKONTROL`, `EMETRAJ`, `ECINS`, `ECEVIR`, `EGOSTER`, `ELEJANT`, `EKATMAN`, `ESEM`, `EDIZ`, `EOLCEK`, `EALTLIK`, `EYARDIM` | Metraj (CSV/tablo/fire/iniş-çıkış payı), önekli/otomatik numaralandırma, 3 faz yük dengeleme ve CSV çıktısı, hata kontrolü, sembol yerleştirme | Önce `ekablo.lsp` yüklenmeli; Visual LISP / ActiveX (`vl-load-com`)[cite: 2] |

| `toplu yazı yaz.lsp` | `TOPLUYAZI` | Seçili nesnelerin merkezine veya tıklanan noktalara sabit ya da artan numaralı metin ekleme | AutoCAD 2021 ve LT uyumlu (ActiveX gerektirmez)[cite: 4] |

| `toplu scale.lsp` | `TOPLUSCALE` | Seçili nesneleri kendi merkezlerine veya ortak noktaya göre çarpan/referans ile ölçekleme (isteğe bağlı eskiyi silme) | AutoCAD 2021 uyumlu (ActiveX gerektirmez)[cite: 5] |

| `en boy yaz.lsp` | `OLCUYAZ` | Seçili nesnelerin sınırlayıcı kutu (bounding box) ölçüsünü `GENİŞLİKxYÜKSEKLİK-Etiket` formatında merkezine yazma | AutoCAD 2021 ve LT uyumlu (ActiveX gerektirmez)[cite: 6] |

| `yazıları say.lsp` | `TEXTSAY` | Seçilen `TEXT` / `MTEXT` nesnelerini benzersiz içeriklerine göre sayıp metin ekranında listeleme | Visual LISP / ActiveX (`vl-load-com`)[cite: 7] |



## Kurulum ve Yükleme



1. Depodaki `.lsp` dosyalarını yerel bir klasöre indirin (repo içinde boşluksuz dosya adları kullanmanız önerilir, örn. `toplu-yazi-yaz.lsp`).

2. AutoCAD komut satırında `APPLOAD` çalıştırın ve kullanacağınız dosyaları yükleyin[cite: 3].

3. Kablo ve metraj iş akışı için yükleme sırasına dikkat edin:

   1. `ekablo.lsp`[cite: 2, 3]

   2. `eyardimci.lsp`[cite: 2]



## Öne Çıkan Özellikler



### Kablo Tavası (`tray.lsp`)

* Gerçek mm cinsinden genişlik (50–1000 mm), pah/yarıçap ve ölçek (`Unit`, varsayılan `0.1`) desteği sunar[cite: 1].

* Ayırıcı (oran/kesir girişli), `TRAY-WEAK` (kırmızı), `TRAY-POWER` (yeşil) ve `TRAY-UPS` (eflatun) katmanları ile blok tabanlı çıktı üretir[cite: 1].

* `TRAY-AXIS` katmanındaki eksen çizgisi sayesinde güzergâh uçları (`TRAYLEN`), ara branşmanlar (`TRAYTEE`), T/çapraz kolları (`TRAYTEEEDIT`) ve revizyonlar (`TRAYEDIT`) yeniden oluşturulabilir[cite: 1].



### Kablo, Sembol ve Metraj (`ekablo.lsp` + `eyardimci.lsp`)

* `Q`, `L`, `O`, `A`, `S`, `H`, `M`, `T`, `K`, `E`, `Y`, `X`, `D` kablo sınıfları için katman ve çizgi tipi üretimi sağlar[cite: 2, 3].

* `EMETRAJ` fire yüzdesi ve hat başı iniş/çıkış payı ekleyerek komut satırı, tablo veya `;` ayraçlı CSV çıktısı verir[cite: 2].

* `EYUK` öznitelikli bloklardaki `PANO`, `LINYE` ve `GUC` değerlerini R/S/T fazlarına dengeler ve dengesizlik yüzdesini hesaplar[cite: 2].

* `EKONTROL` numarasız, mükerrer numaralı ve üst üste binen sembolleri `EK-KONTROL` katmanında işaretler[cite: 2].



### Toplu Yardımcı Komutlar

* `TOPLUYAZI`, `TOPLUSCALE` ve `OLCUYAZ` blok (`INSERT`) dâhil çeşitli geometrilerde sınırlayıcı kutu/merkez hesabı yapar[cite: 4, 5, 6].

* `TEXTSAY` boş veya yalnızca boşluk içeren metinleri raporlamada ayrı etiketler[cite: 7].



## Notlar ve Sınırlamalar

* `eyardimci.lsp` ve `yazıları say.lsp` COM/ActiveX çağrıları kullandığı için LT sürümlerinde kısıtlı çalışabilir[cite: 2, 7].

* `ekablo.lsp` çizgi tipi oluştururken geçici `.lin` dosyası yazar ve `_.UNDO` / `DYNMODE` sistem değişkenlerini geçici olarak değiştirir[cite: 3].

* `tray.lsp` içinde yalnızca `TRAY` ile üretilmiş ve eksen verisi ko

* runmuş hatlar tam run düzenlemeyi destekler[cite: 1].
