# AutoCAD Elektrik & Teknik Çizim AutoLISP Araçları



AutoCAD ortamında elektrik projelendirme, kablo tavası çizimi, pano ve trafo köşkü yerleşimi, hat/sembol yönetimi, metraj, yükleme cetveli ve toplu düzenleme iş akışlarını hızlandırmak için hazırlanmış açık kaynaklı AutoLISP rutinleri koleksiyonudur[cite: 1, 2, 3, 4, 5, 6, 7, 8, 9].



## İçerik



| Dosya | Komutlar | Açıklama | Bağımlılık / Uyumluluk |

| :--- | :--- | :--- | :--- |

| `tray.lsp` | `TRAY`, `TRAYPIECE`, `TRAYCUSTOM`, `TRAYLEN`, `TRAYTEE`, `TRAYTEEEDIT`, `TRAYEDIT`, `TRAYTYPE` *(eski adlar: `TAVA`, `TAVAPARCA`, `TAVAOZEL`, `TAVARENK`)* | mm tabanlı delikli kablo tavası çizimi, blok üretimi, eksen çizgisi (`TRAY-AXIS`) üzerinden düzenleme, dirsek/T/çapraz/redüksiyon/iniş-çıkış parçaları ve katman renklendirme | AutoLISP; UCS dünya XY düzlemine paralel olmalı[cite: 1] |

| `ekablo.lsp` | `EKABLO`, `EMULTI` | Tekli ve paralel çoklu kablo çizimi, özel çizgi tipleri (`EK2_*`), duvar/Xref boyunca ofsetli güzergâh oluşturma | `eyardimci.lsp` ile birlikte kullanılır[cite: 2, 3] |

| `eyardimci.lsp` | `ENUM`, `EYUK`, `EKONTROL`, `EMETRAJ`, `ECINS`, `ECEVIR`, `EGOSTER`, `ELEJANT`, `EKATMAN`, `ESEM`, `EDIZ`, `EOLCEK`, `EALTLIK`, `EYARDIM` | Metraj (CSV/tablo/fire/iniş-çıkış payı), önekli/otomatik numaralandırma, 3 faz yük dengeleme ve CSV çıktısı, hata kontrolü, sembol yerleştirme | Önce `ekablo.lsp` yüklenmeli; Visual LISP / ActiveX (`vl-load-com`)[cite: 2] |

| `kosk.lsp` | `KOSK` | Trafo köşkü çizim aracı: yerleşim planı, ön/yan görünüşler, A-A kesiti, hücre ön görünüşleri, topraklama planı ve tek hat şeması (`kosk_ornek.csv` ile CSV destekli) | AutoLISP; birim: mm, CSV ayırıcı: `;`[cite: 8] |

| `elektrik pano.lsp` | `PANO`, `PANOEKLE`, `PANODIZ`, `PANORAPOR` | Pano iç yerleşim taslağı: elle veya CSV (`pano_ornek.csv`) ile şalt cihazı girişi, DIN ray ve delikli kablo kanalı dizimi, sonradan parça ekleme/yeniden dizme ve malzeme listesi | Visual LISP / ActiveX (`vl-load-com`); birim: mm[cite: 9] |

| `toplu yazı yaz.lsp` | `TOPLUYAZI` | Seçili nesnelerin merkezine veya tıklanan noktalara sabit ya da artan numaralı metin ekleme | AutoCAD 2021 ve LT uyumlu (ActiveX gerektirmez)[cite: 4] |

| `toplu scale.lsp` | `TOPLUSCALE` | Seçili nesneleri kendi merkezlerine veya ortak noktaya göre çarpan/referans ile ölçekleme (isteğe bağlı eskiyi silme) | AutoCAD 2021 uyumlu (ActiveX gerektirmez)[cite: 5] |

| `en boy yaz.lsp` | `OLCUYAZ` | Seçili nesnelerin sınırlayıcı kutu (bounding box) ölçüsünü `GENİŞLİKxYÜKSEKLİK-Etiket` formatında merkezine yazma | AutoCAD 2021 ve LT uyumlu (ActiveX gerektirmez)[cite: 6] |

| `yazıları say.lsp` | `TEXTSAY` | Seçilen `TEXT` / `MTEXT` nesnelerini benzersiz içeriklerine göre sayıp metin ekranında listeleme | Visual LISP / ActiveX (`vl-load-com`)[cite: 7] |



## Kurulum ve Yükleme



1. Depodaki `.lsp` dosyalarını yerel bir klasöre indirin (repo içinde boşluksuz dosya adları kullanmanız önerilir, örn. `elektrik-pano.lsp`, `toplu-yazi-yaz.lsp`).

2. AutoCAD komut satırında `APPLOAD` çalıştırın ve kullanacağınız dosyaları yükleyin[cite: 3].

3. Kablo ve metraj iş akışı için yükleme sırasına dikkat edin:

   1. `ekablo.lsp`[cite: 2, 3]

   2. `eyardimci.lsp`[cite: 2]



## Öne Çıkan Özellikler



### Trafo Köşkü (`kosk.lsp`)

* Hazır modeller (`Model`), prefabrik köşk tipleri (`Prefab`), CSV içe/dışa aktarma (`kosk_ornek.csv`) veya elle giriş seçenekleri sunar[cite: 8].

* Tek komutla yerleşim planı, ön/yan görünüşler, OG bölümü A-A kesiti, hücre ön görünüşleri, topraklama planı/kazık detayı ve tek hat şeması üretir[cite: 8].

* Koridor yetersizliği, trafo sığmama ve yetersiz köşk uzunluğu gibi durumlarda çizim üzerinde ve komut satırında uyarı verir[cite: 8].



### Pano İç Yerleşim (`elektrik pano.lsp`)

* `Anasalter`, `Parafudr`, `Kacak`, `Sigorta`, `Kontaktor`, `Role` ve `Diger` cihazlarını `PNL2_*` blokları olarak renklendirilmiş ön görünüşleriyle oluşturur[cite: 9].

* `Standart` ve `Kompakt` yerleşim modlarıyla 35 mm DIN ray, delikli kablo kanalı ve yedeklilik yüzdesi hesabını otomatik yapar[cite: 9].

* `PANOEKLE` ve `PANODIZ` ile mevcut panoya sonradan parça ekleyip tüm panoyu yeniden dizilebilir, `PANORAPOR` ile malzeme listesi alınabilir[cite: 9].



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



## Katkıda Bulunma ve Özgür Kullanım



Bu depodaki tüm araçlar **herkese açıktır**. İsteyen herkes kodu dilediği gibi kullanabilir, değiştirebilir, geliştirebilir, kendi proje standartlarına göre uyarlayabilir ve yeniden paylaşabilir. Hata düzeltmeleri, yeni komutlar ve iyileştirmelerle herkesin bu araçları daha da mükemmelleştirmesi memnuniyetle karşılanır — Pull Request (PR) gönderebilir veya kendi fork'unuz üzerinden geliştirmeye devam edebilirsiniz.



## Notlar ve Sınırlamalar

* `kosk.lsp` ve `elektrik pano.lsp` içindeki model, cihaz ölçüleri ve tipler **örnek değerlerdir** (resmî TEDAŞ tip projesi değildir); uygulama öncesinde imalatçı katalogları, şartname ve yönetmeliklere göre doğrulanmalıdır[cite: 8, 9].

* `eyardimci.lsp`, `elektrik pano.lsp` ve `yazıları say.lsp` COM/ActiveX çağrıları (`vl-load-com`) kullandığı için LT sürümlerinde kısıtlı çalışabilir[cite: 2, 7, 9].

* `ekablo.lsp` çizgi tipi oluştururken geçici `.lin` dosyası yazar ve `_.UNDO` / `DYNMODE` sistem değişkenlerini geçici olarak değiştirir[cite: 3].

* `tray.lsp` içinde yalnızca `TRAY` ile üretilmiş ve eksen verisi korunm

* uş hatlar tam run düzenlemeyi destekler[cite: 1].
