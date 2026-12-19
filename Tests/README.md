# MyLangs çalışma testleri

Projenin ana klasöründe aşağıdaki komutu çalıştırın:

```powershell
powershell -NoProfile -ExecutionPolicy Bypass -File .\Tests\Run-Tests.ps1 -BdsRoot "C:\Program Files (x86)\Embarcadero\Studio\23.0"
```

Örnekte Delphi 12 SDK'sı seçilir. Delphi 13 için kendi Studio\37.0 konumunuzu kullanın. Tek bir desteklenen SDK varsa -BdsRoot olmadan otomatik seçim de yapılabilir. Tek mimari için -Platform Win32 veya -Platform Win64 ekleyin; varsayılan iki mimaridir.

| Program | Kapsam |
|---|---|
| RuntimeTests | Unicode, özellik yolları, string listeleri/koleksiyonlar, büyük tablolar, DFM ve eski Data biçimi. |
| DataTests | Gerçek FireDAC ile dil ekleme/adlandırma/silme, NULL ve kimliklerin korunması, 300 dil. |
| EditorTests | Gerçek VCL/FireDAC editörleri, TreeView/grid, yeniden okuma, MYL/CSV, kalıcı ad takibi ve metin yaşam süresi regresyonu. |
| DemoTests | Özgün demo DFM'si, bütün diller ve seçimsiz arayüz olayları. |
| NotificationTests | MyLangs penceresi açılmadan tasarım bildirimleri, ad taşıma, silme/yeniden oluşturma, ertelenmiş eşitleme ve anında DFM kaydı. |

Beş program her seçilen mimaride derlenip çalışır. Hata olursa betik durur. Çıktılar ve günlükler Build\Tests altında platforma/programa göre ayrılır. IDE kurulumu veya paket kaydı yapılmaz.

Stubs klasörü yalnızca konsol testlerinin kontrollü IDE servis arayüzlerini içerir. Delphi Library Path'e veya üretim paketlerinin arama yoluna eklemeyin. VCL ve FireDAC işlemleri gerçektir; üretim tasarım paketi Embarcadero'nun gerçek DesignIntf/ToolsAPI birimleriyle derlenir.

Delphi 12 (derleyici 36.0) ile beş programın Win32/Win64 üzerinde toplam on çalıştırması geçti. Delphi 13'te gerçek IDE yükleme ve bildirim akışı geliştirme bilgisayarında ayrıca doğrulanmadı. Kullanıcı kendi ortamında otomatik ad taşıma ve aynı adla yeniden oluşturulan bileşenin eski çevirileri devralmaması senaryolarını doğruladı.

Genel kurulum, kullanım ve mimari açıklaması için [ana README](../README.md) dosyasına bakın.
