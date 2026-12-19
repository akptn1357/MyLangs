# MyLangs — Delphi VCL uygulamaları için çoklu dil bileşeni

MyLangs, Delphi VCL formlarındaki kullanıcıya görünen metinleri tek bir düzenleyicide yönetmenizi ve uygulama çalışırken dil değiştirmenizi sağlayan `TMyLangs` bileşenidir. Her dil için ayrı form tasarlamak yerine aynı formun Caption, Hint, Text, liste satırları ve koleksiyon metinlerine çeviri tanımlarsınız.

Çevirileri geliştirici girer. Bileşen; metinleri bulma, dillere göre saklama, seçilen dili uygulama ve tasarım sırasında bileşen adı değiştiğinde çevirileri yeni ada taşıma işlerini üstlenir. Örneğin `Button1.Caption` için girilmiş çeviriler, aynı butonun adı `btnKaydet` olduğunda korunur. Eski buton silinip aynı isimle başka bir buton oluşturulduğunda yeni nesne bu çevirileri devralmaz.

**Hedef ortam:** Windows VCL, Delphi 12 ve Delphi 13. Bileşen paleti: **MyComponents → TMyLangs**. Lisans: [MIT](LICENSE).

## Temel özellikler

- Formun ve doğrudan sahibi olduğu bileşenlerin çevrilebilir özelliklerini RTTI ile tarar.
- Dilleri sütunlar, özellik yollarını satırlar olarak gösterir; her satır için Active seçimi sunar.
- Dil ekleme, yeniden adlandırma ve silme işlemlerinde diğer dillerin verilerini korur.
- Düzenleyici her açıldığında yeni bileşenleri listeye alır, kaldırılan bileşenleri ayıklar ve mevcut çevirileri korur.
- IDE tasarım bildirimleriyle ad değişikliklerini MyLangs penceresi kapalıyken de izler.
- Çeviri ve takip bilgilerini DFM içinde saklar; düzenleyiciden MYL ve CSV dosyaları da üretir.
- DCU/DCP/BPL dosyalarını Delphi SDK'sına, platforma ve yapılandırmaya göre ayrı dizinlerde oluşturur.

## Kurulum

### CMD ile

Klasörü kalıcı bir konuma yerleştirin. Güncelleme yapıyorsanız kendi DFM/MYL dosyalarınızı yedekleyin ve paketin bütün dosya ve alt klasörlerini birlikte güncelleyin. Delphi IDE pencereleri kapalıyken:

```bat
_Kur.cmd
```

Komut önce paketleri derler, oluşan dosyaları ve BPL mimarisini doğrular; ardından uygun IDE kaydını ve Library Path/Browsing Path ayarlarını yapar. İşlem sonunda pencere açık kalır.

Tek desteklenen SDK varsa otomatik seçilir. RAD Studio komut istemindeki geçerli `BDS` ortamı da kullanılabilir. Birden fazla sürüm arasında açık seçim yapmak için:

```bat
_Kur.cmd -BdsRoot "C:\Program Files (x86)\Embarcadero\Studio\23.0"
_Kur.cmd -BdsRoot "C:\Program Files (x86)\Embarcadero\Studio\37.0"
```

İlk örnek Delphi 12, ikinci örnek Delphi 13 içindir; kendi kurulum konumunuza göre uyarlayın. Ortak BPL dizinine yazma izni yoksa yönetici yetkisi gerekebilir. IDE ayarları, komutu çalıştıran Windows kullanıcısına kaydedilir.

| Komut | İşlev |
|---|---|
| `_Kur.cmd` | Derler, doğrular, BPL dosyalarını yerleştirir ve IDE'ye kaydeder. |
| `_Derle.cmd` | Kurulum kaydını değiştirmeden paketleri ve DCU/DCP dosyalarını üretir. |
| `_Yollari-Ekle.cmd` | Seçilen SDK/platform için kütüphane ve kaynak gezinme yollarını ayarlar. |

Bu komutlarda `-BdsRoot`, `-Platform All/Win32/Win64` ve `-Config Release/Debug` kullanılabilir. Varsayılan hedefler Win32 ve Win64, yapılandırma Release'tir. Yalnızca yol değişikliği önizlemesi için `_Yollari-Ekle.cmd -WhatIf` kullanın. Kaynak güncellemesinden sonra yeniden derleme gerektiğinden kurulumda `-SkipBuild` kullanmayın.

### IDE içinden

1. Kullanmak istediğiniz Delphi IDE'sinde [MyLangs.groupproj](MyLangs.groupproj) dosyasını açın.
2. Release veya Debug yapılandırmasını ve IDE'nin yükleyebileceği paket mimarisini seçin.
3. Önce `MyLangs_RT`, ardından `MyLangs_DT` için Build uygulayın.
4. Yalnızca `MyLangs_DT` paketini Install edin. Runtime paketine ayrıca Install uygulanmaz.

32 bit IDE, Win32 tasarım BPL'si; 64 bit IDE, Win64 tasarım BPL'si yükler. Uygulamanın hedef mimarisi ayrı bir konudur: 32 bit Delphi IDE'sinde Win64 uygulama geliştirmek için Win64 runtime çıktısı da üretilebilir. Seçilen SDK'da Win64 `designide.dcp` yoksa CMD betiği Win64 tasarım paketini zorlamaz; Win64 runtime paketini üretir. Tasarım desteği varsa ilgili DT paketi de derlenir.

Delphi 13'e sabit bir `VER370` derleme engeli yoktur. Paket projeleri açıldıkları IDE'nin derleyicisini kullanır; CMD algılama ve kurulum desteği Delphi 12/13 için hazırlanmıştır.

## İlk kullanım

1. Formunuza paletten bir `TMyLangs` bırakın. Her formun çevirilerini kendi MyLangs bileşeniyle yönetmek uygundur.
2. Bileşene çift tıklayarak Settings düzenleyicisini açın.
3. Languages bölümünden dil adlarını ekleyin; örneğin `Turkish`, `English`.
4. Özellik satırlarına karşılık gelen dil sütunlarını doldurun. Active seçimi, satırın çalışma zamanı çeviri verisine aktarılıp aktarılmayacağını belirler.
5. Gerekirse Object Inspector'da `DefaultLanguage` seçin. Bu ad Languages listesinde bulunmalıdır.
6. MyLangs düzenleyicisinde Save Data, ardından Delphi'de Save All uygulayın.

Save Data ile MYL/CSV kopyası üretirken ilgili formun kaynak birimini açık ve kaydedilmiş tutun. Dosya konumu IDE'nin geçerli kaynak editöründen alınır. Runtime çevirilerini uygulamak için normal kullanımda harici MYL dosyasını kullanıcı bilgisayarına kopyalamak gerekmez; veri DFM içinde bulunur.

### Uygulama çalışırken dil değiştirme

```delphi
// Dil ve çeviri sütunları önceden MyLangs düzenleyicisinde tanımlanmış olmalıdır.
if not MyLangs1.ChangeLanguage('English') then
  ShowMessage('Dil uygulanamadı. Dil tanımını ve çeviri verisini kontrol edin.');
```

```delphi
// Varsayılan dili seçmek tek başına anlık dil değiştirme işlemi değildir.
MyLangs1.DefaultLanguage := 'Turkish';
MyLangs1.ChangeToDefaultLanguage;

// Tasarımdan alınan özgün metinleri yeniden uygula:
MyLangs1.ChangeLanguage('DefaultValue');
```

`DefaultValue`, özgün metin sütununu seçmek için kullanılan özel addır; yeni bir dil adı olarak eklemeyin. Varsayılan dil atanmışsa bileşenin runtime `Loaded` aşamasında otomatik uygulanır. `ChangeLanguage` çağrısı `DefaultLanguage` özelliğini değiştirmez.

Bir ComboBox ile seçim yapılacaksa seçimsiz durumu kontrol edin:

```delphi
procedure TForm1.ComboBox1Change(Sender: TObject);
begin
  if ComboBox1.ItemIndex < 0 then
    Exit;
  MyLangs1.ChangeLanguage(ComboBox1.Items[ComboBox1.ItemIndex]);
end;
```

ComboBox listesini `MyLangs1.Languages` üzerinden doldurabilirsiniz. Boş çeviri hücresinde o özelliğe atama yapılmaz; ekrandaki mevcut metin korunur. Böyle bir hücre otomatik olarak özgün metne dönüş anlamına gelmez.

## Teknik çalışma mantığı

### Runtime ve tasarım paketleri

| Birim/paket | Görev |
|---|---|
| [MyLangsRT.pas](MyLangsRT.pas), `MyLangs_RT` | Bileşen, veri akışı, sıkıştırma, dil seçimi ve özelliklere metin atama. Runtime paketi `rtl` ve `vcl` kullanır. |
| [uSettings.pas](uSettings.pas) | Özellik tarama, çeviri grid'i, yeniden eşleştirme, MYL/CSV kaydı ve runtime tablo üretimi. |
| [uLanguages.pas](uLanguages.pas), [uDataManipulation.pas](uDataManipulation.pas) | Dil sütunlarının yönetimi ve FireDAC JSON tablo dönüşümleri. |
| [uMyLangsDesignSync.pas](uMyLangsDesignSync.pas) | IDE bildirimleri, ad takibi, ertelenmiş eşitleme ve kayıt öncesi senkronizasyon. |
| [uMyLangsDTRegister.pas](uMyLangsDTRegister.pas), `MyLangs_DT` | Palet, bileşen/özellik editörleri ve tasarım zamanı kayıtları. |

FireDAC, SQLite LocalSQL ve DesignIntf/ToolsAPI tasarım paketine aittir. Runtime dil uygulaması FireDAC sorgusu veya IDE servisi çalıştırmaz. Uygulama runtime paketleriyle dağıtılıyorsa ilgili MyLangs_RT BPL'si ve bağımlılıkları aynı Delphi sürümü/mimarisiyle sağlanmalıdır; statik derleme farklı bir dağıtım tercihidir.

### Özellik taraması ve tablo modeli

Düzenleyici, `TRttiContext` ile okunabilir published özellikleri inceler. Yazılabilir metin özelliklerinden Caption, Hint ve adı Text ile bitenler toplanır. `TStrings` satırları ve `TCollection` öğelerinin uygun alt özellikleri yol ifadelerine dönüştürülür. Derinlik sınırı ve ziyaret edilen nesne listesi, döngülü nesne ilişkilerinde sınırsız dolaşmayı önler.

Örnek yollar:

```text
Form1.Caption
btnKaydet.Caption
Memo1.Lines[0]
ComboBox1.Items[0]
StatusBar1.Panels[0].Text
```

Düzenlenebilir veri bir FireDAC `TFDMemTable` tablosudur:

| Alan | Anlam |
|---|---|
| `rID` | Satır kimliği. |
| `Active` | Runtime dışa aktarım seçimi; `1` olan satırlar alınır. |
| `Property` | Bileşen/özellik yolu. |
| `DefaultValue` | Form taramasından alınan özgün metin. |
| `PropName`, `PropType`, `PropTypeKind` | Özellik adı ve RTTI tür bilgileri. |
| Her dil için ek sütun | O dile ait çeviri. |

Her açılışta güncel özellik listesi yeniden oluşturulur; eski satırlar özellik yoluyla eşleştirilerek çeviriler ve Active seçimleri korunur. Silinen özellikler yeni listede yer almaz. Yeniden adlandırılmış bileşenlerde önce referans eşleştirmesiyle yollar düzeltilir. Dil şeması dönüşümleri ayrı tablolar üzerinde yapılır; bir açık sorgunun kaynak tablosu işlem sırasında boşaltılmaz.

Runtime tablo üretimi, verilen veri kümesinden doğrudan okur. Grid'e bağlı sorgunun SQL'i veya alan nesneleri değiştirilmez; kaynak satır konumu geri yüklenir. Yenilemede önceki JSON metninin sahipliği yerel bir snapshot ile korunur; alan değiştirildikten sonra serbest bırakılmış eski metin karşılaştırılmaz.

### DFM ve harici dosyalar

| Saklama alanı | İçerik |
|---|---|
| DFM `ComponentBindings` | Takip edilen gerçek bileşen referansları ve son bilinen adları. |
| DFM `TranslationTable` | Düzenlenebilir tablonun JSON metni; Active olmayan kayıtlar da korunur. |
| DFM `Data` | Dil uygulaması için hazırlanan sıkıştırılmış runtime tablo. |
| `*.MYL` | FireDAC JSON biçimindeki düzenlenebilir tablo kopyası. |
| `*.CSV` | Tabloyu incelemek/aktarmak için üretilen metin kopyası. |

Runtime tablo başlığı `Property`, `DefaultValue` ve dil adlarından oluşur. Hücreler `Delimiter` ile ayrılır; varsayılan ayırıcı `^@~` değeridir. Metin UTF-8'e çevrilip zlib ile sıkıştırılarak içeride hex biçiminde tutulur. Eski DFM uyumluluğu için `Data` yazılırken bu hex metni tekrar sıkıştırılıp binary property olarak saklanır. Okuma ters işlemlerle runtime tabloyu geri üretir.

Public `CompressedData` özelliğinin getter/setter değeri açılmış tablo **metnidir**; sıkıştırma bileşenin içinde yapılır. `MemTableData` düzenlenebilir JSON'u taşır. Bu alanlar, sıradan dil seçimi için doğrudan değiştirilmek zorunda değildir.

MYL/CSV adları, sahibi form sınıfının birim adı ve MyLangs bileşen adından oluşturulur; örneğin `uMain_MyLangs1.MYL`. Bunları formun kaynaklarıyla birlikte koruyun. Otomatik ad eşitlemesi DFM'deki veriyi günceller; harici MYL/CSV dosyalarının üzerine kendiliğinden yazmaz. Harici kopyaları yenilemek için Save Data kullanılır. Birim/dosya adı veya konumu değişiklikleri harici dosyalara ayrıca yansıtılmalıdır.

### Bileşen adı değişikliklerinin otomatik takibi

Takip, Caption benzerliğine veya eski/yeni isim tahminine dayanmaz. `TMyLangsBinding`, bileşenin kendisini ve `LastName` değerini tutar. DFM yeniden okunurken Delphi'nin bileşen referansı çözümlemesi bu bağları tekrar kurar. Böylece süreç içindeki nesne adreslerinin değişmesi takip bilgisini tek başına kaybettirmez.

1. Tasarım paketindeki `IDesignNotification` gözlemcisi, tasarımcı açılışı ve değişiklik bildirimlerini alır.
2. Bildirim çağrısı içinde nesne listesini taramak yerine işi kuyruğa ekler; yaklaşık 50 ms aralıklı VCL zamanlayıcısı ana iş parçacığında işler.
3. Referans aynı, isim farklıysa ilgili yol önekleri runtime verisinde ve düzenlenebilir tabloda güncellenir. Dil hücreleri ve Active değeri korunur.
4. Silmede `TComponent.Notification(opRemove)` referansı boşaltır. Aynı ada sahip yeni bir nesne farklı referans olduğundan eski çeviriler ona bağlanmaz.
5. Yeniden giriş koruması ve editör güncelleme sayacı, tarama sırasında eşitlemenin tekrar başlamasını engeller. Kapanan tasarımcının bekleyen işi iptal edilir.
6. Form zamanlayıcı çalışmadan kaydedilirse `DefineProperties` öncesindeki hazırlık kancası eşitlemeyi tamamlar. Normal Delphi Save/Save All yeterlidir.

Ad takibi için her değişiklikten sonra MyLangs penceresini açmanız gerekmez. Yeni eklenen bileşenlerin çevrilecek özelliklerini görmek ve çeviri girmek için düzenleyiciyi açın. Çok eski, yalnızca MYL dosyası kullanan formlarda geçiş sırasında bir kez veriyi düzenleyicide yükleyip kaydetmek ve formu kaydetmek gerekir. Takip kaydı oluşmadan önce yapılmış ad değişiklikleri kesin olarak tahmin edilemez.

### Runtime'da dilin uygulanması

`ChangeLanguage`, dili Languages listesindeki sütunla eşleştirir, sıkıştırılmış tabloyu açar ve satırların sütun sayısını atama öncesinde doğrular. Yolun ilk bileşenini sahibi formda/bileşen listesinde, gerekirse Application üzerinde arar. RTTI ile alt nesnelere ilerler; indeksli `TStrings` ve `TCollection` yollarını çözer; yazılabilir hedefe metin atar.

Bilinmeyen dil, boş veri/ayırıcı veya eksik sütunlu satır için `False` dönebilir. Geçersiz özellik, indeks veya salt okunur hedef gibi RTTI hataları istisna üretebilir. `True` sonucu uygulamadaki her hedefin bulunduğunu garanti etmez: bulunamayan kök bileşen atlanır. Bütün atamalar için genel bir geri alma işlemi yoktur.

## Çıktı dizinleri ve proje yapısı

```text
MyLangs/
  _Kur.cmd, _Derle.cmd, _Yollari-Ekle.cmd
  MyLangs.groupproj
  MyLangs_RT.dpk / .dproj
  MyLangs_DT.dpk / .dproj
  *.pas, *.dfm, *.res             Bileşen ve editör kaynakları
  Setup/Delphi/                  Genel kurulum/derleme betikleri
  Lib/Studio23.0/Win32|Win64/Release|Debug/
  Lib/Studio37.0/Win32|Win64/Release|Debug/
  Bin/Studio23.0/Win32|Win64/Release|Debug/
  Bin/Studio37.0/Win32|Win64/Release|Debug/
  Demo/                          Örnek uygulama
  Tests/                         Çalışma testleri
  Build/                         Gerektiğinde oluşan günlük/test/yedek dizinleri
```

`Studio23.0`, Delphi 12 SDK'sını; `Studio37.0`, Delphi 13 SDK'sını belirtir. DCU ve DCP dosyaları Lib, CMD ile üretilen BPL hazırlama dosyaları Bin altına çıkar. IDE'den BPL derlemesi seçilen SDK'nın ortak BPL klasörünü kullanır. IDE'de Base seçilirse çıktı dizininin son kısmı Base olabilir; normal kullanımda Release/Debug seçin.

Delphi sürümleri veya Win32/Win64 arasında DCU/BPL paylaşmayın. Ana kaynak klasöründe eski DCU tutmak gerekmez. Build altındaki günlük ve yedekler çalışmanın kaynağı değildir; gerekli dizinler betikler tarafından yeniden oluşturulur. Build silinirse eski kurulum geri dönüş yedekleri de silinir.

## Kapsam ve mevcut sınırlar

- Tarama ve kimlik takibi, MyLangs sahibi form ve doğrudan onun sahip olduğu bileşenler içindir. Bağımsız frame düzenlemeleri, başka forma kopyalama ve dışarıdan DFM düzenleme aynı garantinin kapsamında değildir.
- Tasarım bildirimleri runtime'da kodla yapılan Name değişikliklerini izleyen bir servis değildir.
- Koleksiyon/string listesi yolları indeks içerir. Satırların yeniden sıralanmasının semantik olarak takip edildiği varsayılmamalıdır.
- Yeni dil alanları `ftWideString(100)`, özgün metin ve yol alanları 300 karakterlik tanımlarla oluşturulur. Uzun metin ihtiyacında tablo şemasını ayrıca değerlendirin.
- Hücrelerde Delimiter'ın kendisi veya satır sonu bulunması mevcut tablo biçiminde desteklenmez; dışa aktarım açık hata verir. Memo metinleri ayrı `Lines[n]` satırlarıyla yönetilebilir.
- Dil adlarında boş değer, metadata adları, kontrol karakterleri, çift tırnak ve iki nokta reddedilir; düzenleyici ayrıca ayırıcı kullanımını ve tekrar eden adları denetler.
- Harici MYL dosyasını elle içe aktarmak açık bir veri değiştirme işlemidir. Eski bir kopyayı içe aktarmadan önce güncel form/veriyi yedekleyin.

## Testler ve sorun giderme

```powershell
powershell -NoProfile -ExecutionPolicy Bypass -File .\Tests\Run-Tests.ps1 -BdsRoot "C:\Program Files (x86)\Embarcadero\Studio\23.0"
```

Beş program her seçilen mimaride derlenip çalışır: RuntimeTests, DataTests, EditorTests, DemoTests ve NotificationTests. Çıktılar `Build\Tests` altındadır. `Tests\Stubs` yalnızca testlerin kontrollü IDE arayüzleridir; üretim Library Path'ine eklemeyin.

Doğrulanan kapsam: Delphi 12 ile Win32 runtime/tasarım ve Win64 runtime paket derlemeleri; beş programın iki mimaride toplam on başarılı çalıştırması. Unicode, büyük veri, 300 dil, DFM/MYL, ad takası, silme/yeniden oluşturma, bildirim yeniden girişi, anında kayıt, metin yaşam süresi ve açık grid çizimi sınandı. Kullanıcı ayrıca kendi ortamında ad taşıma ve aynı adla yeniden oluşturulan bileşenin çeviri devralmaması senaryolarını doğruladı.

Delphi 13 desteği aynı projelerde korunur; geliştirme bilgisayarında Delphi 13 IDE yüklemesi/derlemesi ayrıca doğrulanmadı. Kontrollü test bildirimleri gerçek IDE kullanımının tümünü temsil etmez.

| Konum | İçerik |
|---|---|
| `Build\Setup\Logs` | Son CMD derleme/kurulum işleminin günlüğü. |
| `Build\Studio23.0\Logs` veya `Build\Studio37.0\Logs` | Paket bazında derleme günlükleri. |
| Aynı SDK'nın `InstallBackup` / `PathBackup` dizinleri | Önceki BPL/kayıt defteri ve yol ayarı yedekleri. |
| `%TEMP%\MyLangs-Editor-error.log` | Editör hatasında son aşama ve ilgili özellik yolu. |

Sorun bildirirken Delphi sürümü, IDE mimarisi, hedef platform/yapılandırma, uygulanan işlem ve günlüğün son tarihli satırlarını ekleyin.

## Lisans ve geliştirme notu

Proje [MIT lisansıyla](LICENSE) dağıtılır. Lisans dosyasındaki yazar ve telif bildirimi korunur. Önceki geliştirici notuna göre projede yapay zekâ araçlarından ve Stack Overflow'daki yanıtlardan yararlanılmıştır.

## Ekran görüntüleri

![image](https://github.com/user-attachments/assets/6df11289-d430-42b7-93b7-a4301343bce0)

![image](https://github.com/user-attachments/assets/235d4fc0-9530-4b35-b490-00607545899a)

![image](https://github.com/user-attachments/assets/e546bacc-eae7-4000-8c88-3f8d9e6e8a64)

![image](https://github.com/user-attachments/assets/b470bab1-2e7d-486b-881e-f1d3c6d453ee)

![image](https://github.com/user-attachments/assets/1589ab5a-17fe-4247-9995-be4dd0bf8ce8)

![image](https://github.com/user-attachments/assets/ef207279-e84f-4548-86f3-9ec6cdb7996c)
