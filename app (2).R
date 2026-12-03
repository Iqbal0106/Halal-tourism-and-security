# Dashboard "Tourism & Security": sidebar menu A-E, headbar berbeda (Panduan, Sumber Data, Tentang),
# 5 bahasa, UI/UX baru.
# Catatan: butuh R >= 4.0 (sintaks raw string r"---(...)---").
# Simpan file ini dengan encoding UTF-8 (ada teks Arab dan Spanyol/Portugis).
paket <- c("shiny","shinydashboard","plotly","DT","dplyr","WDI","jsonlite")
baru <- paket[!paket %in% rownames(installed.packages())]
if (length(baru)) install.packages(baru)

library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(dplyr)
suppressPackageStartupMessages(library(WDI))

negara_list <- c("Kolombia", "Afrika Selatan", "Brasil", "Mesir")
palet <- c("Kolombia" = "#F59E0B", "Afrika Selatan" = "#14B8A6",
           "Brasil" = "#6366F1", "Mesir" = "#EF4444")

# URL web "SafarSafe Guide". Isi setelah web selesai dibuat (mis. "https://..."); kosongkan bila belum ada.
WEB_GUIDE_URL <- ""
# Nama kerja merek (cek domain, media sosial, dan merek dagang sebelum dipakai publik).
BRAND_A <- "Safar"
BRAND_B <- "Safe"
BRAND   <- paste0(BRAND_A, BRAND_B)

# ---- Data -----------------------------------------------------------
kolom_p <- c("negara","tahun","arrivals","receipts","tourism_gdp_pct",
             "tourism_growth","homicide_rate","homicide_count",
             "political_stability","gdp_growth","gdp_per_capita",
             "air_passengers","internet_users","hospital_beds","mobile_subs",
             "electricity_access","water_access")

# (1) Data pariwisata, keamanan, ekonomi: diunduh otomatis dari World Bank
iso <- c("COL", "ZAF", "BRA", "EGY")

# Unduh satu indikator; coba beberapa kode berurutan, kembalikan NULL bila gagal
ambil_satu <- function(kode, nama, mulai, selesai) {
  for (k in kode) {
    r <- tryCatch(suppressWarnings(
      WDI::WDI(country = iso, indicator = setNames(k, nama), start = mulai, end = selesai)),
      error = function(e) NULL)
    if (!is.null(r) && nama %in% names(r)) return(r[, c("iso3c", "year", nama)])
  }
  NULL
}

# Cadangan untuk Political Stability: API World Bank sumber WGI (source=3)
ambil_wgi <- function(mulai, selesai) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) return(NULL)
  url <- paste0("https://api.worldbank.org/v2/country/", paste(iso, collapse = ";"),
                "/indicator/PV.EST?source=3&format=json&per_page=1000&date=", mulai, ":", selesai)
  r <- tryCatch(jsonlite::fromJSON(url), error = function(e) NULL)
  if (is.null(r) || length(r) < 2 || !is.data.frame(r[[2]])) return(NULL)
  d <- r[[2]]
  data.frame(iso3c = d$countryiso3code, year = as.integer(d$date),
             political_stability = as.numeric(d$value))
}

ambil_data <- function(mulai = 2015, selesai = 2025) {
  daftar <- list(
    arrivals_raw  = "ST.INT.ARVL",
    receipts_raw  = "ST.INT.RCPT.CD",
    gdp_usd       = "NY.GDP.MKTP.CD",
    homicide_rate = "VC.IHR.PSRC.P5",
    populasi      = "SP.POP.TOTL",
    gdp_growth    = "NY.GDP.MKTP.KD.ZG",
    gdp_per_capita = "NY.GDP.PCAP.CD",
    political_stability = c("PV.EST", "GOV_WGI_PV.EST"),
    air_raw           = "IS.AIR.PSGR",
    internet_users    = "IT.NET.USER.ZS",
    hospital_beds     = "SH.MED.BEDS.ZS",
    mobile_subs       = "IT.CEL.SETS.P2",
    electricity_access = "EG.ELC.ACCS.ZS",
    water_access      = "SH.H2O.BASW.ZS")
  
  dasar <- expand.grid(iso3c = iso, year = (mulai - 1):selesai, stringsAsFactors = FALSE)
  gagal <- character(0)
  for (nama in names(daftar)) {
    r <- ambil_satu(daftar[[nama]], nama, mulai - 1, selesai)
    if (is.null(r) && nama == "political_stability") r <- ambil_wgi(mulai - 1, selesai)
    if (is.null(r)) { gagal <- c(gagal, nama); dasar[[nama]] <- NA_real_
    } else dasar <- left_join(dasar, r, by = c("iso3c", "year"))
  }
  if (length(gagal))
    message("Indikator gagal diunduh (kolom dikosongkan): ", paste(gagal, collapse = ", "))
  
  nama_neg <- c(COL = "Kolombia", ZAF = "Afrika Selatan", BRA = "Brasil", EGY = "Mesir")
  d <- dasar %>%
    mutate(negara = unname(nama_neg[iso3c])) %>%
    arrange(negara, year) %>% group_by(negara) %>%
    mutate(arrivals = arrivals_raw / 1e6,
           receipts = receipts_raw / 1e9,
           tourism_gdp_pct = receipts_raw / gdp_usd * 100,
           tourism_growth = (arrivals_raw / lag(arrivals_raw) - 1) * 100,
           homicide_count = round(homicide_rate * populasi / 1e5),
           air_passengers = air_raw / 1e6) %>%
    ungroup() %>% filter(year >= mulai) %>%
    transmute(negara, tahun = year, arrivals, receipts, tourism_gdp_pct,
              tourism_growth, homicide_rate, homicide_count, political_stability,
              gdp_growth, gdp_per_capita,
              air_passengers, internet_users, hospital_beds, mobile_subs,
              electricity_access, water_access)
  d
}

# Cache lokal (cache_wb.rds): dipakai bila unduhan gagal atau masih baru (< 7 hari),
# supaya dashboard tetap jalan offline dan cepat dibuka. Sertakan file ini saat submit.
cache_file <- file.path(getwd(), "cache_wb.rds")
isi_data <- function(x) sum(!is.na(x[, setdiff(names(x), c("negara", "tahun"))]))
d_lama <- if (file.exists(cache_file)) tryCatch(readRDS(cache_file), error = function(e) NULL) else NULL
cache_segar <- !is.null(d_lama) &&
  as.numeric(difftime(Sys.time(), file.mtime(cache_file), units = "days")) < 7
data_p <- if (cache_segar) d_lama else {
  d_baru <- tryCatch(ambil_data(), error = function(e) { message("Unduhan gagal: ", conditionMessage(e)); NULL })
  if (!is.null(d_baru) && (is.null(d_lama) || isi_data(d_baru) >= isi_data(d_lama))) {
    try(saveRDS(d_baru, cache_file), silent = TRUE)
    d_baru
  } else if (!is.null(d_lama)) {
    message("Memakai cache lokal: ", cache_file)
    d_lama
  } else d_baru
}
if (is.null(data_p)) {
  data_p <- setNames(data.frame(matrix(ncol = length(kolom_p), nrow = 0)), kolom_p)
}
for (k in setdiff(kolom_p, "negara")) data_p[[k]] <- suppressWarnings(as.numeric(data_p[[k]]))
ada_p <- nrow(data_p) > 0 &&
  any(!is.na(data_p[, setdiff(kolom_p, c("negara", "tahun"))]))

# (2) Skor GMTI (Mastercard-CrescentRating, crescentrating.com/insights/gmti, diakses 27 Nov 2026)
#     dan Travel Advisory (US State Dept): tertanam. Tidak ada edisi 2020.
#     Afrika Selatan: hanya 2018, 2025, 2026 yang ditemukan; pilar 2026 belum ditemukan.
data_g <- read.csv(text = r"---(negara,tahun,skor,peringkat,akses,komunikasi,lingkungan,layanan
Mesir,2015,62.3,16,,,,
Mesir,2016,63.1,17,,,,
Mesir,2017,64.1,14,,,,
Mesir,2018,60,15,,,,
Mesir,2019,61.3,14,,,,
Mesir,2021,66,12,,,,
Mesir,2022,61,12,,,,
Mesir,2023,65,9,,,,
Mesir,2024,65,12,,,,
Mesir,2025,70,12,,,,
Mesir,2026,71,13,66,55,61,81
Afrika Selatan,2018,47.7,,,,,
Afrika Selatan,2025,52,38,,,,
Afrika Selatan,2026,52,39,,,,
Brasil,2015,29.8,86,,,,
Brasil,2016,33.8,96,,,,
Brasil,2017,34.2,96,,,,
Brasil,2018,28.9,107,,,,
Brasil,2019,30.3,100,,,,
Brasil,2021,30,111,,,,
Brasil,2022,29,93,,,,
Brasil,2023,32,96,,,,
Brasil,2024,33,122,,,,
Brasil,2025,37,114,,,,
Brasil,2026,37,106,42,7,64,26
Kolombia,2015,24.4,99,,,,
Kolombia,2016,27.1,125,,,,
Kolombia,2017,27.3,129,,,,
Kolombia,2018,25.9,125,,,,
Kolombia,2019,28.5,114,,,,
Kolombia,2021,29,121,,,,
Kolombia,2022,26,123,,,,
Kolombia,2023,29,119,,,,
Kolombia,2024,34,114,,,,
Kolombia,2025,38,109,,,,
Kolombia,2026,36,115,46,5,65,23)---", stringsAsFactors = FALSE)
data_a <- read.csv(text = r"---(negara,level,tanggal_terbit,catatan,sumber
Kolombia,3,2026-03-31,"Reconsider travel: unrest, crime, kidnapping, terrorism, natural disaster",travel.state.gov
Brasil,2,2026-08-31,"Exercise increased caution: crime, kidnapping",travel.state.gov
Mesir,2,2025-07-15,"Exercise increased caution: terrorism, crime, health, other",travel.state.gov
Afrika Selatan,2,,Exercise increased caution (level dari daftar Newsweek April 2026; tanggal terbit belum diverifikasi),newsweek.com / travel.state.gov)---", stringsAsFactors = FALSE)

th_min <- if (ada_p) min(data_p$tahun, na.rm = TRUE) else 2015
th_max <- if (ada_p) max(data_p$tahun, na.rm = TRUE) else 2025

# ---- Fasilitas yang dilaporkan sumber (kode, diterjemahkan di server) ----
# (jumlah berbeda-beda antarsumber, jangan dijumlahkan)
data_lap <- data.frame(
  loc = c(rep("bra", 4), rep("cpt", 3)),
  fac = c(rep("m", 4), "m", "m", "mbk"),
  cnt = c("40", "115", "127", "151", "100", "150+", "9"),
  src = c("s1", "s2", "s3", "s4", "s5", "s6", "s7"),
  stringsAsFactors = FALSE)

# ---- Terjemahan: 5 bahasa --------------------------------------------------
LANG_CHOICES <- c("Bahasa Indonesia" = "id", "English" = "en", "Español" = "es",
                  "Português" = "pt", "العربية" = "ar")
LANG_CODES <- unname(LANG_CHOICES)
L5 <- function(id, en, es, pt, ar) c(id = id, en = en, es = es, pt = pt, ar = ar)

NEG <- list(
  "Kolombia"       = L5("Kolombia", "Colombia", "Colombia", "Colômbia", "كولومبيا"),
  "Afrika Selatan" = L5("Afrika Selatan", "South Africa", "Sudáfrica", "África do Sul", "جنوب أفريقيا"),
  "Brasil"         = L5("Brasil", "Brazil", "Brasil", "Brasil", "البرازيل"),
  "Mesir"          = L5("Mesir", "Egypt", "Egipto", "Egito", "مصر"))

K <- list(
  # ---- fitur tambahan ----
  # ---- menu Peluang Usaha ----
  nav_opp        = L5("Peluang Usaha", "Business Opportunity", "Oportunidad de negocio", "Oportunidade de negócio", "فرص الأعمال"),
  sub_opp        = L5("Dari usaha ke bukti data: apa yang dibangun, untuk siapa, dan apa yang perlu dibuktikan sebelum berinvestasi.",
                      "From the business to the evidence: what is being built, for whom, and what must be proven before investing.",
                      "Del negocio a la evidencia: qué se construye, para quién y qué hay que demostrar antes de invertir.",
                      "Do negócio à evidência: o que está sendo construído, para quem e o que precisa ser comprovado antes de investir.",
                      "من فكرة المشروع إلى الأدلة: ما الذي يُبنى، ولمن، وما الذي ينبغي إثباته قبل الاستثمار."),
  opp_hyp        = L5("Catatan: ini analisis awal berbasis indikator dashboard (hipotesis), bukan studi kelayakan.",
                      "Note: this is a preliminary analysis based on the dashboard indicators (a hypothesis), not a feasibility study.",
                      "Nota: es un análisis preliminar basado en los indicadores del panel (una hipótesis), no un estudio de viabilidad.",
                      "Nota: esta é uma análise preliminar baseada nos indicadores do painel (uma hipótese), não um estudo de viabilidade.",
                      "ملاحظة: هذا تحليل أولي مبني على مؤشرات لوحة المعلومات (فرضية) وليس دراسة جدوى."),
  opp_need       = L5("Yang masih perlu dilengkapi sebelum diputuskan: ukuran pasar wisatawan Muslim, harga paket pembanding, dan biaya operasional.",
                      "Still needed before deciding: Muslim-traveller market size, comparable package prices and operating costs.",
                      "Falta completar antes de decidir: tamaño del mercado de viajeros musulmanes, precios de paquetes comparables y costos operativos.",
                      "Ainda é preciso completar antes de decidir: tamanho do mercado de viajantes muçulmanos, preços de pacotes comparáveis e custos operacionais.",
                      "ما يلزم استكماله قبل اتخاذ القرار: حجم سوق المسافرين المسلمين، وأسعار الباقات المماثلة، والتكاليف التشغيلية."),
  # ---- Peluang Usaha: SafarSafe (usaha dulu, baru bukti data) ----
  sf_tag         = L5("Perjalanan halal, aman, dan terpetakan", "Halal, safe and mapped travel", "Viajes halal, seguros y mapeados",
                      "Viagens halal, seguras e mapeadas", "سفر حلال وآمن وموثّق على الخريطة"),
  sf_one         = L5("Platform data dan panduan bagi wisatawan Muslim di destinasi non-OKI.",
                      "A data and guidance platform for Muslim travellers in non-OIC destinations.",
                      "Una plataforma de datos y guía para viajeros musulmanes en destinos fuera de la OCI.",
                      "Uma plataforma de dados e orientação para viajantes muçulmanos em destinos fora da OCI.",
                      "منصة بيانات وإرشاد للمسافرين المسلمين إلى وجهات خارج منظمة التعاون الإسلامي."),
  sf_prelim      = L5("Analisis awal, bukan proyeksi keuangan.", "Preliminary analysis, not a financial projection.",
                      "Análisis preliminar, no una proyección financiera.", "Análise preliminar, não uma projeção financeira.",
                      "تحليل أولي وليس توقعًا ماليًا."),
  sf_namechk     = L5("SafarSafe adalah nama kerja. Periksa ketersediaan domain, media sosial, dan merek dagang sebelum dipakai publik.",
                      "SafarSafe is a working name. Check domain, social-media and trademark availability before public use.",
                      "SafarSafe es un nombre provisional. Verifica la disponibilidad de dominio, redes sociales y marca registrada antes de usarlo públicamente.",
                      "SafarSafe é um nome provisório. Verifique a disponibilidade de domínio, redes sociais e marca registrada antes do uso público.",
                      "SafarSafe اسم مبدئي. تحقق من توفر النطاق وحسابات التواصل الاجتماعي والعلامة التجارية قبل الاستخدام العلني."),
  sec2           = L5("Masalah, Solusi, dan Target Pasar", "Problem, Solution and Target Market", "Problema, solución y mercado objetivo",
                      "Problema, solução e mercado-alvo", "المشكلة والحل والسوق المستهدف"),
  h_prob         = L5("Masalah", "Problem", "Problema", "Problema", "المشكلة"),
  t_prob         = L5("Wisatawan Muslim sulit menemukan makanan halal, masjid, dan informasi keamanan yang terpercaya, sementara destinasi tidak tahu di mana celah layanannya.",
                      "Muslim travellers struggle to find halal food, mosques and trustworthy safety information, while destinations do not know where their service gaps are.",
                      "A los viajeros musulmanes les cuesta encontrar comida halal, mezquitas e información de seguridad confiable, y los destinos no saben dónde están sus brechas de servicio.",
                      "Viajantes muçulmanos têm dificuldade de encontrar comida halal, mesquitas e informações de segurança confiáveis, e os destinos não sabem onde estão suas lacunas de serviço.",
                      "يجد المسافرون المسلمون صعوبة في العثور على طعام حلال ومساجد ومعلومات أمنية موثوقة، بينما لا تعرف الوجهات أين تكمن فجواتها في الخدمات."),
  prob_gap       = L5("Contoh dari data: %s di %s hanya %s/100.", "Example from the data: %s in %s is only %s/100.",
                      "Ejemplo de los datos: %s en %s es solo %s/100.", "Exemplo dos dados: %s em %s é apenas %s/100.",
                      "مثال من البيانات: %s في %s لا تتجاوز %s/100."),
  h_sol          = L5("Solusi", "Solution", "Solución", "Solução", "الحل"),
  t_sol          = L5("Index mengukur celahnya, Guide menutupnya, dan data dari pengguna serta mitra memperbarui Index.",
                      "The Index measures the gap, the Guide closes it, and data from users and partners updates the Index.",
                      "El Index mide la brecha, la Guide la cubre y los datos de usuarios y socios actualizan el Index.",
                      "O Index mede a lacuna, o Guide a preenche e os dados de usuários e parceiros atualizam o Index.",
                      "يقيس Index الفجوة، ويسدّها Guide، وتُحدّث بيانات المستخدمين والشركاء Index."),
  h_tgt          = L5("Target pasar", "Target market", "Mercado objetivo", "Mercado-alvo", "السوق المستهدف"),
  t_tgt          = L5("Wisatawan Muslim (terutama dari Indonesia), pelaku usaha halal lokal, serta pengelola destinasi dan biro perjalanan.",
                      "Muslim travellers (mainly from Indonesia), local halal businesses, and destination managers and travel agencies.",
                      "Viajeros musulmanes (principalmente de Indonesia), negocios halal locales, y gestores de destinos y agencias de viajes.",
                      "Viajantes muçulmanos (principalmente da Indonésia), negócios halal locais, e gestores de destinos e agências de viagem.",
                      "المسافرون المسلمون (وخاصة من إندونيسيا)، والأعمال الحلال المحلية، وجهات إدارة الوجهات ووكالات السفر."),
  sec3           = L5("Dua Produk dan Sumber Pendapatannya", "Two Products and Their Revenue", "Dos productos y sus ingresos",
                      "Dois produtos e suas receitas", "منتجان ومصادر إيراداتهما"),
  p1_sub         = L5("Dashboard analitik", "Analytics dashboard", "Panel analítico", "Painel analítico", "لوحة معلومات تحليلية"),
  p1_d           = L5("Mengukur kesiapan wisata halal, permintaan, dan risiko keamanan per negara dan kota. Ini adalah dashboard yang sedang Anda buka.",
                      "Measures halal-travel readiness, demand and security risk by country and city. This is the dashboard you are viewing now.",
                      "Mide la preparación para el turismo halal, la demanda y el riesgo de seguridad por país y ciudad. Es el panel que estás viendo.",
                      "Mede o preparo para o turismo halal, a demanda e o risco de segurança por país e cidade. É o painel que você está vendo.",
                      "يقيس جاهزية السياحة الحلال والطلب والمخاطر الأمنية لكل دولة ومدينة. وهو لوحة المعلومات التي تتصفحها الآن."),
  p1_r1          = L5("Laporan per negara atau kota", "Country or city reports", "Informes por país o ciudad",
                      "Relatórios por país ou cidade", "تقارير لكل دولة أو مدينة"),
  p1_r2          = L5("Langganan data", "Data subscriptions", "Suscripciones de datos", "Assinaturas de dados", "اشتراكات البيانات"),
  p1_r3          = L5("Konsultasi untuk biro perjalanan, destinasi, atau lembaga", "Consulting for travel agencies, destinations or institutions",
                      "Consultoría para agencias de viajes, destinos o instituciones", "Consultoria para agências de viagem, destinos ou instituições",
                      "استشارات لوكالات السفر أو الوجهات أو المؤسسات"),
  p2_sub         = L5("Web panduan ramah ponsel", "Mobile-friendly guide web app", "Guía web para móviles", "Guia web para celular", "دليل ويب متوافق مع الجوال"),
  p2_d           = L5("Peta masjid, restoran halal, dan musala, ringkasan peringatan perjalanan, nomor darurat, dan frasa penting. Mengisi celah yang ditunjukkan Index.",
                      "Map of mosques, halal restaurants and prayer rooms, travel-advisory summary, emergency numbers and key phrases. It fills the gaps the Index reveals.",
                      "Mapa de mezquitas, restaurantes halal y salas de oración, resumen de alertas de viaje, números de emergencia y frases clave. Cubre las brechas que muestra el Index.",
                      "Mapa de mesquitas, restaurantes halal e salas de oração, resumo de alertas de viagem, números de emergência e frases essenciais. Preenche as lacunas que o Index revela.",
                      "خريطة للمساجد والمطاعم الحلال وأماكن الصلاة، وملخص تحذيرات السفر، وأرقام الطوارئ، وعبارات أساسية. يسدّ الفجوات التي يكشفها Index."),
  p2_r1          = L5("Listing terverifikasi", "Verified listings", "Listados verificados", "Listagens verificadas", "إدراجات موثّقة"),
  p2_r2          = L5("Paket Premium untuk bisnis", "Premium plan for businesses", "Plan Premium para negocios", "Plano Premium para negócios", "باقة مميزة للأعمال"),
  p2_r3          = L5("Kemitraan", "Partnerships", "Alianzas", "Parcerias", "شراكات"),
  price_tbd      = L5("Harga: belum ditentukan", "Price: not yet set", "Precio: por definir", "Preço: a definir", "السعر: لم يُحدَّد بعد"),
  sf_nodata      = L5("Ukuran pasar dan angka pendapatan: belum tersedia. Akan diisi dari sumber yang bisa dikutip.",
                      "Market size and revenue figures: not yet available. To be filled in from citable sources.",
                      "Tamaño de mercado y cifras de ingresos: aún no disponibles. Se completarán con fuentes citables.",
                      "Tamanho de mercado e valores de receita: ainda não disponíveis. Serão preenchidos com fontes citáveis.",
                      "حجم السوق وأرقام الإيرادات: غير متوفرة بعد. ستُستكمل من مصادر يمكن الاستشهاد بها."),
  sec4           = L5("Bukti dari Data", "Evidence from the Data", "Evidencias de los datos", "Evidências dos dados", "أدلة من البيانات"),
  evid_filter    = L5("Bagian ini mengikuti filter negara di sidebar.", "This section follows the country filter in the sidebar.",
                      "Esta sección sigue el filtro de países de la barra lateral.", "Esta seção segue o filtro de países da barra lateral.",
                      "يتبع هذا القسم مرشّح الدول في الشريط الجانبي."),
  ins_guide      = L5("%s di %s hanya %s/100, jadi ada ruang bagi Guide.", "%s in %s is only %s/100, so there is room for the Guide.",
                      "%s en %s es solo %s/100, por lo que hay espacio para la Guide.", "%s em %s é apenas %s/100, então há espaço para o Guide.",
                      "%s في %s لا تتجاوز %s/100، لذا هناك مجال لـ Guide."),
  sec5           = L5("Rencana Validasi dan Risiko", "Validation Plan and Risks", "Plan de validación y riesgos",
                      "Plano de validação e riscos", "خطة التحقق والمخاطر"),
  c_valtab       = L5("Asumsi yang harus dibuktikan sebelum investasi", "Assumptions to prove before investing",
                      "Supuestos por comprobar antes de invertir", "Premissas a comprovar antes de investir",
                      "افتراضات يجب إثباتها قبل الاستثمار"),
  col_asm        = L5("Asumsi", "Assumption", "Supuesto", "Premissa", "الافتراض"),
  col_prove      = L5("Cara membuktikan", "How to prove it", "Cómo comprobarlo", "Como comprovar", "طريقة الإثبات"),
  col_stat       = L5("Status", "Status", "Estado", "Status", "الحالة"),
  st_untested    = L5("Belum diuji", "Not yet tested", "Aún sin probar", "Ainda não testado", "لم يُختبر بعد"),
  asm_1          = L5("Wisatawan Muslim mau memakai Guide", "Muslim travellers will use the Guide", "Los viajeros musulmanes usarán la Guide",
                      "Viajantes muçulmanos usarão o Guide", "سيستخدم المسافرون المسلمون Guide"),
  prf_1          = L5("Survei wisatawan dan uji pilot di Cape Town", "Traveller survey and a pilot test in Cape Town",
                      "Encuesta a viajeros y prueba piloto en Ciudad del Cabo", "Pesquisa com viajantes e teste-piloto na Cidade do Cabo",
                      "استطلاع للمسافرين وتجربة تجريبية في كيب تاون"),
  asm_2          = L5("Pelaku usaha halal mau membayar listing", "Halal businesses will pay for listings", "Los negocios halal pagarán por los listados",
                      "Negócios halal pagarão por listagens", "ستدفع الأعمال الحلال مقابل الإدراج"),
  prf_2          = L5("Wawancara pelaku usaha dan pra-pendaftaran", "Business interviews and pre-registration", "Entrevistas con negocios y preinscripción",
                      "Entrevistas com negócios e pré-cadastro", "مقابلات مع أصحاب الأعمال وتسجيل مسبق"),
  asm_3          = L5("Data OpenStreetMap cukup lengkap dan akurat", "OpenStreetMap data is complete and accurate enough",
                      "Los datos de OpenStreetMap son suficientemente completos y precisos", "Os dados do OpenStreetMap são completos e precisos o bastante",
                      "بيانات OpenStreetMap كاملة ودقيقة بما يكفي"),
  prf_3          = L5("Audit sampel tempat di kota pilot", "Sample audit of places in the pilot city", "Auditoría por muestreo de lugares en la ciudad piloto",
                      "Auditoria por amostragem de locais na cidade-piloto", "تدقيق عينة من الأماكن في المدينة التجريبية"),
  c_risk         = L5("Risiko dan Mitigasi", "Risks and Mitigation", "Riesgos y mitigación", "Riscos e mitigação", "المخاطر وسبل التخفيف"),
  lbl_mit        = L5("Mitigasi", "Mitigation", "Mitigación", "Mitigação", "التخفيف"),
  rk1_t          = L5("Kualitas data", "Data quality", "Calidad de los datos", "Qualidade dos dados", "جودة البيانات"),
  rk1_m          = L5("Setiap tempat berlabel status verifikasi, laporan pengguna dimoderasi, dan akurasi diaudit lewat sampel.",
                      "Every place carries a verification label, user reports are moderated, and accuracy is audited by sampling.",
                      "Cada lugar lleva una etiqueta de verificación, los reportes de usuarios se moderan y la precisión se audita por muestreo.",
                      "Cada local tem um rótulo de verificação, os relatos de usuários são moderados e a precisão é auditada por amostragem.",
                      "يحمل كل مكان وسم حالة التحقق، وتُراجَع بلاغات المستخدمين، وتُدقَّق الدقة بأخذ عينات."),
  rk2_t          = L5("Ketergantungan pada OpenStreetMap", "Dependence on OpenStreetMap", "Dependencia de OpenStreetMap",
                      "Dependência do OpenStreetMap", "الاعتماد على OpenStreetMap"),
  rk2_m          = L5("Atribusi dan lisensi ODbL dipatuhi, data dilengkapi lewat laporan pengguna dan mitra, dan sumber cadangan disiapkan.",
                      "ODbL attribution and licence are respected, data is completed through user and partner reports, and backup sources are prepared.",
                      "Se respetan la atribución y la licencia ODbL, los datos se completan con reportes de usuarios y socios, y se preparan fuentes de respaldo.",
                      "A atribuição e a licença ODbL são respeitadas, os dados são completados por relatos de usuários e parceiros e fontes de reserva são preparadas.",
                      "يُلتزم بالإسناد وترخيص ODbL، وتُستكمل البيانات ببلاغات المستخدمين والشركاء، وتُجهَّز مصادر بديلة."),
  rk3_t          = L5("Keselamatan dan tanggung jawab", "Safety and liability", "Seguridad y responsabilidad",
                      "Segurança e responsabilidade", "السلامة والمسؤولية"),
  rk3_m          = L5("Hanya memakai isi peringatan resmi dan tips umum, tanpa membuat area rawan sendiri; disclaimer tampil di setiap halaman keamanan; tinjauan hukum sebelum peluncuran.",
                      "Only official advisory content and general tips are used, with no self-made danger zones; a disclaimer appears on every safety page; legal review before launch.",
                      "Solo se usa el contenido de alertas oficiales y consejos generales, sin zonas de peligro propias; hay un aviso legal en cada página de seguridad; revisión legal antes del lanzamiento.",
                      "Usa-se apenas o conteúdo de alertas oficiais e dicas gerais, sem áreas de risco criadas por conta própria; há um aviso legal em cada página de segurança; revisão jurídica antes do lançamento.",
                      "يُستخدم محتوى التحذيرات الرسمية والنصائح العامة فقط دون ابتكار مناطق خطرة، ويظهر إخلاء المسؤولية في كل صفحة أمان، ومراجعة قانونية قبل الإطلاق."),
  rk4_t          = L5("Kompetitor", "Competitors", "Competidores", "Concorrentes", "المنافسون"),
  rk4_m          = L5("Aplikasi halal dan panduan perjalanan lain sudah ada. Pemetaan pesaing belum dilakukan dan perlu dikerjakan lebih dulu; pembeda yang diuji: data kesiapan dan keselamatan dalam satu platform.",
                      "Other halal apps and travel guides already exist. Competitor mapping has not been done and should come first; the differentiator to test is readiness and safety data in one platform.",
                      "Ya existen otras apps halal y guías de viaje. Aún no se ha mapeado a la competencia y debe hacerse primero; el diferenciador a probar es combinar datos de preparación y seguridad en una plataforma.",
                      "Já existem outros apps halal e guias de viagem. O mapeamento de concorrentes ainda não foi feito e deve vir primeiro; o diferencial a testar é reunir dados de preparo e segurança em uma plataforma.",
                      "توجد تطبيقات حلال وأدلة سفر أخرى. لم يُجرَ حصر للمنافسين بعد ويجب البدء به؛ والميزة التي ستُختبر هي جمع بيانات الجاهزية والسلامة في منصة واحدة."),
  rm_note        = L5("Rencana, dapat disesuaikan dengan kemampuan tim.", "A plan, adjustable to the team's capacity.",
                      "Un plan, ajustable a la capacidad del equipo.", "Um plano, ajustável à capacidade da equipe.",
                      "خطة قابلة للتعديل بحسب قدرة الفريق."),
  ph_1_t         = L5("Bulan 1-3", "Months 1-3", "Meses 1-3", "Meses 1-3", "الأشهر 1-3"),
  ph_2_t         = L5("Bulan 4-6", "Months 4-6", "Meses 4-6", "Meses 4-6", "الأشهر 4-6"),
  ph_3_t         = L5("Bulan 7-12", "Months 7-12", "Meses 7-12", "Meses 7-12", "الأشهر 7-12"),
  ph_1_d         = L5("Guide pilot untuk Cape Town (data OpenStreetMap dan verifikasi komunitas). Target: audit sampel data selesai dan tingkat akurasinya tercatat.",
                      "Pilot Guide for Cape Town (OpenStreetMap data and community verification). Target: the sample data audit is finished and its accuracy rate recorded.",
                      "Guide piloto para Ciudad del Cabo (datos de OpenStreetMap y verificación comunitaria). Meta: auditoría por muestreo terminada y su tasa de precisión registrada.",
                      "Guide piloto para a Cidade do Cabo (dados do OpenStreetMap e verificação comunitária). Meta: auditoria por amostragem concluída e sua taxa de acerto registrada.",
                      "نسخة تجريبية من Guide لكيب تاون (بيانات OpenStreetMap وتحقق مجتمعي). الهدف: إتمام تدقيق عينة البيانات وتسجيل نسبة دقتها."),
  ph_2_d         = L5("Uji dengan pengguna dan pelaku usaha. Target: survei wisatawan dan wawancara pelaku usaha selesai, lalu diputuskan lanjut, ubah arah, atau berhenti.",
                      "Testing with users and businesses. Target: the traveller survey and business interviews are done, then a decision is made to continue, pivot or stop.",
                      "Pruebas con usuarios y negocios. Meta: encuesta a viajeros y entrevistas a negocios completadas, y decisión de continuar, cambiar de rumbo o detenerse.",
                      "Testes com usuários e negócios. Meta: pesquisa com viajantes e entrevistas com negócios concluídas, e decisão de continuar, mudar de rumo ou parar.",
                      "اختبار مع المستخدمين وأصحاب الأعمال. الهدف: اكتمال استطلاع المسافرين ومقابلات أصحاب الأعمال، ثم قرار بالمتابعة أو تغيير المسار أو التوقف."),
  ph_3_d         = L5("Uji listing terverifikasi dan laporan Index pertama. Target: kota atau negara berikutnya dipilih berdasarkan Index dan hasil validasi.",
                      "Test verified listings and the first Index report. Target: the next city or country is chosen based on the Index and validation results.",
                      "Probar listados verificados y el primer informe del Index. Meta: elegir la siguiente ciudad o país según el Index y los resultados de validación.",
                      "Testar listagens verificadas e o primeiro relatório do Index. Meta: escolher a próxima cidade ou país com base no Index e nos resultados de validação.",
                      "اختبار الإدراجات الموثّقة وأول تقرير من Index. الهدف: اختيار المدينة أو الدولة التالية بناءً على Index ونتائج التحقق."),
  kpi_opp        = L5("Skor peluang tertinggi", "Highest opportunity score", "Mayor puntuación de oportunidad", "Maior pontuação de oportunidade", "أعلى درجة فرصة"),
  kpi_gap        = L5("Celah halal terbesar", "Largest halal gap", "Mayor brecha halal", "Maior lacuna halal", "أكبر فجوة حلال"),
  kpi_lvl3       = L5("Peringatan Level 3+", "Advisory Level 3+", "Alerta de Nivel 3+", "Alerta de Nível 3+", "تحذير المستوى 3+"),
  c_oppmx        = L5("Matriks Peluang: Kesiapan Halal vs Permintaan", "Opportunity Matrix: Halal Readiness vs Demand",
                      "Matriz de oportunidades: preparación halal vs demanda", "Matriz de oportunidades: preparo halal vs demanda",
                      "مصفوفة الفرص: الجاهزية الحلال مقابل الطلب"),
  oppmx_note     = L5("Sumbu horizontal: skor GMTI (makin ke kiri, celah kesiapan halal makin besar). Sumbu vertikal: kedatangan wisatawan terbaru (permintaan). Ukuran gelembung: homicide rate (risiko). Garis putus-putus: median negara terpilih.",
                      "Horizontal axis: GMTI score (further left = larger halal-readiness gap). Vertical axis: latest tourist arrivals (demand). Bubble size: homicide rate (risk). Dashed lines: median of the selected countries.",
                      "Eje horizontal: puntuación GMTI (más a la izquierda, mayor brecha de preparación halal). Eje vertical: llegadas de turistas más recientes (demanda). Tamaño de la burbuja: tasa de homicidios (riesgo). Líneas discontinuas: mediana de los países seleccionados.",
                      "Eixo horizontal: pontuação GMTI (mais à esquerda, maior a lacuna de preparo halal). Eixo vertical: chegadas de turistas mais recentes (demanda). Tamanho da bolha: taxa de homicídios (risco). Linhas tracejadas: mediana dos países selecionados.",
                      "المحور الأفقي: درجة GMTI (كلما اتجهنا يسارًا اتسعت فجوة الجاهزية الحلال). المحور العمودي: أحدث أعداد السياح الوافدين (الطلب). حجم الفقاعة: معدل جرائم القتل (المخاطر). الخطوط المتقطعة: وسيط الدول المختارة."),
  q_fill         = L5("Celah besar + permintaan tinggi", "Large gap + high demand", "Gran brecha + demanda alta", "Grande lacuna + demanda alta", "فجوة كبيرة + طلب مرتفع"),
  q_sell         = L5("Siap + permintaan tinggi", "Ready + high demand", "Listo + demanda alta", "Pronto + demanda alta", "جاهز + طلب مرتفع"),
  c_oppil        = L5("Pilar GMTI terlemah per negara", "Weakest GMTI pillar by country", "Pilar GMTI más débil por país",
                      "Pilar GMTI mais fraco por país", "أضعف ركيزة GMTI لكل دولة"),
  col_weak       = L5("Pilar terlemah", "Weakest pillar", "Pilar más débil", "Pilar mais fraco", "أضعف ركيزة"),
  col_pscore     = L5("Skor pilar", "Pillar score", "Puntuación del pilar", "Pontuação do pilar", "درجة الركيزة"),
  c_opptab       = L5("Skor Peluang dan Arah Usaha Awal per Negara", "Opportunity Score and Initial Business Direction by Country",
                      "Puntuación de oportunidad y dirección inicial de negocio por país",
                      "Pontuação de oportunidade e direção inicial de negócio por país",
                      "درجة الفرصة واتجاه النشاط الأولي لكل دولة"),
  col_opp        = L5("Skor peluang", "Opportunity score", "Puntuación de oportunidad", "Pontuação de oportunidade", "درجة الفرصة"),
  col_risk       = L5("Risiko", "Risk", "Riesgo", "Risco", "المخاطر"),
  col_dir        = L5("Arah usaha awal", "Initial business direction", "Dirección inicial de negocio", "Direção inicial de negócio", "اتجاه النشاط الأولي"),
  risk_low       = L5("Rendah", "Low", "Bajo", "Baixo", "منخفض"),
  risk_mid       = L5("Sedang", "Medium", "Medio", "Médio", "متوسط"),
  risk_high      = L5("Tinggi", "High", "Alto", "Alto", "مرتفع"),
  dir_sell       = L5("Kemas dan pasarkan paket wisata ramah Muslim (kesiapan sudah baik)",
                      "Package and market Muslim-friendly tours (readiness is already good)",
                      "Empaquetar y comercializar tours aptos para musulmanes (la preparación ya es buena)",
                      "Empacotar e comercializar passeios amigáveis a muçulmanos (o preparo já é bom)",
                      "تغليف وتسويق جولات صديقة للمسلمين (الجاهزية جيدة أصلًا)"),
  dir_fill       = L5("Isi celah informasi dan layanan halal lewat SafarSafe Guide",
                      "Fill the halal information and service gap through the SafarSafe Guide",
                      "Cubrir la brecha de información y servicios halal con la SafarSafe Guide",
                      "Preencher a lacuna de informação e serviços halal com o SafarSafe Guide",
                      "سدّ فجوة المعلومات والخدمات الحلال عبر SafarSafe Guide"),
  dir_pilot      = L5("mulai dari satu kota percontohan", "start with one pilot city", "empezar con una ciudad piloto",
                      "começar por uma cidade-piloto", "ابدأ بمدينة تجريبية واحدة"),
  dir_safe       = L5("tambahkan layanan keselamatan perjalanan", "add travel-safety services", "añadir servicios de seguridad de viaje",
                      "adicionar serviços de segurança de viagem", "أضِف خدمات سلامة السفر"),
  opp_note       = L5("Skor peluang = rata-rata dari celah kesiapan halal (kebalikan skor GMTI) dan permintaan (kedatangan), masing-masing dinormalisasi 0-1 di antara negara terpilih. Risiko Tinggi bila homicide rate di atas median dan advisory Level 3 ke atas; Sedang bila hanya salah satunya. Dengan empat negara, baca sebagai perbandingan relatif.",
                      "Opportunity score = the average of the halal-readiness gap (the inverse of the GMTI score) and demand (arrivals), each normalised 0-1 among the selected countries. Risk is High when the homicide rate is above the median and the advisory is Level 3 or higher; Medium when only one applies. With four countries, read this as a relative comparison.",
                      "Puntuación de oportunidad = promedio de la brecha de preparación halal (inverso de la puntuación GMTI) y la demanda (llegadas), cada una normalizada de 0 a 1 entre los países seleccionados. El riesgo es Alto cuando la tasa de homicidios supera la mediana y la alerta es de Nivel 3 o superior; Medio cuando solo se cumple una. Con cuatro países, léelo como una comparación relativa.",
                      "Pontuação de oportunidade = média da lacuna de preparo halal (inverso da pontuação GMTI) e da demanda (chegadas), cada uma normalizada de 0 a 1 entre os países selecionados. O risco é Alto quando a taxa de homicídios está acima da mediana e o alerta é de Nível 3 ou superior; Médio quando apenas um se aplica. Com quatro países, leia como comparação relativa.",
                      "درجة الفرصة = متوسط فجوة الجاهزية الحلال (عكس درجة GMTI) والطلب (الوافدون)، وكلاهما مُطبَّع بين 0 و1 بين الدول المختارة. تكون المخاطر مرتفعة عندما يتجاوز معدل جرائم القتل الوسيط ويكون التحذير من المستوى 3 أو أعلى، ومتوسطة عند تحقق أحدهما فقط. مع أربع دول، يُقرأ هذا كمقارنة نسبية."),
  c_plat         = L5("Satu Platform, Dua Lapisan", "One Platform, Two Layers", "Una plataforma, dos capas", "Uma plataforma, duas camadas", "منصة واحدة بطبقتين"),
  l1_t           = L5("Lapisan 1: Halal Travel Readiness Index", "Layer 1: Halal Travel Readiness Index", "Capa 1: Halal Travel Readiness Index",
                      "Camada 1: Halal Travel Readiness Index", "الطبقة 1: Halal Travel Readiness Index"),
  l1_d           = L5("Dashboard ini. Mengukur kesiapan halal, permintaan, dan risiko per negara untuk menentukan prioritas. Pengguna: biro perjalanan, dinas pariwisata, investor, peneliti.",
                      "This dashboard. It measures halal readiness, demand and risk by country to set priorities. Users: travel agencies, tourism offices, investors, researchers.",
                      "Este panel. Mide la preparación halal, la demanda y el riesgo por país para fijar prioridades. Usuarios: agencias de viajes, oficinas de turismo, inversores, investigadores.",
                      "Este painel. Mede preparo halal, demanda e risco por país para definir prioridades. Usuários: agências de viagem, órgãos de turismo, investidores, pesquisadores.",
                      "هذه اللوحة. تقيس الجاهزية الحلال والطلب والمخاطر لكل دولة لتحديد الأولويات. المستخدمون: وكالات السفر وهيئات السياحة والمستثمرون والباحثون."),
  l2_t           = L5("Lapisan 2: SafarSafe Guide (web ramah ponsel)", "Layer 2: SafarSafe Guide (mobile-friendly web)",
                      "Capa 2: SafarSafe Guide (web para móviles)", "Camada 2: SafarSafe Guide (web para celular)",
                      "الطبقة 2: SafarSafe Guide (موقع متوافق مع الجوال)"),
  l2_d           = L5("Panduan untuk wisatawan: peta masjid, restoran halal, dan musala, area aman, ringkasan advisory, dan nomor darurat. Mengisi celah yang ditunjukkan Index.",
                      "A traveller guide: map of mosques, halal restaurants and prayer rooms, safe areas, advisory summary and emergency numbers. It fills the gaps the Index reveals.",
                      "Guía para viajeros: mapa de mezquitas, restaurantes halal y salas de oración, zonas seguras, resumen de alertas y números de emergencia. Cubre las brechas que muestra el Índice.",
                      "Guia para viajantes: mapa de mesquitas, restaurantes halal e salas de oração, áreas seguras, resumo de alertas e números de emergência. Preenche as lacunas que o Índice revela.",
                      "دليل للمسافرين: خريطة للمساجد والمطاعم الحلال وأماكن الصلاة، والمناطق الآمنة، وملخص التحذيرات، وأرقام الطوارئ. يسدّ الفجوات التي يكشفها المؤشر."),
  btn_guide      = L5("Buka prototipe web Guide", "Open the Guide web prototype", "Abrir el prototipo web de la Guía",
                      "Abrir o protótipo web do Guia", "افتح النموذج الأولي لموقع الدليل"),
  guide_soon     = L5("Prototipe web Guide sedang dikembangkan.", "The Guide web prototype is under development.",
                      "El prototipo web de la Guía está en desarrollo.", "O protótipo web do Guia está em desenvolvimento.",
                      "النموذج الأولي لموقع الدليل قيد التطوير."),
  c_fly          = L5("Siklus Data: Index Menunjukkan Celah, Guide Mengisinya", "Data Cycle: the Index Shows the Gaps, the Guide Fills Them",
                      "Ciclo de datos: el Índice muestra las brechas, la Guía las cubre", "Ciclo de dados: o Índice mostra as lacunas, o Guia as preenche",
                      "دورة البيانات: المؤشر يُظهر الفجوات والدليل يسدّها"),
  fly_1          = L5("Data publik: World Bank, GMTI, US State Department", "Public data: World Bank, GMTI, US State Department",
                      "Datos públicos: Banco Mundial, GMTI, Departamento de Estado de EE. UU.", "Dados públicos: Banco Mundial, GMTI, Departamento de Estado dos EUA",
                      "بيانات عامة: البنك الدولي، GMTI، وزارة الخارجية الأمريكية"),
  fly_2          = L5("Index menunjukkan celah dan negara atau kota prioritas", "The Index shows the gaps and priority countries or cities",
                      "El Índice muestra las brechas y los países o ciudades prioritarios", "O Índice mostra as lacunas e os países ou cidades prioritários",
                      "يُظهر المؤشر الفجوات والدول أو المدن ذات الأولوية"),
  fly_3          = L5("Guide mengisi celah: masjid, restoran halal, area aman", "The Guide fills the gaps: mosques, halal restaurants, safe areas",
                      "La Guía cubre las brechas: mezquitas, restaurantes halal, zonas seguras", "O Guia preenche as lacunas: mesquitas, restaurantes halal, áreas seguras",
                      "يسدّ الدليل الفجوات: المساجد والمطاعم الحلال والمناطق الآمنة"),
  fly_4          = L5("Data pengguna dan mitra memperbarui Index", "User and partner data update the Index",
                      "Los datos de usuarios y socios actualizan el Índice", "Os dados de usuários e parceiros atualizam o Índice",
                      "بيانات المستخدمين والشركاء تُحدّث المؤشر"),
  fly_loop       = L5("Siklus berulang: makin banyak data terverifikasi, makin akurat Index, makin tepat prioritas Guide.",
                      "The cycle repeats: more verified data makes the Index more accurate and the Guide's priorities sharper.",
                      "El ciclo se repite: más datos verificados hacen el Índice más preciso y las prioridades de la Guía más acertadas.",
                      "O ciclo se repete: mais dados verificados deixam o Índice mais preciso e as prioridades do Guia mais acertadas.",
                      "تتكرر الدورة: كلما زادت البيانات الموثقة صار المؤشر أدق وصارت أولويات الدليل أنسب."),
  c_bm           = L5("Model Bisnis", "Business Model", "Modelo de negocio", "Modelo de negócio", "نموذج العمل"),
  col_layer      = L5("Lapisan", "Layer", "Capa", "Camada", "الطبقة"),
  col_user       = L5("Pengguna", "Users", "Usuarios", "Usuários", "المستخدمون"),
  col_rev        = L5("Sumber pendapatan", "Revenue source", "Fuente de ingresos", "Fonte de receita", "مصدر الإيرادات"),
  lay_idx        = L5("Index (dashboard)", "Index (dashboard)", "Índice (panel)", "Índice (painel)", "المؤشر (لوحة المعلومات)"),
  lay_guide      = L5("Guide (web)", "Guide (web)", "Guía (web)", "Guia (web)", "الدليل (موقع)"),
  lay_combo      = L5("Gabungan", "Combined", "Combinado", "Combinado", "المجموع"),
  usr_idx        = L5("Biro perjalanan, dinas pariwisata, investor", "Travel agencies, tourism offices, investors",
                      "Agencias de viajes, oficinas de turismo, inversores", "Agências de viagem, órgãos de turismo, investidores",
                      "وكالات السفر وهيئات السياحة والمستثمرون"),
  usr_guide      = L5("Wisatawan Muslim", "Muslim travellers", "Viajeros musulmanes", "Viajantes muçulmanos", "المسافرون المسلمون"),
  usr_combo      = L5("Biro perjalanan dan pelaku usaha halal", "Travel agencies and halal businesses",
                      "Agencias de viajes y negocios halal", "Agências de viagem e negócios halal", "وكالات السفر والأعمال الحلال"),
  rev_idx        = L5("Langganan laporan dan konsultasi", "Report subscriptions and consulting", "Suscripciones a informes y consultoría",
                      "Assinaturas de relatórios e consultoria", "اشتراكات التقارير والاستشارات"),
  rev_guide      = L5("Komisi dan listing mitra, paket premium", "Partner commissions and listings, premium plan",
                      "Comisiones y listados de socios, plan premium", "Comissões e listagens de parceiros, plano premium",
                      "عمولات وإدراجات الشركاء، وباقة مميزة"),
  rev_combo      = L5("Paket data + distribusi: bisnis halal dinilai lewat Index, lalu tampil di Guide",
                      "Data + distribution package: halal businesses are assessed through the Index, then shown in the Guide",
                      "Paquete de datos + distribución: los negocios halal se evalúan con el Índice y luego aparecen en la Guía",
                      "Pacote de dados + distribuição: negócios halal são avaliados pelo Índice e depois aparecem no Guia",
                      "حزمة بيانات + توزيع: تُقيَّم الأعمال الحلال عبر المؤشر ثم تظهر في الدليل"),
  c_road         = L5("Tahapan Pengembangan", "Development Roadmap", "Hoja de ruta de desarrollo", "Etapas de desenvolvimento", "مراحل التطوير"),
  rm_1           = L5("Sekarang: dashboard Index dan prototipe Guide", "Now: the Index dashboard and a Guide prototype",
                      "Ahora: panel del Índice y prototipo de la Guía", "Agora: painel do Índice e protótipo do Guia",
                      "الآن: لوحة المؤشر ونموذج أولي للدليل"),
  rm_2           = L5("Bulan 1-3: web Guide untuk satu kota percontohan (data OpenStreetMap dan verifikasi komunitas)",
                      "Months 1-3: Guide web for one pilot city (OpenStreetMap data and community verification)",
                      "Meses 1-3: web de la Guía para una ciudad piloto (datos de OpenStreetMap y verificación comunitaria)",
                      "Meses 1-3: web do Guia para uma cidade-piloto (dados do OpenStreetMap e verificação comunitária)",
                      "الأشهر 1-3: موقع الدليل لمدينة تجريبية واحدة (بيانات OpenStreetMap وتحقق مجتمعي)"),
  rm_3           = L5("Bulan 4-6: paket mitra berbayar dan laporan berlangganan", "Months 4-6: paid partner plans and subscription reports",
                      "Meses 4-6: planes de socios de pago e informes por suscripción", "Meses 4-6: planos pagos para parceiros e relatórios por assinatura",
                      "الأشهر 4-6: باقات شركاء مدفوعة وتقارير بالاشتراك"),
  rm_4           = L5("Setelah itu: PWA dan perluasan ke kota atau negara lain sesuai Index",
                      "Afterwards: a PWA and expansion to other cities or countries guided by the Index",
                      "Después: una PWA y expansión a otras ciudades o países guiada por el Índice",
                      "Depois: um PWA e expansão para outras cidades ou países guiada pelo Índice",
                      "بعد ذلك: تطبيق ويب تقدمي (PWA) والتوسع إلى مدن أو دول أخرى وفق المؤشر"),
  nav_conclusion = L5("Kesimpulan", "Conclusions", "Conclusiones", "Conclusões", "الخلاصة"),
  sub_conclusion = L5("Temuan utama dari data yang sedang ditampilkan, implikasi, dan batasannya.",
                      "Key findings from the data currently shown, their implications and limitations.",
                      "Hallazgos principales de los datos mostrados, sus implicaciones y limitaciones.",
                      "Principais achados dos dados exibidos, suas implicações e limitações.",
                      "أبرز النتائج من البيانات المعروضة حاليًا، ودلالاتها وحدودها."),
  cc_find_t      = L5("Temuan utama (ikut berubah sesuai filter)", "Key findings (update with the filters)",
                      "Hallazgos principales (se actualizan con los filtros)", "Principais achados (acompanham os filtros)",
                      "أبرز النتائج (تتغير مع التصفية)"),
  cc_impl_t      = L5("Implikasi", "Implications", "Implicaciones", "Implicações", "الدلالات"),
  cc_lim_t       = L5("Batasan data", "Data limitations", "Limitaciones de los datos", "Limitações dos dados", "حدود البيانات"),
  cc_impl_1      = L5("Informasi keamanan (homicide rate dan level peringatan) sebaiknya disampaikan bersama promosi destinasi, karena popularitas belum tentu sejalan dengan rasa aman.",
                      "Security information (homicide rate and advisory level) should accompany destination promotion, because popularity does not necessarily match safety.",
                      "La información de seguridad (tasa de homicidios y nivel de alerta) debería acompañar la promoción de destinos, pues la popularidad no siempre coincide con la seguridad.",
                      "As informações de segurança (taxa de homicídios e nível de alerta) devem acompanhar a promoção dos destinos, pois popularidade nem sempre significa segurança.",
                      "ينبغي أن ترافق معلومات الأمن (معدل جرائم القتل ومستوى التحذير) الترويج للوجهات، فالشعبية لا تعني بالضرورة الأمان."),
  cc_impl_2      = L5("Kesiapan wisata halal perlu dibaca bersama keamanan: skor GMTI tinggi belum tentu berarti paling aman, dan sebaliknya.",
                      "Halal-travel readiness should be read together with security: a high GMTI score does not necessarily mean the safest destination, and vice versa.",
                      "La preparación para el turismo halal debe leerse junto con la seguridad: una puntuación GMTI alta no implica necesariamente el destino más seguro, y viceversa.",
                      "O preparo para o turismo halal deve ser lido junto com a segurança: uma pontuação GMTI alta não significa necessariamente o destino mais seguro, e vice-versa.",
                      "ينبغي قراءة الجاهزية للسياحة الحلال مع الأمن: فارتفاع درجة GMTI لا يعني بالضرورة أنها الوجهة الأكثر أمانًا، والعكس صحيح."),
  cc_impl_3      = L5("Data fasilitas ramah Muslim (misalnya jumlah masjid) masih tersebar dan tidak seragam; standar pelaporan bersama akan memudahkan perbandingan.",
                      "Data on Muslim-friendly facilities (for example the number of mosques) is still scattered and inconsistent; a shared reporting standard would make comparison easier.",
                      "Los datos sobre instalaciones aptas para musulmanes (por ejemplo, el número de mezquitas) siguen dispersos y son poco uniformes; un estándar de reporte común facilitaría la comparación.",
                      "Os dados sobre instalações amigáveis a muçulmanos (por exemplo, o número de mesquitas) ainda são dispersos e pouco uniformes; um padrão comum de relato facilitaria a comparação.",
                      "ما زالت بيانات المرافق الصديقة للمسلمين (مثل عدد المساجد) مبعثرة وغير موحّدة؛ ومن شأن معيار إبلاغ مشترك أن يسهّل المقارنة."),
  cc_comp        = L5("Skor komposit tertinggi (dengan bobot saat ini): %s, %s dari 100.",
                      "Highest composite score (with the current weights): %s, %s out of 100.",
                      "Mayor puntuación compuesta (con los pesos actuales): %s, %s de 100.",
                      "Maior pontuação composta (com os pesos atuais): %s, %s de 100.",
                      "أعلى درجة مركّبة (بالأوزان الحالية): %s، %s من 100."),
  cc_adv         = L5("Peringatan perjalanan Level 3 atau lebih tinggi: %s.",
                      "Travel advisory at Level 3 or higher: %s.",
                      "Alerta de viaje de Nivel 3 o superior: %s.",
                      "Alerta de viagem de Nível 3 ou superior: %s.",
                      "تحذير السفر من المستوى 3 أو أعلى: %s."),
  ins_arr        = L5("Kedatangan terbanyak: %s, %s juta (%s).", "Most arrivals: %s, %s million (%s).",
                      "Más llegadas: %s, %s millones (%s).", "Mais chegadas: %s, %s milhões (%s).",
                      "الأكثر وصولًا: %s، %s مليون (%s)."),
  ins_hom        = L5("Homicide rate terendah: %s (%s per 100.000, %s); tertinggi: %s (%s per 100.000, %s).",
                      "Lowest homicide rate: %s (%s per 100,000, %s); highest: %s (%s per 100,000, %s).",
                      "Menor tasa de homicidios: %s (%s por 100.000, %s); mayor: %s (%s por 100.000, %s).",
                      "Menor taxa de homicídios: %s (%s por 100.000, %s); maior: %s (%s por 100.000, %s).",
                      "أدنى معدل جرائم قتل: %s (%s لكل 100 ألف، %s)؛ الأعلى: %s (%s لكل 100 ألف، %s)."),
  ins_gmti       = L5("Skor GMTI tertinggi: %s, %s dari 100 (edisi %s).", "Highest GMTI score: %s, %s out of 100 (%s edition).",
                      "Mayor puntuación GMTI: %s, %s de 100 (edición %s).", "Maior pontuação GMTI: %s, %s de 100 (edição %s).",
                      "أعلى درجة GMTI: %s، %s من 100 (إصدار %s)."),
  log_scale      = L5("Skala logaritmik", "Logarithmic scale", "Escala logarítmica", "Escala logarítmica", "مقياس لوغاريتمي"),
  c_idx          = L5("Pemulihan Kedatangan Wisatawan (indeks, 2019 = 100)", "Tourist Arrivals Recovery (index, 2019 = 100)",
                      "Recuperación de llegadas de turistas (índice, 2019 = 100)", "Recuperação das chegadas de turistas (índice, 2019 = 100)",
                      "تعافي وصول السياح (مؤشر، 2019 = 100)"),
  y_idx2019      = L5("Indeks (2019 = 100)", "Index (2019 = 100)", "Índice (2019 = 100)", "Índice (2019 = 100)", "المؤشر (2019 = 100)"),
  idx_note       = L5("Garis 100 = kedatangan tahun 2019 (sebelum COVID-19). Area abu-abu = periode 2020-2021.",
                      "The 100 line = arrivals in 2019 (before COVID-19). Grey band = 2020-2021.",
                      "La línea 100 = llegadas de 2019 (antes del COVID-19). Banda gris = 2020-2021.",
                      "A linha 100 = chegadas em 2019 (antes da COVID-19). Faixa cinza = 2020-2021.",
                      "خط 100 = وصول السياح عام 2019 (قبل كوفيد-19). المنطقة الرمادية = 2020-2021."),
  c_bubble       = L5("Keamanan vs Kedatangan Wisatawan (per tahun)", "Security vs Tourist Arrivals (by year)",
                      "Seguridad vs llegadas de turistas (por año)", "Segurança vs chegadas de turistas (por ano)",
                      "الأمن مقابل وصول السياح (حسب السنة)"),
  bubble_note    = L5("Sumbu horizontal: homicide rate. Sumbu vertikal: kedatangan (juta). Ukuran gelembung: penerimaan pariwisata (US$ miliar). Tekan Play untuk melihat perubahan per tahun.",
                      "Horizontal axis: homicide rate. Vertical axis: arrivals (million). Bubble size: tourism receipts (US$ billion). Press Play to see the change by year.",
                      "Eje horizontal: tasa de homicidios. Eje vertical: llegadas (millones). Tamaño de la burbuja: ingresos por turismo (miles de millones US$). Pulsa Play para ver el cambio por año.",
                      "Eixo horizontal: taxa de homicídios. Eixo vertical: chegadas (milhões). Tamanho da bolha: receita do turismo (US$ bilhões). Clique em Play para ver a mudança por ano.",
                      "المحور الأفقي: معدل جرائم القتل. المحور العمودي: الوافدون (مليون). حجم الفقاعة: إيرادات السياحة (مليار دولار). اضغط Play لرؤية التغير بحسب السنة."),
  c_map          = L5("Peta Level Peringatan Perjalanan", "Travel Advisory Level Map", "Mapa de niveles de alerta de viaje",
                      "Mapa dos níveis de alerta de viagem", "خريطة مستويات تحذير السفر"),
  c_radar        = L5("Skor Kesiapan Wisata Aman dan Ramah Muslim (bobot dapat diatur)", "Safe and Muslim-Friendly Travel Readiness Score (adjustable weights)",
                      "Puntuación de preparación para viajes seguros y aptos para musulmanes (pesos ajustables)",
                      "Pontuação de preparo para viagens seguras e amigáveis a muçulmanos (pesos ajustáveis)",
                      "درجة جاهزية السفر الآمن والصديق للمسلمين (أوزان قابلة للضبط)"),
  c_bobot        = L5("Bobot prioritas (0-10)", "Priority weights (0-10)", "Pesos de prioridad (0-10)", "Pesos de prioridade (0-10)", "أوزان الأولوية (0-10)"),
  rd_sec         = L5("Keamanan", "Security", "Seguridad", "Segurança", "الأمن"),
  rd_halal       = L5("Kesiapan halal", "Halal readiness", "Preparación halal", "Preparo halal", "الجاهزية الحلال"),
  rd_tour        = L5("Pariwisata", "Tourism", "Turismo", "Turismo", "السياحة"),
  rd_dig         = L5("Digital", "Digital", "Digital", "Digital", "الرقمي"),
  radar_note     = L5("Tiap pilar dinormalisasi 0-1 di antara negara terpilih (keamanan = homicide rendah dan stabilitas politik tinggi; halal = skor GMTI; pariwisata = kedatangan; digital = pengguna internet). Dengan empat negara, baca sebagai perbandingan relatif, bukan standar mutlak. Pilar tanpa data diabaikan.",
                      "Each pillar is normalised 0-1 among the selected countries (security = low homicide and high political stability; halal = GMTI score; tourism = arrivals; digital = internet users). With four countries, read this as a relative comparison, not an absolute standard. Pillars without data are ignored.",
                      "Cada pilar se normaliza de 0 a 1 entre los países seleccionados (seguridad = pocos homicidios y alta estabilidad política; halal = puntuación GMTI; turismo = llegadas; digital = usuarios de internet). Con cuatro países, léelo como una comparación relativa, no como un estándar absoluto. Los pilares sin datos se omiten.",
                      "Cada pilar é normalizado de 0 a 1 entre os países selecionados (segurança = poucos homicídios e alta estabilidade política; halal = pontuação GMTI; turismo = chegadas; digital = usuários de internet). Com quatro países, leia como comparação relativa, não como padrão absoluto. Pilares sem dados são ignorados.",
                      "يُطبَّع كل محور بين 0 و1 بين الدول المختارة (الأمن = انخفاض جرائم القتل وارتفاع الاستقرار السياسي؛ الحلال = درجة GMTI؛ السياحة = الوافدون؛ الرقمي = مستخدمو الإنترنت). مع أربع دول، يُقرأ هذا كمقارنة نسبية وليس معيارًا مطلقًا. تُهمل المحاور التي لا تتوفر لها بيانات."),
  # ---- teks asli ----
  # navbar dan filter
  nav_home       = L5("Ringkasan", "Overview", "Resumen", "Visão geral", "نظرة عامة"),
  nav_tourism    = L5("A. Pariwisata", "A. Tourism", "A. Turismo", "A. Turismo", "أ. السياحة"),
  nav_security   = L5("B. Keamanan", "B. Security", "B. Seguridad", "B. Segurança", "ب. الأمن"),
  nav_halal      = L5("C. Halal Tourism", "C. Halal Tourism", "C. Turismo halal", "C. Turismo halal", "ج. السياحة الحلال"),
  nav_economy    = L5("D. Ekonomi Pendukung", "D. Supporting Economy", "D. Economía de apoyo", "D. Economia de apoio", "د. الاقتصاد الداعم"),
  nav_facilities = L5("E. Fasilitas Umum", "E. Public Facilities", "E. Instalaciones públicas", "E. Infraestrutura pública", "هـ. المرافق العامة"),
  f_title        = L5("Filter", "Filters", "Filtros", "Filtros", "عوامل التصفية"),
  f_country      = L5("Negara", "Countries", "Países", "Países", "الدول"),
  f_years        = L5("Rentang tahun", "Year range", "Rango de años", "Intervalo de anos", "الفترة الزمنية"),
  f_reset        = L5("Atur ulang filter", "Reset filters", "Restablecer filtros", "Redefinir filtros", "إعادة ضبط التصفية"),
  f_download     = L5("Unduh data terfilter", "Download filtered data", "Descargar datos filtrados", "Baixar dados filtrados", "تنزيل البيانات المصفّاة"),
  foot           = L5("Sumber: World Bank (WDI, WGI), Mastercard-CrescentRating (GMTI), US State Department.",
                      "Sources: World Bank (WDI, WGI), Mastercard-CrescentRating (GMTI), US State Department.",
                      "Fuentes: Banco Mundial (WDI, WGI), Mastercard-CrescentRating (GMTI), Departamento de Estado de EE. UU.",
                      "Fontes: Banco Mundial (WDI, WGI), Mastercard-CrescentRating (GMTI), Departamento de Estado dos EUA.",
                      "المصادر: البنك الدولي (WDI وWGI)، Mastercard-CrescentRating (GMTI)، وزارة الخارجية الأمريكية."),
  # pesan umum
  no_data        = L5("Data belum tersedia untuk pilihan ini.", "No data available for this selection.",
                      "No hay datos disponibles para esta selección.", "Não há dados disponíveis para esta seleção.",
                      "لا تتوفر بيانات لهذا الاختيار."),
  pick_country   = L5("Pilih minimal satu negara di panel filter.", "Select at least one country in the filter panel.",
                      "Selecciona al menos un país en el panel de filtros.", "Selecione pelo menos um país no painel de filtros.",
                      "اختر دولة واحدة على الأقل من لوحة التصفية."),
  wb_fail        = L5("Data World Bank belum berhasil diunduh. Periksa koneksi internet, tutup app, lalu Run App lagi. Pesan detail ada di Console.",
                      "World Bank data could not be downloaded. Check your internet connection, close the app, then Run App again. Details are in the Console.",
                      "No se pudieron descargar los datos del Banco Mundial. Revisa tu conexión a internet, cierra la app y ejecútala de nuevo. Los detalles están en la consola.",
                      "Não foi possível baixar os dados do Banco Mundial. Verifique a conexão com a internet, feche o app e execute novamente. Os detalhes estão no Console.",
                      "تعذّر تنزيل بيانات البنك الدولي. تحقّق من اتصال الإنترنت، أغلق التطبيق ثم شغّله مجددًا. التفاصيل في وحدة التحكم (Console)."),
  fmt_year       = L5("tahun %s", "year %s", "año %s", "ano %s", "عام %s"),
  fmt_rank       = L5("Peringkat %s dari 150, edisi %s", "Rank %s of 150, %s edition", "Puesto %s de 150, edición %s",
                      "Posição %s de 150, edição %s", "المرتبة %s من 150، إصدار %s"),
  # satuan
  u_million      = L5("juta", "million", "millones", "milhões", "مليون"),
  u_bn           = L5("miliar", "billion", "mil millones", "bilhões", "مليار"),
  y_million      = L5("Juta orang", "Million people", "Millones de personas", "Milhões de pessoas", "مليون شخص"),
  y_usd_bn       = L5("US$ miliar", "US$ billion", "Miles de millones US$", "US$ bilhões", "مليار دولار"),
  y_pct_gdp      = L5("% dari GDP", "% of GDP", "% del PIB", "% do PIB", "% من الناتج المحلي"),
  y_pct_year     = L5("% per tahun", "% per year", "% por año", "% ao ano", "% سنويًا"),
  y_per100k      = L5("Per 100.000", "Per 100,000", "Por 100.000", "Por 100.000", "لكل 100 ألف"),
  y_cases        = L5("Jumlah kasus", "Number of cases", "Número de casos", "Número de casos", "عدد الحالات"),
  y_index        = L5("Skor indeks", "Index score", "Puntuación del índice", "Pontuação do índice", "درجة المؤشر"),
  y_pax          = L5("Juta penumpang", "Million passengers", "Millones de pasajeros", "Milhões de passageiros", "مليون راكب"),
  y_pct_pop      = L5("% populasi", "% of population", "% de la población", "% da população", "% من السكان"),
  y_per1000      = L5("Per 1.000 penduduk", "Per 1,000 people", "Por 1.000 habitantes", "Por 1.000 habitantes", "لكل 1000 نسمة"),
  y_per100       = L5("Per 100 penduduk", "Per 100 people", "Por 100 habitantes", "Por 100 habitantes", "لكل 100 نسمة"),
  y_gdp_growth   = L5("% pertumbuhan GDP", "% GDP growth", "% crecimiento del PIB", "% crescimento do PIB", "% نمو الناتج المحلي"),
  y_score100     = L5("Skor (0-100)", "Score (0-100)", "Puntuación (0-100)", "Pontuação (0-100)", "الدرجة (0-100)"),
  y_gmti         = L5("Skor GMTI (0-100)", "GMTI score (0-100)", "Puntuación GMTI (0-100)", "Pontuação GMTI (0-100)", "درجة GMTI (0-100)"),
  y_gmti_short   = L5("Skor GMTI", "GMTI score", "Puntuación GMTI", "Pontuação GMTI", "درجة GMTI"),
  x_arrivals     = L5("Kedatangan wisatawan (juta)", "Tourist arrivals (million)", "Llegadas de turistas (millones)",
                      "Chegadas de turistas (milhões)", "وصول السياح (مليون)"),
  # kolom tabel
  col_country    = L5("Negara", "Country", "País", "País", "الدولة"),
  col_year       = L5("Tahun", "Year", "Año", "Ano", "السنة"),
  col_arr        = L5("Kedatangan (juta)", "Arrivals (million)", "Llegadas (millones)", "Chegadas (milhões)", "الوافدون (مليون)"),
  col_rec        = L5("Penerimaan (US$ miliar)", "Receipts (US$ billion)", "Ingresos (miles de millones US$)", "Receita (US$ bilhões)", "الإيرادات (مليار دولار)"),
  col_hom        = L5("Homicide rate", "Homicide rate", "Tasa de homicidios", "Taxa de homicídios", "معدل جرائم القتل"),
  col_gmti       = L5("Skor GMTI", "GMTI score", "Puntuación GMTI", "Pontuação GMTI", "درجة GMTI"),
  col_adv        = L5("Level advisory", "Advisory level", "Nivel de alerta", "Nível de alerta", "مستوى التحذير"),
  col_level      = L5("Level", "Level", "Nivel", "Nível", "المستوى"),
  col_issued     = L5("Terbit", "Issued", "Emitido", "Emitido", "تاريخ الإصدار"),
  col_source     = L5("Sumber", "Source", "Fuente", "Fonte", "المصدر"),
  col_rank_arr   = L5("Peringkat kedatangan", "Arrivals rank", "Ranking de llegadas", "Ranking de chegadas", "ترتيب الوافدين"),
  col_rank_gmti  = L5("Peringkat GMTI", "GMTI rank", "Ranking GMTI", "Ranking GMTI", "ترتيب GMTI"),
  col_diff       = L5("Selisih", "Difference", "Diferencia", "Diferença", "الفرق"),
  col_reading    = L5("Pembacaan", "Reading", "Lectura", "Leitura", "التفسير"),
  col_hom_year   = L5("Tahun homicide", "Homicide year", "Año de homicidios", "Ano dos homicídios", "سنة جرائم القتل"),
  col_cat        = L5("Kategori", "Category", "Categoría", "Categoria", "الفئة"),
  col_loc        = L5("Lokasi", "Location", "Ubicación", "Localização", "الموقع"),
  col_fac        = L5("Fasilitas", "Facility", "Instalación", "Instalação", "المرفق"),
  col_cnt        = L5("Angka dilaporkan", "Reported figure", "Cifra reportada", "Número relatado", "الرقم المبلّغ عنه"),
  col_gro        = L5("Pertumbuhan GDP (%)", "GDP growth (%)", "Crecimiento del PIB (%)", "Crescimento do PIB (%)", "نمو الناتج المحلي (%)"),
  col_cap        = L5("GDP per kapita (US$)", "GDP per capita (US$)", "PIB per cápita (US$)", "PIB per capita (US$)", "نصيب الفرد (دولار)"),
  col_tgdp       = L5("Pariwisata % GDP", "Tourism % of GDP", "Turismo % del PIB", "Turismo % do PIB", "السياحة % من الناتج"),
  # ringkasan
  home_title     = L5("Tourism & Security: studi komparatif empat negara", "Tourism & Security: a four-country comparative study",
                      "Turismo y seguridad: estudio comparativo de cuatro países", "Turismo e segurança: estudo comparativo de quatro países",
                      "السياحة والأمن: دراسة مقارنة لأربع دول"),
  home_sub       = L5("Kolombia, Afrika Selatan, Brasil, dan Mesir dibandingkan dari sisi pariwisata, keamanan, kesiapan wisata halal, ekonomi, dan fasilitas umum. Data utama berasal dari World Bank, GMTI, dan US State Department.",
                      "Colombia, South Africa, Brazil and Egypt compared on tourism, security, halal-travel readiness, economy and public facilities. Main data come from the World Bank, GMTI and the US State Department.",
                      "Colombia, Sudáfrica, Brasil y Egipto comparados en turismo, seguridad, preparación para el turismo halal, economía e instalaciones públicas. Los datos principales provienen del Banco Mundial, el GMTI y el Departamento de Estado de EE. UU.",
                      "Colômbia, África do Sul, Brasil e Egito comparados em turismo, segurança, preparo para o turismo halal, economia e infraestrutura pública. Os dados principais vêm do Banco Mundial, do GMTI e do Departamento de Estado dos EUA.",
                      "مقارنة بين كولومبيا وجنوب أفريقيا والبرازيل ومصر من حيث السياحة والأمن وجاهزية السياحة الحلال والاقتصاد والمرافق العامة. تأتي البيانات الرئيسية من البنك الدولي ومؤشر GMTI ووزارة الخارجية الأمريكية."),
  kpi_arr        = L5("Kedatangan terbanyak", "Most arrivals", "Más llegadas", "Mais chegadas", "الأكثر وصولًا"),
  kpi_rec        = L5("Penerimaan tertinggi", "Highest receipts", "Mayores ingresos", "Maior receita", "أعلى إيرادات"),
  kpi_hom        = L5("Homicide rate terendah", "Lowest homicide rate", "Menor tasa de homicidios", "Menor taxa de homicídios", "أدنى معدل جرائم قتل"),
  kpi_gmti       = L5("Skor GMTI tertinggi", "Highest GMTI score", "Mayor puntuación GMTI", "Maior pontuação GMTI", "أعلى درجة GMTI"),
  home_tbl       = L5("Ringkasan per negara (nilai terbaru yang tersedia)", "Country snapshot (latest available values)",
                      "Resumen por país (últimos valores disponibles)", "Resumo por país (valores mais recentes disponíveis)",
                      "ملخص لكل دولة (أحدث القيم المتاحة)"),
  # A. pariwisata
  sub_tourism    = L5("Seberapa besar dan ke mana arah pariwisata di tiap negara.", "How large tourism is in each country and where it is heading.",
                      "Qué tan grande es el turismo en cada país y hacia dónde va.", "O tamanho do turismo em cada país e para onde ele caminha.",
                      "حجم السياحة في كل دولة والاتجاه الذي تسير نحوه."),
  c_arr          = L5("Kedatangan Wisatawan Internasional (juta)", "International Tourist Arrivals (million)", "Llegadas de turistas internacionales (millones)",
                      "Chegadas de turistas internacionais (milhões)", "وصول السياح الدوليين (مليون)"),
  c_rec          = L5("Penerimaan Pariwisata Internasional (US$ miliar)", "International Tourism Receipts (US$ billion)",
                      "Ingresos por turismo internacional (miles de millones US$)", "Receitas do turismo internacional (US$ bilhões)",
                      "إيرادات السياحة الدولية (مليار دولار)"),
  c_tgdp         = L5("Kontribusi Pariwisata terhadap GDP (%)", "Tourism Contribution to GDP (%)", "Contribución del turismo al PIB (%)",
                      "Contribuição do turismo para o PIB (%)", "مساهمة السياحة في الناتج المحلي (%)"),
  c_tgro         = L5("Pertumbuhan Pariwisata (%)", "Tourism Growth (%)", "Crecimiento del turismo (%)", "Crescimento do turismo (%)", "نمو السياحة (%)"),
  # B. keamanan
  sub_security   = L5("Kriminalitas, stabilitas politik, dan peringatan perjalanan.", "Crime, political stability and travel advisories.",
                      "Criminalidad, estabilidad política y alertas de viaje.", "Criminalidade, estabilidade política e alertas de viagem.",
                      "الجريمة والاستقرار السياسي وتحذيرات السفر."),
  c_hrate        = L5("Tingkat Pembunuhan Disengaja (per 100.000)", "Intentional Homicide Rate (per 100,000)", "Tasa de homicidios intencionales (por 100.000)",
                      "Taxa de homicídios intencionais (por 100.000)", "معدل القتل العمد (لكل 100 ألف)"),
  c_hcount       = L5("Jumlah Kasus Pembunuhan", "Homicide Count", "Número de homicidios", "Número de homicídios", "عدد جرائم القتل"),
  c_stab         = L5("Indeks Stabilitas Politik", "Political Stability Index", "Índice de estabilidad política", "Índice de estabilidade política", "مؤشر الاستقرار السياسي"),
  c_adv          = L5("Peringatan Perjalanan (US State Dept, kondisi 2026)", "Travel Risk Advisory (US State Dept, as of 2026)",
                      "Alerta de viaje (Dpto. de Estado de EE. UU., situación 2026)", "Alerta de viagem (Departamento de Estado dos EUA, situação em 2026)",
                      "تحذير السفر (وزارة الخارجية الأمريكية، وضع 2026)"),
  no_year_filter = L5("Skor GMTI dan level Travel Advisory tidak terpengaruh filter rentang tahun.",
                      "GMTI scores and Travel Advisory levels are not affected by the year-range filter.",
                      "Las puntuaciones GMTI y los niveles de alerta de viaje no se ven afectados por el filtro de años.",
                      "As pontuações GMTI e os níveis de alerta de viagem não são afetados pelo filtro de anos.",
                      "لا تتأثر درجات GMTI ومستويات تحذير السفر بمرشح الفترة الزمنية."),
  gtren_note     = L5("Garis terputus berarti edisi GMTI tahun itu tidak tersedia (mis. tidak ada edisi 2020).",
                      "A broken line means no GMTI edition is available for that year (e.g. there is no 2020 edition).",
                      "Una línea interrumpida indica que no hay edición del GMTI para ese año (p. ej., no hay edición de 2020).",
                      "Linha interrompida significa que não há edição do GMTI naquele ano (ex.: não há edição de 2020).",
                      "الخط المنقطع يعني عدم توفر إصدار GMTI لتلك السنة (مثلًا لا يوجد إصدار 2020)."),
  dt_search      = L5("Cari:", "Search:", "Buscar:", "Buscar:", "بحث:"),
  adv_l1         = L5("Normal", "Normal", "Normal", "Normal", "عادي"),
  adv_l2         = L5("Waspada", "Increased caution", "Mayor precaución", "Redobre a atenção", "مزيد من الحذر"),
  adv_l3         = L5("Pertimbangkan ulang", "Reconsider travel", "Reconsidere viajar", "Reconsidere a viagem", "أعد النظر في السفر"),
  adv_l4         = L5("Jangan bepergian", "Do not travel", "No viaje", "Não viaje", "لا تسافر"),
  adv_note       = L5("Level 1 normal, 2 tingkatkan kewaspadaan, 3 pertimbangkan ulang perjalanan, 4 jangan bepergian.",
                      "Level 1 normal, 2 exercise increased caution, 3 reconsider travel, 4 do not travel.",
                      "Nivel 1 normal, 2 mayor precaución, 3 reconsidere viajar, 4 no viaje.",
                      "Nível 1 normal, 2 redobre a atenção, 3 reconsidere a viagem, 4 não viaje.",
                      "المستوى 1 عادي، 2 توخَّ مزيدًا من الحذر، 3 أعد النظر في السفر، 4 لا تسافر."),
  not_verified   = L5("belum diverifikasi", "not yet verified", "aún sin verificar", "ainda não verificado", "لم يُتحقق منه بعد"),
  # C. halal
  sub_halal      = L5("Kesiapan destinasi bagi wisatawan Muslim: skor indeks, kesenjangan dengan popularitas, dan profil keamanan.",
                      "Destination readiness for Muslim travellers: index scores, the gap with popularity, and the security profile.",
                      "Preparación de los destinos para viajeros musulmanes: puntuaciones del índice, brecha con la popularidad y perfil de seguridad.",
                      "Preparo dos destinos para viajantes muçulmanos: pontuações do índice, diferença em relação à popularidade e perfil de segurança.",
                      "جاهزية الوجهات للمسافرين المسلمين: درجات المؤشر والفجوة مع الشعبية والملف الأمني."),
  gmti_na        = L5("Skor GMTI belum tersedia untuk negara yang dipilih.", "GMTI score is not yet available for the selected countries.",
                      "La puntuación GMTI aún no está disponible para los países seleccionados.", "A pontuação GMTI ainda não está disponível para os países selecionados.",
                      "درجة GMTI غير متاحة بعد للدول المختارة."),
  c_gskor        = L5("Skor GMTI terbaru per negara", "Latest GMTI score by country", "Última puntuación GMTI por país",
                      "Pontuação GMTI mais recente por país", "أحدث درجة GMTI لكل دولة"),
  c_gtren        = L5("Tren skor GMTI", "GMTI score trend", "Tendencia de la puntuación GMTI", "Tendência da pontuação GMTI", "اتجاه درجة GMTI"),
  c_ggap         = L5("Kesenjangan: popularitas vs kesiapan halal", "Gap: popularity vs halal readiness", "Brecha: popularidad vs preparación halal",
                      "Diferença: popularidade vs preparo halal", "الفجوة: الشعبية مقابل الجاهزية الحلال"),
  ggap_note      = L5("Sumbu horizontal: kedatangan wisatawan terbaru. Sumbu vertikal: skor GMTI.",
                      "Horizontal axis: latest tourist arrivals. Vertical axis: GMTI score.",
                      "Eje horizontal: llegadas de turistas más recientes. Eje vertical: puntuación GMTI.",
                      "Eixo horizontal: chegadas de turistas mais recentes. Eixo vertical: pontuação GMTI.",
                      "المحور الأفقي: أحدث أعداد السياح الوافدين. المحور العمودي: درجة GMTI."),
  kosong_gap     = L5("Perlu data kedatangan (tunggu unduhan World Bank selesai) dan skor GMTI.",
                      "Needs arrivals data (wait for the World Bank download to finish) and GMTI scores.",
                      "Se necesitan datos de llegadas (espera a que termine la descarga del Banco Mundial) y puntuaciones GMTI.",
                      "São necessários dados de chegadas (aguarde o download do Banco Mundial terminar) e pontuações GMTI.",
                      "يلزم توفر بيانات الوافدين (انتظر انتهاء تنزيل بيانات البنك الدولي) ودرجات GMTI."),
  c_grank        = L5("Peringkat kedatangan vs peringkat GMTI (di antara negara terpilih)", "Arrivals rank vs GMTI rank (among selected countries)",
                      "Ranking de llegadas vs ranking GMTI (entre los países seleccionados)", "Ranking de chegadas vs ranking GMTI (entre os países selecionados)",
                      "ترتيب الوافدين مقابل ترتيب GMTI (بين الدول المختارة)"),
  wait_arr_gmti  = L5("Menunggu data kedatangan dan skor GMTI", "Waiting for arrivals data and GMTI scores", "Esperando datos de llegadas y puntuaciones GMTI",
                      "Aguardando dados de chegadas e pontuações GMTI", "في انتظار بيانات الوافدين ودرجات GMTI"),
  read_better   = L5("Kesiapan halal lebih baik daripada popularitas", "Halal readiness is better than popularity", "La preparación halal supera a la popularidad",
                     "O preparo halal é melhor que a popularidade", "الجاهزية الحلال أفضل من الشعبية"),
  read_pop      = L5("Popularitas lebih besar daripada kesiapan halal", "Popularity exceeds halal readiness", "La popularidad supera a la preparación halal",
                     "A popularidade supera o preparo halal", "الشعبية أكبر من الجاهزية الحلال"),
  read_even     = L5("Sejalan", "In line", "En línea", "Alinhados", "متوازنان"),
  c_gprof        = L5("Profil Masalah 3: keamanan dan kesiapan halal", "Problem 3 profile: security and halal readiness",
                      "Perfil del problema 3: seguridad y preparación halal", "Perfil do problema 3: segurança e preparo halal",
                      "ملف المشكلة 3: الأمن والجاهزية الحلال"),
  gprof_note     = L5("Batas kategori memakai median negara terpilih. Dengan empat negara, baca sebagai pembagian relatif, bukan standar mutlak.",
                      "Category cut-offs use the median of the selected countries. With four countries, read this as a relative split, not an absolute standard.",
                      "Los umbrales de categoría usan la mediana de los países seleccionados. Con cuatro países, léelo como una división relativa, no como un estándar absoluto.",
                      "Os limites das categorias usam a mediana dos países selecionados. Com quatro países, leia como uma divisão relativa, não como um padrão absoluto.",
                      "تعتمد حدود الفئات على وسيط الدول المختارة. مع أربع دول، يُقرأ هذا كتقسيم نسبي وليس معيارًا مطلقًا."),
  wait_hom_gmti  = L5("Menunggu data homicide (unduhan World Bank) dan GMTI", "Waiting for homicide data (World Bank download) and GMTI",
                      "Esperando datos de homicidios (descarga del Banco Mundial) y GMTI", "Aguardando dados de homicídios (download do Banco Mundial) e GMTI",
                      "في انتظار بيانات جرائم القتل (تنزيل البنك الدولي) وبيانات GMTI"),
  cat1           = L5("Aman, fasilitas lebih lengkap", "Safer, better facilities", "Más seguro, mejores instalaciones", "Mais seguro, melhores instalações", "أكثر أمانًا، مرافق أفضل"),
  cat2           = L5("Fasilitas lebih lengkap, keamanan menantang", "Better facilities, challenging security", "Mejores instalaciones, seguridad desafiante",
                      "Melhores instalações, segurança desafiadora", "مرافق أفضل، أمن صعب"),
  cat3           = L5("Aman, fasilitas terbatas", "Safer, limited facilities", "Más seguro, instalaciones limitadas", "Mais seguro, instalações limitadas", "أكثر أمانًا، مرافق محدودة"),
  cat4           = L5("Keamanan menantang, fasilitas terbatas", "Challenging security, limited facilities", "Seguridad desafiante, instalaciones limitadas",
                      "Segurança desafiadora, instalações limitadas", "أمن صعب، مرافق محدودة"),
  c_glap         = L5("Jumlah fasilitas yang dilaporkan berbagai sumber", "Number of facilities reported by various sources",
                      "Número de instalaciones reportado por distintas fuentes", "Número de instalações relatado por diversas fontes",
                      "عدد المرافق المبلّغ عنها من مصادر مختلفة"),
  glap_note      = L5("Angka jumlah masjid berbeda jauh antarsumber dan antartahun, dan tidak ada definisi seragam. Ini menunjukkan informasi fasilitas ramah Muslim masih tersebar dan sulit dibandingkan, sehingga dashboard memakai skor GMTI sebagai ukuran utama.",
                      "Mosque counts differ widely between sources and years, and there is no common definition. This shows that information on Muslim-friendly facilities is still scattered and hard to compare, so the dashboard uses the GMTI score as its main measure.",
                      "Las cifras de mezquitas difieren mucho entre fuentes y años, y no existe una definición común. Esto muestra que la información sobre instalaciones aptas para musulmanes sigue dispersa y es difícil de comparar, por lo que el panel usa la puntuación GMTI como medida principal.",
                      "Os números de mesquitas variam muito entre fontes e anos, e não há uma definição comum. Isso mostra que a informação sobre instalações amigáveis a muçulmanos ainda é dispersa e difícil de comparar, por isso o painel usa a pontuação GMTI como medida principal.",
                      "تختلف أعداد المساجد اختلافًا كبيرًا بين المصادر والسنوات، ولا يوجد تعريف موحّد. وهذا يبيّن أن المعلومات عن المرافق الصديقة للمسلمين ما زالت مبعثرة ويصعب مقارنتها، لذلك تعتمد لوحة المعلومات درجة GMTI كمقياس رئيسي."),
  loc_cpt        = L5("Cape Town (Afrika Selatan)", "Cape Town (South Africa)", "Ciudad del Cabo (Sudáfrica)", "Cidade do Cabo (África do Sul)", "كيب تاون (جنوب أفريقيا)"),
  fac_m          = L5("Masjid", "Mosque", "Mezquita", "Mesquita", "مسجد"),
  fac_mbk        = L5("Masjid (Bo-Kaap saja)", "Mosque (Bo-Kaap only)", "Mezquita (solo Bo-Kaap)", "Mesquita (apenas Bo-Kaap)", "مسجد (حي بو-كاب فقط)"),
  cnt_150        = L5("lebih dari 150", "more than 150", "más de 150", "mais de 150", "أكثر من 150"),
  src_s1         = L5("ANBA (kantor berita Brasil-Arab)", "ANBA (Brazil-Arab news agency)", "ANBA (agencia de noticias Brasil-Árabe)",
                      "ANBA (agência de notícias Brasil-Países Árabes)", "ANBA (وكالة الأنباء البرازيلية العربية)"),
  src_s2         = L5("UNI, dikutip Qantara.de", "UNI, cited by Qantara.de", "UNI, citado por Qantara.de", "UNI, citado por Qantara.de", "UNI، نقلًا عن Qantara.de"),
  src_s3         = L5("Dawn.com, mengutip Pinto", "Dawn.com, quoting Pinto", "Dawn.com, citando a Pinto", "Dawn.com, citando Pinto", "Dawn.com، نقلًا عن Pinto"),
  src_s4         = L5("HalalTrip, panduan masjid Brasil", "HalalTrip, guide to Brazil's mosques", "HalalTrip, guía de mezquitas de Brasil",
                      "HalalTrip, guia de mesquitas do Brasil", "HalalTrip، دليل مساجد البرازيل"),
  src_s5         = L5("CEO Cape Town Tourism, dikutip Cathay Pacific", "CEO of Cape Town Tourism, cited by Cathay Pacific",
                      "CEO de Cape Town Tourism, citado por Cathay Pacific", "CEO da Cape Town Tourism, citado pela Cathay Pacific",
                      "الرئيس التنفيذي لـ Cape Town Tourism، نقلًا عن Cathay Pacific"),
  src_s6         = L5("British Muslim Magazine (2023)", "British Muslim Magazine (2023)", "British Muslim Magazine (2023)", "British Muslim Magazine (2023)", "British Muslim Magazine (2023)"),
  src_s7         = L5("Cape Town Tourism", "Cape Town Tourism", "Cape Town Tourism", "Cape Town Tourism", "Cape Town Tourism"),
  c_gpil         = L5("Pilar GMTI (Access, Communication, Environment, Services)", "GMTI pillars (Access, Communication, Environment, Services)",
                      "Pilares del GMTI (Access, Communication, Environment, Services)", "Pilares do GMTI (Access, Communication, Environment, Services)",
                      "ركائز GMTI (Access, Communication, Environment, Services)"),
  gpil_note      = L5("Hanya negara yang rincian pilarnya sudah tersedia pada data GMTI 2026.",
                      "Only countries with pillar breakdowns available in the 2026 GMTI data are shown.",
                      "Solo se muestran los países con desglose de pilares en los datos GMTI 2026.",
                      "Apenas países com detalhamento dos pilares nos dados GMTI 2026 são exibidos.",
                      "تظهر فقط الدول التي تتوفر لها تفاصيل الركائز في بيانات GMTI 2026."),
  kosong_pilar   = L5("Rincian pilar GMTI belum diisi untuk negara terpilih.", "GMTI pillar breakdown is not yet available for the selected countries.",
                      "El desglose de pilares del GMTI aún no está disponible para los países seleccionados.",
                      "O detalhamento dos pilares do GMTI ainda não está disponível para os países selecionados.",
                      "تفاصيل ركائز GMTI غير متاحة بعد للدول المختارة."),
  pil_access     = L5("Akses", "Access", "Acceso", "Acesso", "الوصول"),
  pil_comm       = L5("Komunikasi", "Communication", "Comunicación", "Comunicação", "التواصل"),
  pil_env        = L5("Lingkungan", "Environment", "Entorno", "Ambiente", "البيئة"),
  pil_serv       = L5("Layanan", "Services", "Servicios", "Serviços", "الخدمات"),
  # E. fasilitas umum
  sub_facilities = L5("Infrastruktur publik yang menopang wisatawan: konektivitas, komunikasi, kesehatan, dan layanan dasar.",
                      "Public infrastructure that supports travellers: connectivity, communication, health and basic services.",
                      "Infraestructura pública que respalda a los viajeros: conectividad, comunicación, salud y servicios básicos.",
                      "Infraestrutura pública que apoia os viajantes: conectividade, comunicação, saúde e serviços básicos.",
                      "البنية التحتية العامة الداعمة للمسافرين: الاتصال والتواصل والصحة والخدمات الأساسية."),
  c_air          = L5("Penumpang angkutan udara (juta)", "Air transport passengers (million)", "Pasajeros de transporte aéreo (millones)",
                      "Passageiros de transporte aéreo (milhões)", "ركاب النقل الجوي (مليون)"),
  c_net          = L5("Pengguna internet (% populasi)", "Internet users (% of population)", "Usuarios de internet (% de la población)",
                      "Usuários de internet (% da população)", "مستخدمو الإنترنت (% من السكان)"),
  c_bed          = L5("Tempat tidur rumah sakit (per 1.000 penduduk)", "Hospital beds (per 1,000 people)", "Camas de hospital (por 1.000 habitantes)",
                      "Leitos hospitalares (por 1.000 habitantes)", "أسرّة المستشفيات (لكل 1000 نسمة)"),
  c_mob          = L5("Langganan telepon seluler (per 100 penduduk)", "Mobile phone subscriptions (per 100 people)", "Suscripciones de telefonía móvil (por 100 habitantes)",
                      "Assinaturas de telefonia móvel (por 100 habitantes)", "اشتراكات الهاتف المحمول (لكل 100 نسمة)"),
  c_elc          = L5("Akses listrik (% populasi)", "Access to electricity (% of population)", "Acceso a electricidad (% de la población)",
                      "Acesso à eletricidade (% da população)", "الوصول إلى الكهرباء (% من السكان)"),
  c_wat          = L5("Akses air minum dasar (% populasi)", "Access to basic drinking water (% of population)", "Acceso a agua potable básica (% de la población)",
                      "Acesso a água potável básica (% da população)", "الوصول إلى مياه الشرب الأساسية (% من السكان)"),
  c_utab         = L5("Perbandingan nilai terbaru yang tersedia", "Comparison of latest available values", "Comparación de los últimos valores disponibles",
                      "Comparação dos valores mais recentes disponíveis", "مقارنة أحدث القيم المتاحة"),
  utab_note      = L5("Sumber: World Bank. Tahun terbaru tiap indikator bisa berbeda; tahun yang kosong berarti belum dilaporkan. Indikator ini menunjukkan kondisi nasional, bukan fasilitas di kawasan wisata tertentu.",
                      "Source: World Bank. The latest year can differ for each indicator; an empty value means it has not been reported. These indicators show national conditions, not facilities in a specific tourist area.",
                      "Fuente: Banco Mundial. El año más reciente puede variar según el indicador; un valor vacío significa que aún no se ha reportado. Estos indicadores reflejan las condiciones nacionales, no las instalaciones de una zona turística específica.",
                      "Fonte: Banco Mundial. O ano mais recente pode variar por indicador; valor vazio significa que ainda não foi informado. Esses indicadores mostram as condições nacionais, não as instalações de uma área turística específica.",
                      "المصدر: البنك الدولي. قد تختلف أحدث سنة لكل مؤشر؛ والقيمة الفارغة تعني أنها لم تُبلَّغ بعد. تعكس هذه المؤشرات الأوضاع الوطنية وليس المرافق في منطقة سياحية بعينها."),
  i_air          = L5("Penumpang udara (juta)", "Air passengers (million)", "Pasajeros aéreos (millones)", "Passageiros aéreos (milhões)", "الركاب الجويون (مليون)"),
  i_net          = L5("Pengguna internet (%)", "Internet users (%)", "Usuarios de internet (%)", "Usuários de internet (%)", "مستخدمو الإنترنت (%)"),
  i_bed          = L5("Tempat tidur RS per 1.000", "Hospital beds per 1,000", "Camas de hospital por 1.000", "Leitos hospitalares por 1.000", "أسرّة المستشفيات لكل 1000"),
  i_mob          = L5("Langganan seluler per 100", "Mobile subscriptions per 100", "Suscripciones móviles por 100", "Assinaturas móveis por 100", "اشتراكات الجوال لكل 100"),
  i_elc          = L5("Akses listrik (%)", "Electricity access (%)", "Acceso a electricidad (%)", "Acesso à eletricidade (%)", "الوصول إلى الكهرباء (%)"),
  i_wat          = L5("Air minum dasar (%)", "Basic drinking water (%)", "Agua potable básica (%)", "Água potável básica (%)", "مياه الشرب الأساسية (%)"),
  # D. ekonomi
  sub_economy    = L5("Konteks ekonomi untuk menafsirkan perbedaan antarnegara.", "Economic context for interpreting differences between countries.",
                      "Contexto económico para interpretar las diferencias entre países.", "Contexto econômico para interpretar as diferenças entre países.",
                      "السياق الاقتصادي لتفسير الفروق بين الدول."),
  c_ggro         = L5("Pertumbuhan GDP (%)", "GDP Growth (%)", "Crecimiento del PIB (%)", "Crescimento do PIB (%)", "نمو الناتج المحلي (%)"),
  c_gcap         = L5("GDP per Kapita (US$)", "GDP per Capita (US$)", "PIB per cápita (US$)", "PIB per capita (US$)", "نصيب الفرد من الناتج المحلي (دولار)"),
  c_etab         = L5("Perbandingan tahun terbaru", "Latest-year comparison", "Comparación del último año", "Comparação do ano mais recente", "مقارنة أحدث سنة"),
  # menu headbar: panduan, sumber data, tentang
  h_guide        = L5("Panduan", "Guide", "Guía", "Guia", "الدليل"),
  h_sources      = L5("Sumber Data", "Data Sources", "Fuentes de datos", "Fontes de dados", "مصادر البيانات"),
  h_about        = L5("Tentang", "About", "Acerca de", "Sobre", "حول"),
  m_close        = L5("Tutup", "Close", "Cerrar", "Fechar", "إغلاق"),
  guide_title    = L5("Cara membaca dashboard", "How to read this dashboard", "Cómo leer este panel", "Como ler este painel", "كيفية قراءة لوحة المعلومات"),
  guide_1        = L5("Pilih bagian di menu sidebar: Ringkasan, lalu A sampai E.",
                      "Pick a section in the sidebar menu: Overview, then A to E.",
                      "Elige una sección en el menú lateral: Resumen y luego de la A a la E.",
                      "Escolha uma seção no menu lateral: Visão geral e depois de A a E.",
                      "اختر قسمًا من القائمة الجانبية: نظرة عامة ثم من أ إلى هـ."),
  guide_2        = L5("Atur negara dan rentang tahun di sidebar; semua grafik dan tabel ikut berubah.",
                      "Set the countries and year range in the sidebar; every chart and table updates.",
                      "Ajusta los países y el rango de años en el menú lateral; todos los gráficos y tablas se actualizan.",
                      "Defina os países e o intervalo de anos na barra lateral; todos os gráficos e tabelas são atualizados.",
                      "حدّد الدول والفترة الزمنية من الشريط الجانبي؛ تتحدّث جميع الرسوم والجداول."),
  guide_3        = L5("Arahkan kursor ke grafik untuk melihat nilainya. Klik nama negara di legenda untuk menyembunyikan atau menampilkan garisnya.",
                      "Hover over a chart to see its values. Click a country name in the legend to hide or show its line.",
                      "Pasa el cursor sobre un gráfico para ver sus valores. Haz clic en el nombre de un país en la leyenda para ocultar o mostrar su línea.",
                      "Passe o cursor sobre um gráfico para ver os valores. Clique no nome de um país na legenda para ocultar ou mostrar sua linha.",
                      "مرّر المؤشر فوق الرسم لرؤية القيم. انقر على اسم دولة في مفتاح الرسم لإخفاء خطها أو إظهاره."),
  guide_4        = L5("Ganti bahasa lewat menu di pojok kanan atas, dan unduh data terfilter lewat tombol di sidebar.",
                      "Change the language from the menu at the top right, and download the filtered data with the button in the sidebar.",
                      "Cambia el idioma desde el menú de la esquina superior derecha y descarga los datos filtrados con el botón del menú lateral.",
                      "Mude o idioma pelo menu no canto superior direito e baixe os dados filtrados pelo botão na barra lateral.",
                      "غيّر اللغة من القائمة في أعلى اليمين، ونزّل البيانات المصفّاة بالزر الموجود في الشريط الجانبي."),
  guide_5        = L5("Nilai kosong berarti belum dilaporkan oleh sumbernya.",
                      "An empty value means the source has not reported it.",
                      "Un valor vacío significa que la fuente aún no lo ha reportado.",
                      "Valor vazio significa que a fonte ainda não o informou.",
                      "القيمة الفارغة تعني أن المصدر لم يُبلّغ عنها بعد."),
  src_title      = L5("Sumber data", "Data sources", "Fuentes de datos", "Fontes de dados", "مصادر البيانات"),
  src_1          = L5("World Bank, World Development Indicators (WDI): kedatangan dan penerimaan pariwisata, GDP, pertumbuhan GDP, homicide, populasi, penumpang udara, pengguna internet, tempat tidur RS, langganan seluler, akses listrik dan air. Diunduh otomatis saat aplikasi dijalankan.",
                      "World Bank, World Development Indicators (WDI): tourism arrivals and receipts, GDP, GDP growth, homicides, population, air passengers, internet users, hospital beds, mobile subscriptions, access to electricity and water. Downloaded automatically when the app starts.",
                      "Banco Mundial, Indicadores del Desarrollo Mundial (WDI): llegadas e ingresos por turismo, PIB, crecimiento del PIB, homicidios, población, pasajeros aéreos, usuarios de internet, camas de hospital, suscripciones móviles, acceso a electricidad y agua. Se descargan automáticamente al iniciar la app.",
                      "Banco Mundial, Indicadores de Desenvolvimento Mundial (WDI): chegadas e receitas do turismo, PIB, crescimento do PIB, homicídios, população, passageiros aéreos, usuários de internet, leitos hospitalares, assinaturas móveis, acesso a eletricidade e água. Baixados automaticamente quando o app inicia.",
                      "البنك الدولي، مؤشرات التنمية العالمية (WDI): وصول السياح وإيرادات السياحة، والناتج المحلي ونموه، وجرائم القتل، وعدد السكان، وركاب الطيران، ومستخدمو الإنترنت، وأسرّة المستشفيات، واشتراكات الجوال، والوصول إلى الكهرباء والمياه. تُنزَّل تلقائيًا عند تشغيل التطبيق."),
  src_2          = L5("World Bank, Worldwide Governance Indicators (WGI): indeks stabilitas politik (PV.EST).",
                      "World Bank, Worldwide Governance Indicators (WGI): political stability index (PV.EST).",
                      "Banco Mundial, Indicadores de Gobernanza Mundial (WGI): índice de estabilidad política (PV.EST).",
                      "Banco Mundial, Indicadores de Governança Mundial (WGI): índice de estabilidade política (PV.EST).",
                      "البنك الدولي، مؤشرات الحوكمة العالمية (WGI): مؤشر الاستقرار السياسي (PV.EST)."),
  src_3          = L5("Global Muslim Travel Index (GMTI), Mastercard-CrescentRating (crescentrating.com/insights/gmti), diakses 27 Nov 2026. Tidak ada edisi 2020. Afrika Selatan hanya tersedia untuk 2018, 2025, dan 2026.",
                      "Global Muslim Travel Index (GMTI), Mastercard-CrescentRating (crescentrating.com/insights/gmti), accessed 27 Nov 2026. There is no 2020 edition. South Africa is only available for 2018, 2025 and 2026.",
                      "Global Muslim Travel Index (GMTI), Mastercard-CrescentRating (crescentrating.com/insights/gmti), consultado el 27 nov 2026. No hay edición de 2020. Sudáfrica solo está disponible para 2018, 2025 y 2026.",
                      "Global Muslim Travel Index (GMTI), Mastercard-CrescentRating (crescentrating.com/insights/gmti), acessado em 27 nov 2026. Não há edição de 2020. A África do Sul só está disponível para 2018, 2025 e 2026.",
                      "المؤشر العالمي للسفر الإسلامي (GMTI)، ماستركارد-كريسنت ريتنغ (crescentrating.com/insights/gmti)، اطُّلع عليه في 27 نوفمبر 2026. لا يوجد إصدار لعام 2020. جنوب أفريقيا متاحة فقط لسنوات 2018 و2025 و2026."),
  src_4          = L5("Travel Advisory, US State Department (travel.state.gov). Tanggal terbit Afrika Selatan belum diverifikasi.",
                      "Travel Advisory, US State Department (travel.state.gov). The issue date for South Africa has not been verified.",
                      "Alerta de viaje del Departamento de Estado de EE. UU. (travel.state.gov). La fecha de emisión de Sudáfrica no ha sido verificada.",
                      "Alerta de viagem do Departamento de Estado dos EUA (travel.state.gov). A data de emissão da África do Sul não foi verificada.",
                      "تحذير السفر الصادر عن وزارة الخارجية الأمريكية (travel.state.gov). لم يُتحقق من تاريخ إصدار تحذير جنوب أفريقيا."),
  src_5          = L5("Jumlah masjid dan fasilitas: berbagai media dan lembaga pariwisata (lihat tabel di bagian C). Angkanya tidak seragam dan tidak dijumlahkan.",
                      "Mosque and facility counts: various media outlets and tourism bodies (see the table in section C). The figures are not uniform and are not added up.",
                      "Cifras de mezquitas e instalaciones: diversos medios y entidades de turismo (ver la tabla de la sección C). Las cifras no son uniformes y no se suman.",
                      "Números de mesquitas e instalações: diversos veículos de imprensa e órgãos de turismo (veja a tabela na seção C). Os números não são uniformes e não são somados.",
                      "أعداد المساجد والمرافق: وسائل إعلام وجهات سياحية متعددة (انظر الجدول في القسم ج). الأرقام غير موحّدة ولا تُجمع."),
  about_title    = L5("Tentang dashboard ini", "About this dashboard", "Acerca de este panel", "Sobre este painel", "حول لوحة المعلومات هذه"),
  about_1        = L5("Dashboard ini membandingkan Kolombia, Afrika Selatan, Brasil, dan Mesir untuk melihat bagaimana pariwisata, keamanan, dan kesiapan wisata halal saling berkaitan.",
                      "This dashboard compares Colombia, South Africa, Brazil and Egypt to show how tourism, security and halal-travel readiness relate to one another.",
                      "Este panel compara Colombia, Sudáfrica, Brasil y Egipto para mostrar cómo se relacionan el turismo, la seguridad y la preparación para el turismo halal.",
                      "Este painel compara Colômbia, África do Sul, Brasil e Egito para mostrar como turismo, segurança e preparo para o turismo halal se relacionam.",
                      "تقارن لوحة المعلومات هذه بين كولومبيا وجنوب أفريقيا والبرازيل ومصر لبيان العلاقة بين السياحة والأمن وجاهزية السياحة الحلال."),
  about_2        = L5("Dashboard terdiri dari Ringkasan dan lima bagian, A sampai E, yang bisa dibuka lewat sidebar.",
                      "The dashboard has an overview and five sections, A to E, which you can open from the sidebar.",
                      "El panel tiene un resumen y cinco secciones, de la A a la E, que puedes abrir desde el menú lateral.",
                      "O painel tem uma visão geral e cinco seções, de A a E, que podem ser abertas na barra lateral.",
                      "تتكوّن اللوحة من نظرة عامة وخمسة أقسام، من أ إلى هـ، يمكن فتحها من الشريط الجانبي."),
  about_3        = L5("Batasan: indikator World Bank bersifat nasional, bukan khusus kawasan wisata; peringkat dan skor GMTI tersedia per edisi tahunan; dan perbandingan hanya melibatkan empat negara, sehingga dibaca sebagai gambaran relatif.",
                      "Limitations: World Bank indicators are national, not specific to tourist areas; GMTI ranks and scores come per yearly edition; and the comparison covers only four countries, so read it as a relative picture.",
                      "Limitaciones: los indicadores del Banco Mundial son nacionales, no específicos de zonas turísticas; las posiciones y puntuaciones del GMTI se publican por edición anual; y la comparación abarca solo cuatro países, por lo que debe leerse como una imagen relativa.",
                      "Limitações: os indicadores do Banco Mundial são nacionais, não específicos de áreas turísticas; as posições e pontuações do GMTI saem por edição anual; e a comparação abrange apenas quatro países, portanto deve ser lida como um retrato relativo.",
                      "القيود: مؤشرات البنك الدولي وطنية وليست خاصة بالمناطق السياحية؛ وتصدر درجات GMTI وترتيبه في إصدارات سنوية؛ وتشمل المقارنة أربع دول فقط، لذا تُقرأ كصورة نسبية.")
)

tr <- function(key, lang) {
  v <- K[[key]]
  if (is.null(v)) return(key)
  out <- unname(v[lang])
  if (is.na(out)) unname(v["en"]) else out
}

# ---- CSS dan JS ------------------------------------------------------------
css <- r"---(
@import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap');
body,.main-header .logo,h1,h2,h3,h4,.box-title{font-family:'Inter',sans-serif!important;}

/* headbar */
.skin-blue .main-header .logo{background:#0B1A24;font-weight:700;letter-spacing:.2px;}
.skin-blue .main-header .logo:hover{background:#0B1A24;}
.skin-blue .main-header .navbar{background:#0B1A24;border-bottom:3px solid #0F766E;}
.main-header .navbar-custom-menu>.navbar-nav>li>a.action-button{color:#E8EEF2;padding:15px 14px;font-weight:600;font-size:13.5px;}
.main-header .navbar-custom-menu>.navbar-nav>li>a.action-button:hover{background:rgba(255,255,255,.08);color:#fff;}
.main-header .navbar-custom-menu a.action-button .fa,.main-header .navbar-custom-menu a.action-button svg{margin-right:6px;}
.lang-wrap{padding:8px 12px 0 6px;}
.lang-wrap .form-group{margin-bottom:0;}
.lang-wrap select{background:#13293A;color:#E8EEF2;border:1px solid #24425A;height:34px;font-size:13px;font-weight:500;}

/* sidebar */
.skin-blue .main-sidebar{background:#0F2230;}
.skin-blue .sidebar-menu>li>a{color:#B9C6CF;font-weight:500;padding:13px 16px;}
.skin-blue .sidebar-menu>li.active>a,.skin-blue .sidebar-menu>li:hover>a{
  background:linear-gradient(90deg,#0F766E,#0F2230);border-left-color:#F59E0B;color:#fff;}
.skin-blue .sidebar a{color:#B9C6CF;}
.sidebar .form-group label,.sidebar .control-label{color:#B9C6CF;font-size:12px;
  text-transform:uppercase;letter-spacing:.6px;}
.sidebar .checkbox label{color:#E8EEF2;text-transform:none;font-size:13px;letter-spacing:0;}
.dot{display:inline-block;width:10px;height:10px;border-radius:50%;margin-right:7px;}
.btn-unduh{display:block;width:calc(100% - 32px);margin:10px 16px;background:#F59E0B;color:#12202B!important;border:0;font-weight:700;}
.btn-reset{display:block;width:calc(100% - 32px);margin:14px 16px 0;background:transparent;border:1px solid #3B5368;color:#B9C6CF;font-weight:600;}
.btn-reset:hover{background:#17303F;color:#fff;}

/* konten */
.content-wrapper{background:#F3F1EB;}
.hero{background:linear-gradient(120deg,#0B1A24 0%,#0F766E 100%);color:#fff;
  border-radius:16px;padding:28px 32px;margin-bottom:18px;}
.hero h1{margin:0 0 8px;font-size:26px;font-weight:800;line-height:1.3;}
.hero p{margin:0;color:#CFE3E1;font-size:14.5px;max-width:900px;line-height:1.65;}
.judul{font-size:22px;font-weight:800;color:#12202B;margin:0 0 2px;}
.sub{color:#5A6775;margin:0 0 16px;font-size:14px;}
.kpi{background:#fff;border-radius:14px;padding:18px 20px;margin-bottom:16px;
  box-shadow:0 2px 8px rgba(18,32,43,.06);border-top:4px solid var(--c);}
.kpi .l{font-size:12px;color:#5A6775;font-weight:600;text-transform:uppercase;letter-spacing:.5px;}
.kpi .v{font-size:28px;font-weight:800;color:#12202B;margin:6px 0 2px;}
.kpi .s{font-size:12.5px;color:#5B6773;}
.box{border-radius:14px;border-top:0;box-shadow:0 2px 8px rgba(18,32,43,.06);}
.box-header .box-title{font-size:15px;font-weight:700;color:#12202B;}
.catatan{background:#FFF7E6;border-left:4px solid #F59E0B;padding:12px 16px;
  border-radius:10px;margin-bottom:16px;color:#5B4210;font-size:13px;}
.note{font-size:12.5px;color:#5B6773;margin:10px 0 0;}
.foot{text-align:center;font-size:12.5px;color:#5B6773;padding:10px 0 20px;}
.dataTables_wrapper{font-size:13px;}
.modal-body ol,.modal-body ul{padding-left:20px;line-height:1.75;}
.modal-body p{line-height:1.7;}

/* bahasa Arab: hanya area konten dan jendela dialog yang dibalik */
body.rtl .content-wrapper,body.rtl .modal-content{direction:rtl;text-align:right;}
body.rtl .modal-body ol,body.rtl .modal-body ul{padding-left:0;padding-right:20px;}

/* tambahan: sidebar lebih ringkas agar filter terlihat tanpa scroll */
.skin-blue .sidebar-menu>li>a{padding:9px 16px;}
.sidebar .form-group{margin-bottom:6px;}
.sidebar .checkbox{margin:3px 0;}
/* tambahan: insight otomatis, badge level, hover kartu */
.insight{background:#E8F5F3;border-left:4px solid #0F766E;padding:10px 14px;border-radius:10px;
  margin-bottom:14px;color:#134E4A;font-size:13.5px;line-height:1.55;}
.insight .fa,.insight svg{margin-right:8px;color:#0F766E;}
.badge-adv{color:#fff;font-weight:700;padding:3px 10px;border-radius:999px;font-size:12px;white-space:nowrap;}
.adv-legend{display:flex;flex-wrap:wrap;gap:6px;margin:10px 0 0;}
.box{transition:transform .15s,box-shadow .15s;}
.box:hover{transform:translateY(-2px);box-shadow:0 6px 16px rgba(18,32,43,.10);}
.cc-list li{margin-bottom:8px;line-height:1.65;}
.opp-card{background:#fff;border:1px solid #E2E8EC;border-top:4px solid #0F766E;border-radius:14px;padding:18px 20px;margin-bottom:12px;}
.opp-card.guide{border-top-color:#F59E0B;}
.opp-card h4{margin:0 0 8px;font-weight:700;color:#12202B;font-size:16px;}
.opp-card p{margin:0 0 10px;color:#3B4A59;line-height:1.65;font-size:13.5px;}
.fly{display:flex;flex-wrap:wrap;align-items:stretch;gap:10px;}
.fly-step{flex:1 1 170px;background:#F8FAFB;border:1px solid #E2E8EC;border-radius:12px;padding:14px;
  font-size:13px;line-height:1.55;color:#2B3846;}
.fly-step .n{display:inline-block;width:24px;height:24px;border-radius:50%;background:#0F766E;color:#fff;
  text-align:center;line-height:24px;font-weight:700;font-size:12px;margin-right:8px;}
.fly-arrow{align-self:center;font-size:22px;color:#0F766E;}
body.rtl .fly-arrow{transform:scaleX(-1);}
body.rtl .fly-step .n{margin-right:0;margin-left:8px;}
body.rtl .insight{border-left:0;border-right:4px solid #0F766E;}
/* SafarSafe: Peluang Usaha */
.sec-h{display:flex;align-items:center;gap:10px;font-size:17px;font-weight:800;color:#12202B;margin:26px 0 12px;}
.sec-sub{margin:4px 0 8px;font-size:14px;color:#12202B;}
.sec-h .n{display:inline-block;flex:0 0 auto;width:26px;height:26px;border-radius:50%;background:#0F766E;color:#fff;
  text-align:center;line-height:26px;font-weight:700;font-size:13px;}
.sf-hero{background:linear-gradient(135deg,#0B1A24,#0F2230);color:#fff;border-radius:16px;padding:28px 26px;
  margin-bottom:8px;box-shadow:0 4px 14px rgba(11,26,36,.18);}
.sf-logo{font-size:34px;font-weight:800;letter-spacing:-.5px;line-height:1.1;}
.sf-logo .s2{color:#2DD4BF;}
.sf-tag{font-size:16px;font-style:italic;color:#FBBF24;margin:6px 0 12px;}
.sf-one{font-size:15px;line-height:1.6;color:#E2E8F0;margin:0 0 12px;max-width:760px;}
.sf-chip{display:inline-block;background:rgba(245,158,11,.16);color:#FCD34D;border:1px solid rgba(245,158,11,.5);
  border-radius:999px;padding:3px 12px;font-size:12px;font-weight:600;}
.sf-name{font-size:12px;color:#94A3B8;margin:12px 0 0;}
.opp-card ul{margin:0 0 10px;padding-left:18px;color:#3B4A59;font-size:13.5px;line-height:1.65;}
.opp-card .sub-t{font-size:12px;font-weight:700;color:#0F766E;margin:-2px 0 8px;}
.opp-card .rev-l{font-size:12px;font-weight:700;color:#5A6775;margin:6px 0 2px;}
.opp-card.risk{border-top-color:#EA580C;}
.price-tbd{display:inline-block;background:#F1F5F9;color:#475569;border:1px solid #CBD5E1;border-radius:999px;
  padding:3px 12px;font-size:12px;font-weight:600;}
.tl{display:grid;grid-template-columns:repeat(3,1fr);gap:12px;}
.tl-item{background:#F8FAFB;border:1px solid #E2E8EC;border-top:4px solid #0F766E;border-radius:12px;padding:14px 16px;}
.tl-ph{font-weight:800;color:#0F766E;font-size:14px;margin-bottom:6px;}
.tl-item p{margin:0;font-size:13.5px;line-height:1.6;color:#2B3846;}
@media(max-width:767px){.tl{grid-template-columns:1fr;}.sf-logo{font-size:28px;}.sf-hero{padding:22px 18px;}}
body.rtl .opp-card ul{padding-left:0;padding-right:18px;}
)---"

js <- r"---(
(function () {
  function reg() {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler('setlang', function (m) {
        document.documentElement.setAttribute('lang', m.lang);
        document.body.classList.toggle('rtl', !!m.rtl);
      });
    } else { setTimeout(reg, 50); }
  }
  reg();
  $(document).on('shiny:connected', function () {
    var l = null;
    try { l = localStorage.getItem('dash_lang'); } catch (e) {}
    if (l) Shiny.setInputValue('lang_init', l);
  });
  $(document).on('change', '#lang', function () {
    try { localStorage.setItem('dash_lang', this.value); } catch (e) {}
  });
})();
)---"

# ---- Helper ---------------------------------------------------------------
adv_cols <- c("#16A34A", "#CA8A04", "#EA580C", "#DC2626")
GRID <- "#ECE9E0"
TXT  <- "#2B3846"

fmt_num <- function(x, digits = 1, lang = "id") {
  if (length(x) == 0 || is.na(x)) return("-")
  lat <- lang %in% c("id", "es", "pt")
  format(round(x, digits), big.mark = if (lat) "." else ",",
         decimal.mark = if (lat) "," else ".", nsmall = digits, trim = TRUE)
}
kpi_card <- function(label, nilai, sub, warna) {
  div(class = "kpi", style = paste0("--c:", warna),
      div(class = "l", label), div(class = "v", nilai), div(class = "s", sub))
}
baris_kpi <- function(kartu)
  fluidRow(lapply(kartu, function(k) column(max(3, floor(12 / length(kartu))), k)))
kepala <- function(judul, sub) tagList(div(class = "judul", judul), div(class = "sub", sub))
grafik <- function(judul, id, tinggi = 310, catatan = NULL, lebar = 6)
  box(width = lebar, title = judul, plotlyOutput(id, height = tinggi),
      if (!is.null(catatan)) p(class = "note", catatan))
tabel <- function(judul, id, catatan = NULL, lebar = 12)
  box(width = lebar, title = judul, DTOutput(id),
      if (!is.null(catatan)) p(class = "note", catatan))

# ---- UI -------------------------------------------------------------------
ui <- dashboardPage(
  skin = "blue",
  # Headbar: menu berbeda dari sidebar (Panduan, Sumber Data, Tentang) + pilihan bahasa
  dashboardHeader(
    title = "Tourism & Security", titleWidth = 250,
    tags$li(class = "dropdown",
            actionLink("go_guide", tagList(icon("circle-info"), textOutput("h_guide", inline = TRUE)))),
    tags$li(class = "dropdown",
            actionLink("go_sources", tagList(icon("database"), textOutput("h_sources", inline = TRUE)))),
    tags$li(class = "dropdown",
            actionLink("go_about", tagList(icon("circle-question"), textOutput("h_about", inline = TRUE)))),
    tags$li(class = "dropdown",
            div(class = "lang-wrap",
                selectInput("lang", NULL, choices = LANG_CHOICES, selected = "id",
                            width = "165px", selectize = FALSE)))
  ),
  # Sidebar: menu bagian dashboard + filter
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      id = "tabs",
      menuItem(textOutput("nav_home", inline = TRUE),       tabName = "home",       icon = icon("house"), selected = TRUE),
      menuItem(textOutput("nav_tourism", inline = TRUE),    tabName = "pariwisata", icon = icon("plane")),
      menuItem(textOutput("nav_security", inline = TRUE),   tabName = "keamanan",   icon = icon("shield-halved")),
      menuItem(textOutput("nav_halal", inline = TRUE),      tabName = "halal",      icon = icon("mosque")),
      menuItem(textOutput("nav_economy", inline = TRUE),    tabName = "ekonomi",    icon = icon("chart-line")),
      menuItem(textOutput("nav_facilities", inline = TRUE), tabName = "umum",       icon = icon("building")),
      menuItem(textOutput("nav_opp", inline = TRUE),        tabName = "peluang",    icon = icon("rocket")),
      menuItem(textOutput("nav_conclusion", inline = TRUE), tabName = "kesimpulan", icon = icon("clipboard-check"))
    ),
    hr(style = "border-color:#1E3342"),
    checkboxGroupInput("negara", "Negara", choices = negara_list, selected = negara_list),
    sliderInput("tahun", "Rentang tahun", min = th_min, max = th_max,
                value = c(th_min, th_max), sep = "", step = 1),
    uiOutput("dl_ui")
  ),
  dashboardBody(
    tags$head(tags$style(HTML(css)), tags$script(HTML(js))),
    tabItems(
      tabItem("home",       uiOutput("pg_home")),
      tabItem("pariwisata", uiOutput("pg_pariwisata")),
      tabItem("keamanan",   uiOutput("pg_keamanan")),
      tabItem("halal",      uiOutput("pg_halal")),
      tabItem("ekonomi",    uiOutput("pg_ekonomi")),
      tabItem("umum",       uiOutput("pg_umum")),
      tabItem("peluang",    uiOutput("pg_peluang")),
      tabItem("kesimpulan", uiOutput("pg_kesimpulan"))
    )
  )
)

# ---- Server ---------------------------------------------------------------
server <- function(input, output, session) {
  
  # --- bahasa ---
  lang <- reactive({
    l <- input$lang
    if (is.null(l) || !(l %in% LANG_CODES)) "id" else l
  })
  tx <- function(key) tr(key, lang())
  tn <- function(x) vapply(as.character(x), function(n) {
    v <- NEG[[n]]
    if (is.null(v)) n else unname(v[lang()])
  }, character(1), USE.NAMES = FALSE)
  palet_t <- reactive(setNames(unname(palet), tn(names(palet))))
  pilih <- function() validate(need(length(input$negara) > 0, tx("pick_country")))
  
  observeEvent(input$lang_init, {
    if (input$lang_init %in% LANG_CODES) updateSelectInput(session, "lang", selected = input$lang_init)
  }, once = TRUE)
  
  observeEvent(lang(), {
    session$sendCustomMessage("setlang", list(lang = lang(), rtl = identical(lang(), "ar")))
    updateCheckboxGroupInput(session, "negara", label = tx("f_country"),
                             choiceNames = lapply(negara_list, function(n)
                               tagList(span(class = "dot", style = paste0("background:", palet[[n]])), tn(n))),
                             choiceValues = negara_list,
                             selected = if (is.null(input$negara)) character(0) else input$negara)
    updateSliderInput(session, "tahun", label = tx("f_years"))
  })
  
  observeEvent(input$reset, {
    updateCheckboxGroupInput(session, "negara", selected = negara_list)
    updateSliderInput(session, "tahun", value = c(th_min, th_max))
  })
  
  # --- teks menu sidebar dan headbar ---
  output$nav_home       <- renderText(tx("nav_home"))
  output$nav_tourism    <- renderText(tx("nav_tourism"))
  output$nav_security   <- renderText(tx("nav_security"))
  output$nav_halal      <- renderText(tx("nav_halal"))
  output$nav_economy    <- renderText(tx("nav_economy"))
  output$nav_facilities <- renderText(tx("nav_facilities"))
  output$nav_conclusion <- renderText(tx("nav_conclusion"))
  output$nav_opp        <- renderText(tx("nav_opp"))
  output$h_guide        <- renderText(tx("h_guide"))
  output$h_sources      <- renderText(tx("h_sources"))
  output$h_about        <- renderText(tx("h_about"))
  output$dl_ui <- renderUI(tagList(
    actionButton("reset", tx("f_reset"), icon = icon("rotate-left"), class = "btn-reset"),
    downloadButton("unduh", tx("f_download"), class = "btn-unduh")))
  
  # --- menu headbar: dialog Panduan, Sumber Data, Tentang ---
  observeEvent(input$go_guide, showModal(modalDialog(
    title = tx("guide_title"), easyClose = TRUE, footer = modalButton(tx("m_close")),
    tags$ol(lapply(paste0("guide_", 1:5), function(k) tags$li(tx(k)))))))
  observeEvent(input$go_sources, showModal(modalDialog(
    title = tx("src_title"), easyClose = TRUE, size = "l", footer = modalButton(tx("m_close")),
    tags$ul(lapply(paste0("src_", 1:5), function(k) tags$li(tx(k)))))))
  observeEvent(input$go_about, showModal(modalDialog(
    title = tx("about_title"), easyClose = TRUE, footer = modalButton(tx("m_close")),
    p(tx("about_1")), p(tx("about_2")), p(tx("about_3")))))
  
  # --- data reaktif ---
  # slider tahun diberi jeda 400 ms agar grafik tidak dihitung ulang di setiap geseran
  tahun_d <- debounce(reactive(input$tahun), 400)
  dp <- reactive({
    pilih()
    th <- tahun_d(); req(th)
    data_p %>% filter(negara %in% input$negara,
                      tahun >= th[1], tahun <= th[2])
  })
  output$unduh <- downloadHandler(
    filename = function() paste0("data_pariwisata_", Sys.Date(), ".csv"),
    content = function(file) write.csv(dp(), file, row.names = FALSE))
  
  gm <- reactive({
    pilih()
    data_g %>% filter(negara %in% input$negara, !is.na(skor)) %>%
      group_by(negara) %>% slice_max(tahun, n = 1, with_ties = FALSE) %>% ungroup()
  })
  terbaru <- function(kol) {
    dp() %>% filter(!is.na(.data[[kol]])) %>% group_by(negara) %>%
      slice_max(tahun, n = 1, with_ties = FALSE) %>% ungroup() %>%
      transmute(negara, tahun, nilai = .data[[kol]])
  }
  arr_terbaru <- reactive(terbaru("arrivals") %>% rename(arrivals = nilai, th_arr = tahun))
  hom_terbaru <- reactive(terbaru("homicide_rate") %>% rename(homicide = nilai, th_hom = tahun))
  
  # --- helper grafik dan tabel (ikut bahasa) ---
  tema <- function(p) p %>% layout(
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
    font = list(color = TXT, family = "Inter, system-ui, sans-serif")) %>%
    config(displayModeBar = "hover", displaylogo = FALSE,
           modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d", "zoomIn2d", "zoomOut2d"),
           toImageButtonOptions = list(format = "png", scale = 2))
  kosong <- function(pesan = tx("no_data")) plotly_empty() %>%
    layout(title = list(text = pesan, font = list(size = 13, color = "#5B6773"))) %>%
    config(displayModeBar = FALSE)
  garis <- function(d, y, ytitle, ukuran = "", skala_log = FALSE, ref = NULL, covid = TRUE) {
    d <- d[!is.na(d[[y]]), ]
    if (nrow(d) == 0) return(kosong())
    yf <- as.formula(paste0("~", y)); th_all <- max(d$tahun)
    # label di ujung garis; tahun ditulis bila data negara itu berhenti lebih awal
    ujung <- d %>% group_by(negara) %>% slice_max(tahun, n = 1, with_ties = FALSE) %>% ungroup()
    ujung$label <- ifelse(ujung$tahun < th_all, paste0(tn(ujung$negara), " (", ujung$tahun, ")"), tn(ujung$negara))
    ujung$negara <- tn(ujung$negara)
    d$negara <- tn(d$negara)
    shp <- list()
    if (covid && min(d$tahun) <= 2020 && th_all >= 2020)
      shp <- c(shp, list(list(type = "rect", xref = "x", yref = "paper", x0 = 2019.5, x1 = 2021.5, y0 = 0, y1 = 1,
                              fillcolor = "rgba(100,116,139,.10)", line = list(width = 0), layer = "below")))
    if (!is.null(ref))
      shp <- c(shp, list(list(type = "line", xref = "paper", yref = "y", x0 = 0, x1 = 1, y0 = ref, y1 = ref,
                              line = list(color = "#94A3B8", width = 1.5, dash = "dot"))))
    plot_ly(d, x = ~tahun, y = yf, color = ~negara,
            colors = palet_t(), type = "scatter", mode = "lines+markers",
            line = list(width = 3), marker = list(size = 7),
            hovertemplate = paste0("%{y:,.2f} ", ukuran, "<extra>%{fullData.name}</extra>")) %>%
      add_trace(data = ujung, x = ~tahun, y = yf, text = ~label, inherit = FALSE,
                type = "scatter", mode = "text", textposition = "middle right", cliponaxis = FALSE,
                textfont = list(size = 12, color = unname(palet_t()[ujung$negara])),
                showlegend = FALSE, hoverinfo = "skip") %>%
      layout(shapes = shp, margin = list(r = 125),
             xaxis = list(title = "", dtick = 1, gridcolor = GRID, range = c(min(d$tahun) - .4, th_all + 1.6)),
             yaxis = list(title = ytitle, gridcolor = GRID, type = if (skala_log) "log" else "linear"),
             legend = list(orientation = "h", y = -0.15), hovermode = "x unified") %>% tema()
  }
  dt <- function(d, opts = list(), ...) {
    pl <- if (is.null(opts$pageLength)) 10 else opts$pageLength
    datatable(d, rownames = FALSE, class = "stripe hover", ...,
              options = c(list(dom = if (NROW(d) > pl) "ftp" else "t", ordering = FALSE,
                               language = list(emptyTable = tx("no_data"), search = tx("dt_search"))), opts))
  }
  warna_adv <- function(tbl, kol) formatStyle(tbl, kol, color = "white", fontWeight = "bold",
                                              backgroundColor = styleEqual(1:4, adv_cols))
  
  # nilai slider bobot (default 5; tetap saat halaman dirender ulang karena ganti bahasa)
  bw <- function(id) isolate(if (is.null(input[[id]])) 5 else input[[id]])
  # --- halaman (judul, subjudul, kartu) ikut bahasa ---
  output$pg_home <- renderUI(tagList(
    div(class = "hero", h1(tx("home_title")), p(tx("home_sub"))),
    if (!ada_p) div(class = "catatan", tx("wb_fail")),
    uiOutput("home_kpi"),
    fluidRow(
      box(width = 4, title = tx("c_bobot"),
          sliderInput("w_k", tx("rd_sec"),   0, 10, bw("w_k"), step = 1),
          sliderInput("w_h", tx("rd_halal"), 0, 10, bw("w_h"), step = 1),
          sliderInput("w_p", tx("rd_tour"),  0, 10, bw("w_p"), step = 1),
          sliderInput("w_d", tx("rd_dig"),   0, 10, bw("w_d"), step = 1),
          p(class = "note", tx("radar_note"))),
      box(width = 8, title = tx("c_radar"), plotlyOutput("radar", height = 400))),
    fluidRow(tabel(tx("home_tbl"), "home_tab")),
    div(class = "foot", tx("foot"))))
  
  output$pg_pariwisata <- renderUI(tagList(
    kepala(tx("nav_tourism"), tx("sub_tourism")),
    if (!ada_p) div(class = "catatan", tx("wb_fail")),
    uiOutput("ins_p"),
    fluidRow(grafik(tx("c_arr"), "p_arr"), grafik(tx("c_rec"), "p_rec")),
    fluidRow(grafik(tx("c_tgdp"), "p_gdp"), grafik(tx("c_tgro"), "p_gro")),
    fluidRow(grafik(tx("c_idx"), "p_idx", 320, tx("idx_note"), lebar = 12))))
  
  output$pg_keamanan <- renderUI(tagList(
    kepala(tx("nav_security"), tx("sub_security")),
    uiOutput("ins_k"),
    fluidRow(grafik(tx("c_hrate"), "k_rate"),
             box(width = 6, title = tx("c_hcount"),
                 checkboxInput("log_cnt", tx("log_scale"), value = isTRUE(isolate(input$log_cnt))),
                 plotlyOutput("k_count", height = 280))),
    fluidRow(grafik(tx("c_stab"), "k_stab_g"), tabel(tx("c_adv"), "k_adv", paste(tx("adv_note"), tx("no_year_filter")), lebar = 6)),
    fluidRow(grafik(tx("c_bubble"), "k_bubble", 380, tx("bubble_note")),
             box(width = 6, title = tx("c_map"), plotlyOutput("k_map", height = 380),
                 div(class = "adv-legend", lapply(1:4, function(i)
                   span(class = "badge-adv", style = paste0("background:", adv_cols[i]),
                        paste0(tx("col_level"), " ", i, " \u00b7 ", tx(paste0("adv_l", i)))))),
                 p(class = "note", tx("no_year_filter"))))))
  
  output$pg_halal <- renderUI(tagList(
    kepala(tx("nav_halal"), tx("sub_halal")),
    p(class = "note", icon("filter"), " ", tx("no_year_filter")),
    uiOutput("ins_h"),
    uiOutput("h_kpi"),
    fluidRow(grafik(tx("c_gskor"), "h_skor", 320), grafik(tx("c_gtren"), "h_tren", 320, tx("gtren_note"))),
    fluidRow(grafik(tx("c_ggap"), "h_gap", 340, tx("ggap_note")), tabel(tx("c_grank"), "h_selisih", lebar = 6)),
    fluidRow(tabel(tx("c_gprof"), "h_profil", tx("gprof_note"))),
    fluidRow(tabel(tx("c_glap"), "h_lapor", tx("glap_note"))),
    fluidRow(grafik(tx("c_gpil"), "h_pilar", 320, tx("gpil_note"), lebar = 12))))
  
  output$pg_ekonomi <- renderUI(tagList(
    kepala(tx("nav_economy"), tx("sub_economy")),
    fluidRow(grafik(tx("c_ggro"), "e_gro", 320), grafik(tx("c_gcap"), "e_cap", 320)),
    fluidRow(tabel(tx("c_etab"), "e_tab"))))
  
  output$pg_umum <- renderUI(tagList(
    kepala(tx("nav_facilities"), tx("sub_facilities")),
    fluidRow(grafik(tx("c_air"), "u_air", 290), grafik(tx("c_net"), "u_net", 290)),
    fluidRow(grafik(tx("c_bed"), "u_bed", 290), grafik(tx("c_mob"), "u_mob", 290)),
    fluidRow(grafik(tx("c_elc"), "u_elc", 290), grafik(tx("c_wat"), "u_wat", 290)),
    fluidRow(tabel(tx("c_utab"), "u_tab", tx("utab_note")))))
  
  output$pg_kesimpulan <- renderUI(tagList(
    kepala(tx("nav_conclusion"), tx("sub_conclusion")),
    fluidRow(box(width = 12, title = tx("cc_find_t"), uiOutput("cc_find"))),
    fluidRow(box(width = 6, title = tx("cc_impl_t"),
                 tags$ul(class = "cc-list", lapply(paste0("cc_impl_", 1:3), function(k) tags$li(tx(k))))),
             box(width = 6, title = tx("cc_lim_t"), p(tx("about_3")))),
    div(class = "foot", tx("foot"))))
  
  # --- skor komposit dan radar (Ringkasan) ---
  mm <- function(x, inv = FALSE) {
    if (all(is.na(x)) || diff(range(x, na.rm = TRUE)) == 0) return(ifelse(is.na(x), NA_real_, .5))
    r <- (x - min(x, na.rm = TRUE)) / diff(range(x, na.rm = TRUE)); if (inv) 1 - r else r
  }
  pilar <- reactive({
    pilih()
    w <- c(input$w_k, input$w_h, input$w_p, input$w_d)
    if (length(w) != 4 || any(is.na(w))) w <- rep(5, 4)
    d <- dp() %>% group_by(negara) %>%
      summarise(hom = last(na.omit(homicide_rate)), stab = last(na.omit(political_stability)),
                arr = last(na.omit(arrivals)), net = last(na.omit(internet_users)), .groups = "drop") %>%
      left_join(gm() %>% select(negara, gmti = skor), by = "negara")
    d$sec <- rowMeans(cbind(mm(d$hom, TRUE), mm(d$stab)), na.rm = TRUE)
    d$sec[is.nan(d$sec)] <- NA_real_
    d$halal <- mm(d$gmti); d$tour <- mm(d$arr); d$dig <- mm(d$net)
    P <- as.matrix(d[, c("sec", "halal", "tour", "dig")])
    W <- matrix(w, nrow(P), 4, byrow = TRUE); W[is.na(P)] <- 0; P[is.na(P)] <- 0
    d$skor <- 100 * rowSums(P * W) / pmax(1e-9, rowSums(W))
    d
  })
  output$radar <- renderPlotly({
    d <- pilar()
    th <- c(tx("rd_sec"), tx("rd_halal"), tx("rd_tour"), tx("rd_dig"))
    p <- plot_ly(type = "scatterpolar", mode = "lines+markers", fill = "toself")
    for (i in seq_len(nrow(d))) {
      col <- palet[[d$negara[i]]]
      v <- unlist(d[i, c("sec", "halal", "tour", "dig")]); v[is.na(v)] <- 0
      p <- add_trace(p, r = c(v, v[1]), theta = c(th, th[1]),
                     name = paste0(tn(d$negara[i]), " (", round(d$skor[i]), ")"),
                     line = list(color = col, width = 3), marker = list(color = col),
                     fillcolor = paste0("rgba(", paste(col2rgb(col), collapse = ","), ",0.16)"))
    }
    p %>% layout(polar = list(radialaxis = list(range = c(0, 1), showticklabels = FALSE, gridcolor = GRID)),
                 legend = list(orientation = "h", y = -0.1)) %>% tema()
  })
  
  # --- insight otomatis ---
  ins_div <- function(teks) div(class = "insight", icon("lightbulb"), teks)
  output$ins_p <- renderUI({
    req(length(input$negara) > 0)
    d <- arr_terbaru(); if (nrow(d) == 0) return(NULL)
    r <- d[which.max(d$arrivals), ]
    ins_div(sprintf(tx("ins_arr"), tn(r$negara), fmt_num(r$arrivals, 1, lang()), r$th_arr))
  })
  output$ins_k <- renderUI({
    req(length(input$negara) > 0)
    d <- hom_terbaru(); if (nrow(d) < 2) return(NULL)
    lo <- d[which.min(d$homicide), ]; hi <- d[which.max(d$homicide), ]
    ins_div(sprintf(tx("ins_hom"), tn(lo$negara), fmt_num(lo$homicide, 1, lang()), lo$th_hom,
                    tn(hi$negara), fmt_num(hi$homicide, 1, lang()), hi$th_hom))
  })
  output$ins_h <- renderUI({
    req(length(input$negara) > 0)
    g <- gm(); if (nrow(g) == 0) return(NULL)
    r <- g[which.max(g$skor), ]
    ins_div(sprintf(tx("ins_gmti"), tn(r$negara), fmt_num(r$skor, if (r$skor == round(r$skor)) 0 else 1, lang()), r$tahun))
  })
  
  # --- Kesimpulan (otomatis dari data yang difilter) ---
  output$cc_find <- renderUI({
    req(length(input$negara) > 0)
    item <- list()
    a <- arr_terbaru()
    if (nrow(a) > 0) { r <- a[which.max(a$arrivals), ]
    item <- c(item, list(sprintf(tx("ins_arr"), tn(r$negara), fmt_num(r$arrivals, 1, lang()), r$th_arr))) }
    h <- hom_terbaru()
    if (nrow(h) >= 2) { lo <- h[which.min(h$homicide), ]; hi <- h[which.max(h$homicide), ]
    item <- c(item, list(sprintf(tx("ins_hom"), tn(lo$negara), fmt_num(lo$homicide, 1, lang()), lo$th_hom,
                                 tn(hi$negara), fmt_num(hi$homicide, 1, lang()), hi$th_hom))) }
    g <- gm()
    if (nrow(g) > 0) { r <- g[which.max(g$skor), ]
    item <- c(item, list(sprintf(tx("ins_gmti"), tn(r$negara), fmt_num(r$skor, if (r$skor == round(r$skor)) 0 else 1, lang()), r$tahun))) }
    pk <- pilar()
    if (nrow(pk) > 1) { r <- pk[which.max(pk$skor), ]
    item <- c(item, list(sprintf(tx("cc_comp"), tn(r$negara), fmt_num(r$skor, 0, lang())))) }
    ad <- data_a %>% filter(negara %in% input$negara, !is.na(level), level >= 3)
    if (nrow(ad) > 0)
      item <- c(item, list(sprintf(tx("cc_adv"), paste(tn(ad$negara), collapse = ", "))))
    if (length(item) == 0) return(p(tx("no_data")))
    tags$ul(class = "cc-list", lapply(item, tags$li))
  })
  
  # --- Peluang Usaha ---
  alur <- function(keys) {
    el <- list()
    for (i in seq_along(keys)) {
      if (i > 1) el <- c(el, list(div(class = "fly-arrow", HTML("&rarr;"))))
      el <- c(el, list(div(class = "fly-step", span(class = "n", i), tx(keys[i]))))
    }
    div(class = "fly", el)
  }
  sec <- function(n, key) div(class = "sec-h", span(class = "n", n), tx(key))
  # pilar GMTI terlemah (nilai terendah) di antara negara yang diberikan
  pil_min <- function(daftar) {
    g <- data_g %>% filter(negara %in% daftar, !is.na(akses)) %>%
      group_by(negara) %>% slice_max(tahun, n = 1, with_ties = FALSE) %>% ungroup()
    if (nrow(g) == 0) return(NULL)
    M <- as.matrix(g[, c("akses", "komunikasi", "lingkungan", "layanan")])
    ix <- which(M == min(M, na.rm = TRUE), arr.ind = TRUE)[1, ]
    nm <- c(tx("pil_access"), tx("pil_comm"), tx("pil_env"), tx("pil_serv"))
    list(negara = g$negara[ix[["row"]]], pilar = nm[ix[["col"]]], skor = M[ix[["row"]], ix[["col"]]])
  }
  output$pg_peluang <- renderUI({
    pg <- pil_min(negara_list)   # contoh celah: semua negara, tidak mengikuti filter
    gap_txt <- if (!is.null(pg))
      p(class = "note", icon("circle-info"), " ",
        sprintf(tx("prob_gap"), pg$pilar, tn(pg$negara), fmt_num(pg$skor, 0, lang())))
    daftar <- function(keys) tags$ul(lapply(keys, function(k) tags$li(tx(k))))
    produk <- function(kelas, judul, sub, desc, rev, extra = NULL)
      div(class = paste("opp-card", kelas), h4(judul), div(class = "sub-t", tx(sub)), p(tx(desc)),
          div(class = "rev-l", tx("col_rev")), daftar(rev),
          span(class = "price-tbd", tx("price_tbd")), extra)
    tv <- tags$table(class = "table table-striped",
                     tags$thead(tags$tr(tags$th(tx("col_asm")), tags$th(tx("col_prove")), tags$th(tx("col_stat")))),
                     tags$tbody(lapply(1:3, function(i)
                       tags$tr(tags$td(tx(paste0("asm_", i))), tags$td(tx(paste0("prf_", i))),
                               tags$td(span(class = "badge-adv", style = "background:#64748B", tx("st_untested")))))))
    risiko <- function(i)
      column(6, div(class = "opp-card risk", h4(tx(paste0("rk", i, "_t"))),
                    p(tags$b(paste0(tx("lbl_mit"), ": ")), tx(paste0("rk", i, "_m")))))
    tagList(
      # 1. Profil usaha
      div(class = "sf-hero",
          div(class = "sf-logo", span(BRAND_A), span(class = "s2", BRAND_B)),
          div(class = "sf-tag", tx("sf_tag")),
          p(class = "sf-one", tx("sf_one")),
          span(class = "sf-chip", tx("sf_prelim")),
          p(class = "sf-name", tx("sf_namechk"))),
      # 2. Masalah, solusi, target pasar
      sec(2, "sec2"),
      fluidRow(
        column(4, div(class = "opp-card", h4(tx("h_prob")), p(tx("t_prob")), gap_txt)),
        column(4, div(class = "opp-card", h4(tx("h_sol")),  p(tx("t_sol")))),
        column(4, div(class = "opp-card", h4(tx("h_tgt")),  p(tx("t_tgt"))))),
      # 3. Dua produk dan pendapatannya
      sec(3, "sec3"),
      fluidRow(
        column(6, produk("", paste(BRAND, "Index"), "p1_sub", "p1_d", paste0("p1_r", 1:3))),
        column(6, produk("guide", paste(BRAND, "Guide"), "p2_sub", "p2_d", paste0("p2_r", 1:3),
                         extra = div(style = "margin-top:12px",
                                     if (nzchar(WEB_GUIDE_URL))
                                       tags$a(href = WEB_GUIDE_URL, target = "_blank", class = "btn btn-warning", tx("btn_guide"))
                                     else p(class = "note", tx("guide_soon")))))),
      p(class = "note", tx("sf_nodata")),
      # 4. Bukti dari data (mengikuti filter negara)
      sec(4, "sec4"),
      div(class = "catatan", tx("opp_hyp"), " ", tx("opp_need"), " ", tx("evid_filter")),
      uiOutput("opp_ins"),
      uiOutput("opp_kpi"),
      fluidRow(grafik(tx("c_oppmx"), "opp_mx", 400, tx("oppmx_note"), lebar = 7),
               tabel(tx("c_oppil"), "opp_pil", lebar = 5)),
      fluidRow(tabel(tx("c_opptab"), "opp_tab", tx("opp_note"))),
      # 5. Rencana validasi dan risiko
      sec(5, "sec5"),
      fluidRow(box(width = 12, title = tx("c_valtab"), div(style = "overflow-x:auto", tv))),
      p(class = "sec-sub", tags$b(tx("c_risk"))),
      fluidRow(risiko(1), risiko(2)),
      fluidRow(risiko(3), risiko(4)),
      # 6. Tahapan pengembangan
      sec(6, "c_road"),
      fluidRow(box(width = 12, title = tx("c_road"),
                   div(class = "tl", lapply(1:3, function(i)
                     div(class = "tl-item", div(class = "tl-ph", tx(paste0("ph_", i, "_t"))), p(tx(paste0("ph_", i, "_d")))))),
                   p(class = "note", tx("rm_note")))),
      div(class = "foot", tx("foot")))
  })
  output$opp_ins <- renderUI({
    pilih()
    pm <- pil_min(input$negara)
    if (is.null(pm)) return(NULL)
    ins_div(sprintf(tx("ins_guide"), pm$pilar, tn(pm$negara), fmt_num(pm$skor, 0, lang())))
  })
  
  peluang <- reactive({
    pilih()
    d <- inner_join(arr_terbaru(), gm() %>% select(negara, gmti = skor), by = "negara") %>%
      left_join(hom_terbaru() %>% select(negara, homicide), by = "negara") %>%
      left_join(data_a %>% select(negara, advisory = level), by = "negara")
    if (nrow(d) == 0) return(d)
    d$skor <- 100 * rowMeans(cbind(1 - mm(d$gmti), mm(d$arrivals)), na.rm = TRUE)
    mh <- median(d$homicide, na.rm = TRUE)
    d$risk <- (!is.na(d$homicide) & d$homicide > mh) + (!is.na(d$advisory) & d$advisory >= 3)
    mg <- median(d$gmti); ma <- median(d$arrivals)
    d$dir <- if (nrow(d) < 2) rep("-", nrow(d)) else
      ifelse(d$gmti >= mg, tx("dir_sell"),
             ifelse(d$arrivals >= ma, tx("dir_fill"), paste0(tx("dir_fill"), "; ", tx("dir_pilot"))))
    d$dir <- ifelse(d$risk == 2 & d$dir != "-", paste0(d$dir, "; ", tx("dir_safe")), d$dir)
    d %>% arrange(desc(skor))
  })
  output$opp_kpi <- renderUI({
    d <- peluang()
    if (nrow(d) == 0) return(div(class = "catatan", tx("gmti_na")))
    top <- d[which.max(d$skor), ]; gap <- d[which.min(d$gmti), ]
    l3 <- data_a %>% filter(negara %in% input$negara, !is.na(level), level >= 3)
    baris_kpi(list(
      kpi_card(tx("kpi_opp"), tn(top$negara), paste0(fmt_num(top$skor, 0, lang()), " / 100"), palet[[top$negara]]),
      kpi_card(tx("kpi_gap"), tn(gap$negara), paste0("GMTI ", fmt_num(gap$gmti, if (gap$gmti == round(gap$gmti)) 0 else 1, lang())), palet[[gap$negara]]),
      kpi_card(tx("kpi_lvl3"), nrow(l3), if (nrow(l3) > 0) paste(tn(l3$negara), collapse = ", ") else "-", "#EA580C")))
  })
  output$opp_mx <- renderPlotly({
    d <- peluang()
    validate(need(nrow(d) > 0, tx("wait_arr_gmti")))
    d$nm <- tn(d$negara)
    d$sz <- ifelse(is.na(d$homicide), 1, d$homicide)
    d$tip <- paste0(d$nm, "<br>GMTI: ", d$gmti, "<br>", tx("col_arr"), ": ", round(d$arrivals, 1),
                    "<br>", tx("col_hom"), ": ", ifelse(is.na(d$homicide), "-", round(d$homicide, 1)))
    gar <- list(color = "#94A3B8", width = 1.2, dash = "dash")
    shp <- if (nrow(d) >= 2) list(
      list(type = "line", xref = "x", yref = "paper", x0 = median(d$gmti), x1 = median(d$gmti), y0 = 0, y1 = 1, line = gar),
      list(type = "line", xref = "paper", yref = "y", x0 = 0, x1 = 1, y0 = median(d$arrivals), y1 = median(d$arrivals), line = gar)) else list()
    ann <- list(
      list(xref = "paper", yref = "paper", x = 0.01, y = 0.99, xanchor = "left", yanchor = "top",
           text = tx("q_fill"), showarrow = FALSE, font = list(size = 11, color = "#64748B")),
      list(xref = "paper", yref = "paper", x = 0.99, y = 0.99, xanchor = "right", yanchor = "top",
           text = tx("q_sell"), showarrow = FALSE, font = list(size = 11, color = "#64748B")))
    plot_ly(d, x = ~gmti, y = ~arrivals, size = ~sz, sizes = c(18, 55), color = ~nm, colors = palet_t(),
            text = ~nm, hovertext = ~tip, hoverinfo = "text", type = "scatter", mode = "markers+text",
            textposition = "top center", showlegend = FALSE,
            marker = list(opacity = .85, line = list(color = "#FFFFFF", width = 1.5))) %>%
      layout(shapes = shp, annotations = ann,
             xaxis = list(title = tx("y_gmti_short"), gridcolor = GRID,
                          range = c(max(0, min(d$gmti) - 15), min(100, max(d$gmti) + 15))),
             yaxis = list(title = tx("x_arrivals"), gridcolor = GRID, range = c(0, max(d$arrivals) * 1.25))) %>% tema()
  })
  output$opp_pil <- renderDT({
    pilih()
    g <- data_g %>% filter(negara %in% input$negara, !is.na(akses)) %>%
      group_by(negara) %>% slice_max(tahun, n = 1, with_ties = FALSE) %>% ungroup()
    if (nrow(g) == 0) return(dt(setNames(data.frame(tx("kosong_pilar")), "Info")))
    nm <- c(tx("pil_access"), tx("pil_comm"), tx("pil_env"), tx("pil_serv"))
    M <- as.matrix(g[, c("akses", "komunikasi", "lingkungan", "layanan")])
    k <- unname(apply(M, 1, which.min))
    d <- data.frame(tn(g$negara), nm[k], M[cbind(seq_len(nrow(M)), k)], g$tahun,
                    check.names = FALSE, stringsAsFactors = FALSE)
    names(d) <- c(tx("col_country"), tx("col_weak"), tx("col_pscore"), tx("col_year"))
    dt(d, list(scrollX = TRUE))
  })
  output$opp_tab <- renderDT({
    d <- peluang()
    if (nrow(d) == 0) return(dt(setNames(data.frame(tx("wait_arr_gmti")), "Info")))
    rk <- sprintf('<span class="badge-adv" style="background:%s">%s</span>',
                  c("#16A34A", "#CA8A04", "#DC2626")[d$risk + 1],
                  c(tx("risk_low"), tx("risk_mid"), tx("risk_high"))[d$risk + 1])
    o <- data.frame(tn(d$negara), d$gmti, round(d$arrivals, 1), round(d$homicide, 1), d$advisory,
                    round(d$skor), rk, d$dir, check.names = FALSE, stringsAsFactors = FALSE)
    names(o) <- c(tx("col_country"), tx("col_gmti"), tx("col_arr"), tx("col_hom"), tx("col_adv"),
                  tx("col_opp"), tx("col_risk"), tx("col_dir"))
    dt(o, list(scrollX = TRUE), escape = FALSE)
  })
  
  # --- Ringkasan ---
  output$home_kpi <- renderUI({
    g <- gm()
    mk <- function(label, df, satuan, rendah = FALSE) {
      if (nrow(df) == 0) return(kpi_card(label, "-", "", "#94A3B8"))
      r <- if (rendah) df[which.min(df$nilai), ] else df[which.max(df$nilai), ]
      kpi_card(label, satuan(r$nilai),
               paste(tn(r$negara), "\u00B7", sprintf(tx("fmt_year"), r$tahun)), palet[[r$negara]])
    }
    gdf <- g %>% transmute(negara, tahun, nilai = skor)
    baris_kpi(list(
      mk(tx("kpi_arr"), terbaru("arrivals"), function(v) paste(fmt_num(v, 1, lang()), tx("u_million"))),
      mk(tx("kpi_rec"), terbaru("receipts"), function(v) paste("US$", fmt_num(v, 1, lang()), tx("u_bn"))),
      mk(tx("kpi_hom"), terbaru("homicide_rate"), function(v) fmt_num(v, 1, lang()), rendah = TRUE),
      mk(tx("kpi_gmti"), gdf, function(v) paste0(fmt_num(v, if (v == round(v)) 0 else 1, lang()), " / 100"))))
  })
  
  output$home_tab <- renderDT({
    pilih()
    ks <- negara_list[negara_list %in% input$negara]
    s <- data.frame(negara = ks, stringsAsFactors = FALSE) %>%
      left_join(terbaru("arrivals") %>% select(negara, arrivals = nilai), by = "negara") %>%
      left_join(terbaru("receipts") %>% select(negara, receipts = nilai), by = "negara") %>%
      left_join(terbaru("homicide_rate") %>% select(negara, homicide = nilai), by = "negara") %>%
      left_join(gm() %>% select(negara, gmti = skor), by = "negara") %>%
      left_join(data_a %>% select(negara, advisory = level), by = "negara")
    d <- data.frame(tn(s$negara), round(s$arrivals, 1), round(s$receipts, 1),
                    round(s$homicide, 1), s$gmti, s$advisory,
                    check.names = FALSE, stringsAsFactors = FALSE)
    names(d) <- c(tx("col_country"), tx("col_arr"), tx("col_rec"), tx("col_hom"), tx("col_gmti"), tx("col_adv"))
    warna_adv(dt(d, list(scrollX = TRUE)), names(d)[6])
  })
  
  # --- A. Pariwisata ---
  output$p_arr <- renderPlotly(garis(dp(), "arrivals", tx("y_million"), tx("u_million")))
  output$p_rec <- renderPlotly(garis(dp(), "receipts", tx("y_usd_bn"), tx("u_bn")))
  output$p_gdp <- renderPlotly(garis(dp(), "tourism_gdp_pct", tx("y_pct_gdp"), "%"))
  output$p_gro <- renderPlotly(garis(dp(), "tourism_growth", tx("y_pct_year"), "%"))
  output$p_idx <- renderPlotly({
    pilih()
    d <- data_p %>% filter(negara %in% input$negara, !is.na(arrivals)) %>% group_by(negara) %>%
      mutate(idx = arrivals / first(arrivals[tahun == 2019]) * 100) %>% ungroup() %>%
      filter(tahun >= tahun_d()[1], tahun <= tahun_d()[2])
    garis(d, "idx", tx("y_idx2019"), "", ref = 100)
  })
  
  # --- B. Keamanan ---
  output$k_rate   <- renderPlotly(garis(dp(), "homicide_rate", tx("y_per100k"), ""))
  output$k_count  <- renderPlotly(garis(dp(), "homicide_count", tx("y_cases"), "", skala_log = isTRUE(input$log_cnt)))
  output$k_bubble <- renderPlotly({
    d <- dp() %>% filter(!is.na(homicide_rate), !is.na(arrivals), !is.na(receipts))
    validate(need(nrow(d) > 0, tx("no_data")))
    d$negara <- tn(d$negara)
    d$tip <- paste0(d$negara, " (", d$tahun, ")<br>", round(d$homicide_rate, 1), " / 100.000<br>",
                    round(d$arrivals, 1), " ", tx("u_million"), "<br>US$ ", round(d$receipts, 1), " ", tx("u_bn"))
    plot_ly(d, x = ~homicide_rate, y = ~arrivals, size = ~receipts, sizes = c(14, 60),
            color = ~negara, colors = palet_t(),
            frame = ~tahun, text = ~tip, hoverinfo = "text", type = "scatter", mode = "markers",
            marker = list(opacity = .8)) %>%
      layout(xaxis = list(title = tx("y_per100k"), gridcolor = GRID, rangemode = "tozero"),
             yaxis = list(title = tx("y_million"), gridcolor = GRID, rangemode = "tozero"),
             legend = list(orientation = "h", y = -0.3)) %>%
      animation_opts(700, redraw = FALSE) %>%
      animation_slider(currentvalue = list(prefix = "")) %>% tema()
  })
  output$k_map <- renderPlotly({
    pilih()
    iso_n <- c("Kolombia" = "COL", "Afrika Selatan" = "ZAF", "Brasil" = "BRA", "Mesir" = "EGY")
    d <- data_a %>% filter(negara %in% input$negara, !is.na(level))
    validate(need(nrow(d) > 0, tx("no_data")))
    d$iso <- unname(iso_n[d$negara])
    d$tip <- paste0(tn(d$negara), ": ", tx("col_level"), " ", d$level)
    plot_ly(d, type = "choropleth", locations = ~iso, z = ~level, zmin = 1, zmax = 4,
            text = ~tip, hoverinfo = "text", showscale = FALSE,
            colorscale = list(c(0, "#16A34A"), c(.33, "#CA8A04"), c(.66, "#EA580C"), c(1, "#DC2626")),
            marker = list(line = list(color = "#FFFFFF", width = 1))) %>%
      layout(geo = list(fitbounds = "locations", showframe = FALSE, bgcolor = "rgba(0,0,0,0)",
                        showland = TRUE, landcolor = "#E5E7EB", showcountries = TRUE, countrycolor = "#FFFFFF",
                        showcoastlines = FALSE, projection = list(type = "natural earth"))) %>% tema()
  })
  output$k_stab_g <- renderPlotly(garis(dp(), "political_stability", tx("y_index"), ""))
  output$k_adv <- renderDT({
    pilih()
    d <- data_a %>% filter(negara %in% input$negara) %>%
      transmute(tn(negara),
                ifelse(is.na(level), "-", sprintf('<span class="badge-adv" style="background:%s">%s %s</span>',
                                                  adv_cols[pmax(1, pmin(4, level))], tx("col_level"), level)),
                ifelse(is.na(tanggal_terbit), tx("not_verified"), tanggal_terbit), sumber)
    names(d) <- c(tx("col_country"), tx("col_level"), tx("col_issued"), tx("col_source"))
    dt(d, list(scrollX = TRUE), escape = FALSE)
  })
  
  # --- C. Halal Tourism ---
  output$h_kpi <- renderUI({
    g <- gm()
    if (nrow(g) == 0) return(div(class = "catatan", tx("gmti_na")))
    kartu <- lapply(seq_len(nrow(g)), function(k) {
      sk <- g$skor[k]
      kpi_card(paste("GMTI", tn(g$negara[k])),
               paste0(fmt_num(sk, if (sk == round(sk)) 0 else 1, lang()), " / 100"),
               sprintf(tx("fmt_rank"), ifelse(is.na(g$peringkat[k]), "-", g$peringkat[k]), g$tahun[k]),
               palet[[g$negara[k]]])
    })
    baris_kpi(kartu)
  })
  
  output$h_skor <- renderPlotly({
    g <- gm(); if (nrow(g) == 0) return(kosong())
    g$negara <- tn(g$negara)
    plot_ly(g, x = ~skor, y = ~reorder(negara, skor), color = ~negara, colors = palet_t(),
            type = "bar", orientation = "h", showlegend = FALSE,
            text = ~paste0(skor, " (", tahun, ")"), textposition = "outside") %>%
      layout(xaxis = list(title = tx("y_gmti"), range = c(0, 100), gridcolor = GRID),
             yaxis = list(title = "")) %>% tema()
  })
  output$h_tren <- renderPlotly({
    pilih()
    g <- data_g %>% filter(negara %in% input$negara, !is.na(skor))
    if (nrow(g) == 0) return(kosong())
    # lengkapi tahun tanpa edisi dengan NA agar garis terputus (tidak menyambung semu)
    g <- left_join(expand.grid(negara = unique(g$negara), tahun = seq(min(g$tahun), max(g$tahun)),
                               stringsAsFactors = FALSE), g, by = c("negara", "tahun"))
    g$negara <- tn(g$negara)
    plot_ly(g, x = ~tahun, y = ~skor, color = ~negara, colors = palet_t(),
            type = "scatter", mode = "lines+markers", connectgaps = FALSE,
            line = list(width = 3), marker = list(size = 8)) %>%
      layout(xaxis = list(title = "", dtick = 1, gridcolor = GRID),
             yaxis = list(title = tx("y_gmti_short"), gridcolor = GRID),
             legend = list(orientation = "h", y = -0.15)) %>% tema()
  })
  output$h_gap <- renderPlotly({
    d <- inner_join(arr_terbaru(), gm() %>% select(negara, skor), by = "negara")
    if (nrow(d) == 0) return(kosong(tx("kosong_gap")))
    d$negara <- tn(d$negara)
    plot_ly(d, x = ~arrivals, y = ~skor, color = ~negara, colors = palet_t(), text = ~negara,
            type = "scatter", mode = "markers+text", textposition = "top center",
            marker = list(size = 20), showlegend = FALSE) %>%
      layout(xaxis = list(title = tx("x_arrivals"), gridcolor = GRID),
             yaxis = list(title = tx("y_gmti_short"), gridcolor = GRID)) %>% tema()
  })
  output$h_selisih <- renderDT({
    d <- inner_join(arr_terbaru(), gm() %>% select(negara, skor), by = "negara")
    if (nrow(d) == 0) return(dt(setNames(data.frame(tx("wait_arr_gmti")), "Info")))
    d <- d %>% mutate(rk_arr = rank(-arrivals), rk_gmti = rank(-skor), selisih = rk_arr - rk_gmti,
                      baca = case_when(
                        selisih > 0 ~ tx("read_better"),
                        selisih < 0 ~ tx("read_pop"),
                        TRUE ~ tx("read_even"))) %>%
      transmute(tn(negara), round(arrivals, 1), th_arr, rk_arr, rk_gmti, baca)
    names(d) <- c(tx("col_country"), tx("col_arr"), tx("col_year"),
                  tx("col_rank_arr"), tx("col_rank_gmti"), tx("col_reading"))
    dt(d, list(scrollX = TRUE))
  })
  output$h_profil <- renderDT({
    d <- inner_join(hom_terbaru(), gm() %>% select(negara, gmti = skor), by = "negara") %>%
      left_join(data_a %>% select(negara, advisory = level), by = "negara")
    if (nrow(d) == 0) return(dt(setNames(data.frame(tx("wait_hom_gmti")), "Info")))
    n <- nrow(d); mh <- median(d$homicide); mg <- median(d$gmti)
    d <- d %>% mutate(kat = case_when(
      n < 2 ~ "-",
      homicide <= mh & gmti >= mg ~ tx("cat1"),
      homicide > mh & gmti >= mg ~ tx("cat2"),
      homicide <= mh & gmti < mg ~ tx("cat3"),
      TRUE ~ tx("cat4"))) %>%
      transmute(tn(negara), round(homicide, 1), th_hom, gmti, advisory, kat)
    names(d) <- c(tx("col_country"), tx("col_hom"), tx("col_hom_year"),
                  tx("col_gmti"), tx("col_adv"), tx("col_cat"))
    dt(d, list(scrollX = TRUE))
  })
  output$h_lapor <- renderDT({
    d <- data.frame(
      ifelse(data_lap$loc == "bra", tn("Brasil"), tx("loc_cpt")),
      vapply(data_lap$fac, function(f) tx(paste0("fac_", f)), character(1), USE.NAMES = FALSE),
      ifelse(data_lap$cnt == "150+", tx("cnt_150"), data_lap$cnt),
      vapply(data_lap$src, function(s) tx(paste0("src_", s)), character(1), USE.NAMES = FALSE),
      check.names = FALSE, stringsAsFactors = FALSE)
    names(d) <- c(tx("col_loc"), tx("col_fac"), tx("col_cnt"), tx("col_source"))
    dt(d, list(pageLength = 10, scrollX = TRUE))
  })
  output$h_pilar <- renderPlotly({
    pilih()
    g <- data_g %>% filter(negara %in% input$negara, !is.na(akses)) %>%
      group_by(negara) %>% slice_max(tahun, n = 1, with_ties = FALSE) %>% ungroup()
    if (nrow(g) == 0) return(kosong(tx("kosong_pilar")))
    g$negara <- tn(g$negara)
    plot_ly(g, x = ~negara, y = ~akses, type = "bar", name = tx("pil_access"), marker = list(color = "#0F766E")) %>%
      add_trace(y = ~komunikasi, name = tx("pil_comm"), marker = list(color = "#F59E0B")) %>%
      add_trace(y = ~lingkungan, name = tx("pil_env"), marker = list(color = "#6366F1")) %>%
      add_trace(y = ~layanan, name = tx("pil_serv"), marker = list(color = "#EF4444")) %>%
      layout(barmode = "group", xaxis = list(title = ""),
             yaxis = list(title = tx("y_score100"), range = c(0, 100), gridcolor = GRID),
             legend = list(orientation = "h", y = -0.15)) %>% tema()
  })
  
  # --- E. Fasilitas umum ---
  output$u_air <- renderPlotly(garis(dp(), "air_passengers", tx("y_pax"), tx("u_million")))
  output$u_net <- renderPlotly(garis(dp(), "internet_users", tx("y_pct_pop"), "%"))
  output$u_bed <- renderPlotly(garis(dp(), "hospital_beds", tx("y_per1000"), ""))
  output$u_mob <- renderPlotly(garis(dp(), "mobile_subs", tx("y_per100"), ""))
  output$u_elc <- renderPlotly(garis(dp(), "electricity_access", tx("y_pct_pop"), "%"))
  output$u_wat <- renderPlotly(garis(dp(), "water_access", tx("y_pct_pop"), "%"))
  output$u_tab <- renderDT({
    d <- dp()
    kolom <- c("air_passengers", "internet_users", "hospital_beds", "mobile_subs", "electricity_access", "water_access")
    nama  <- c(tx("i_air"), tx("i_net"), tx("i_bed"), tx("i_mob"), tx("i_elc"), tx("i_wat"))
    ks <- negara_list[negara_list %in% input$negara]
    hasil <- data.frame(tn(ks), check.names = FALSE, stringsAsFactors = FALSE)
    names(hasil) <- tx("col_country")
    for (m in seq_along(kolom)) {
      hasil[[nama[m]]] <- unname(sapply(ks, function(n) {
        v <- d[d$negara == n & !is.na(d[[kolom[m]]]), , drop = FALSE]
        if (nrow(v) == 0) NA_real_ else round(v[[kolom[m]]][which.max(v$tahun)], 1)
      }))
    }
    dt(hasil, list(scrollX = TRUE))
  })
  
  # --- D. Ekonomi ---
  output$e_gro <- renderPlotly(garis(dp(), "gdp_growth", tx("y_gdp_growth"), "%"))
  output$e_cap <- renderPlotly(garis(dp(), "gdp_per_capita", "US$", "US$"))
  output$e_tab <- renderDT({
    d <- dp() %>% filter(!is.na(gdp_growth) | !is.na(gdp_per_capita) | !is.na(tourism_gdp_pct)) %>%
      group_by(negara) %>% slice_max(tahun, n = 1, with_ties = FALSE) %>% ungroup() %>%
      transmute(tn(negara), tahun, round(gdp_growth, 1), round(gdp_per_capita, 0), round(tourism_gdp_pct, 2))
    names(d) <- c(tx("col_country"), tx("col_year"), tx("col_gro"), tx("col_cap"), tx("col_tgdp"))
    dt(d, list(scrollX = TRUE))
  })
}

shinyApp(ui, server)