# =====================================================================
#  DASHBOARD DATA EKSPEDISI GUNUNG EVEREST  (multi-halaman, dwibahasa)
#  Shiny + shinydashboard  |  Tema: Light-blue "glass" dashboard
#
#  Halaman:
#    1. Beranda                 -> sambutan + ringkasan singkat
#    2. Pendakian & Keselamatan -> grafik + analisis regresi
#    3. Pariwisata & Ekonomi    -> grafik + analisis regresi
#    4. Lingkungan & SDM        -> grafik + analisis regresi
#    5. Data & Regresi Kustom   -> tabel data, korelasi + regresi bebas
#    6. Peluang Bisnis  (BARU)  -> peluang usaha berbasis data + simulator
#
#  Bahasa: tombol "ID | EN" di pojok kanan atas header.
#   - Teks statis  : kamus TR + fungsi tx()  (diganti di browser via JS)
#   - Teks dinamis : fungsi tr(key, lang)    (dirender ulang oleh server)
#   Untuk menambah bahasa/teks baru, cukup tambah add("kunci", id, en).
#
#  Cara pakai:
#   1. Taruh app.R dan dataset_mt_everest.csv di folder yang sama
#   2. install.packages(c("shiny","shinydashboard","plotly","dplyr","readr"))
#   3. shiny::runApp("app.R")   atau klik "Run App" di RStudio
# =====================================================================

library(shiny)
library(shinydashboard)
library(plotly)
library(dplyr)
library(readr)

# ---------------------------------------------------------------------
# 1. DATA
# ---------------------------------------------------------------------
DATA_NAME <- "dataset_mt_everest"   # nama file, boleh dengan/tanpa ekstensi .csv

cari_dirs <- c(getwd())
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  ctx <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
  if (nzchar(ctx)) cari_dirs <- c(dirname(ctx), cari_dirs)
}
kandidat <- unlist(lapply(unique(cari_dirs), function(d)
  file.path(d, c(paste0(DATA_NAME, ".csv"), DATA_NAME))))
DATA_FILE <- kandidat[file.exists(kandidat)][1]

if (is.na(DATA_FILE)) {
  stop("File dataset tidak ditemukan / Dataset file not found. Dicari / Searched:\n  ",
       paste(kandidat, collapse = "\n  "),
       "\nSolusi: letakkan 'dataset_mt_everest.csv' di folder yang sama dengan app.R, ",
       "lalu jalankan setwd('<folder tsb>') atau buka app.R lewat RStudio.")
}

raw <- read_csv(DATA_FILE, col_types = cols(.default = col_character()),
                show_col_types = FALSE)

names(raw) <- c("tahun", "percobaan", "summit", "kematian", "sukses", "rate_mati",
                "biaya", "izin_biaya", "wisatawan", "izin_pendaki", "kematian_th",
                "sampah", "gagal_wisatawan", "pekerja", "porter", "pendapatan",
                "limbah", "staf", "klien")

# "1,006" -> 1006 ; "81.5%" -> 81.5 ; "-" -> NA
df <- raw %>%
  mutate(across(everything(), ~ suppressWarnings(parse_number(.x)))) %>%
  arrange(tahun)

YEARS <- sort(df$tahun)

# Label variabel per bahasa (dipakai untuk pilihan regresi, legenda & interpretasi)
VAR_LAB <- list(
  id = c(
    tahun = "Tahun", percobaan = "Jumlah Percobaan", summit = "Jumlah Summit",
    kematian = "Jumlah Kematian", sukses = "Tingkat Keberhasilan (%)",
    rate_mati = "Tingkat Kematian (%)", biaya = "Total Biaya Ekspedisi (USD)",
    wisatawan = "Wisatawan Kawasan Everest", izin_pendaki = "Izin Pendaki Asing - Nepal",
    gagal_wisatawan = "Wisatawan Gagal ke Puncak", sampah = "Sampah Diangkut (ton)",
    pekerja = "Jumlah Pekerja", porter = "Penghasilan Porter Sherpa (USD)",
    pendapatan = "Pendapatan Nepal (juta USD)", limbah = "Total Estimasi Limbah Musiman",
    staf = "Staf Pendukung (Sherpa/Pemandu)", klien = "Klien Asing"),
  en = c(
    tahun = "Year", percobaan = "Number of Attempts", summit = "Number of Summits",
    kematian = "Number of Deaths", sukses = "Success Rate (%)",
    rate_mati = "Death Rate (%)", biaya = "Total Expedition Cost (USD)",
    wisatawan = "Everest Region Tourists", izin_pendaki = "Foreign Climbing Permits - Nepal",
    gagal_wisatawan = "Tourists Who Did Not Summit", sampah = "Waste Removed (tons)",
    pekerja = "Number of Workers", porter = "Sherpa Porter Income (USD)",
    pendapatan = "Nepal Revenue (million USD)", limbah = "Total Estimated Seasonal Waste",
    staf = "Support Staff (Sherpa/Guides)", klien = "Foreign Clients")
)
SHORT <- list(
  id = c(percobaan = "Percobaan", summit = "Summit", kematian = "Kematian",
         sukses = "Keberhasilan", wisatawan = "Wisatawan", izin_pendaki = "Izin",
         sampah = "Sampah", pekerja = "Pekerja", porter = "Porter",
         pendapatan = "Pend. Nepal", limbah = "Limbah", staf = "Staf", klien = "Klien"),
  en = c(percobaan = "Attempts", summit = "Summits", kematian = "Deaths",
         sukses = "Success", wisatawan = "Tourists", izin_pendaki = "Permits",
         sampah = "Waste", pekerja = "Workers", porter = "Porters",
         pendapatan = "Nepal Rev.", limbah = "Waste Est.", staf = "Staff", klien = "Clients")
)
DEC <- c(sukses = 1, rate_mati = 2, pendapatan = 2, limbah = 1)   # jumlah desimal tampilan

vlab <- function(keys, l = "id") unname(VAR_LAB[[l]][keys])
slab <- function(keys, l = "id") unname(SHORT[[l]][keys])
vc   <- function(keys, l = "id") setNames(keys, vlab(keys, l))

# ---------------------------------------------------------------------
# 2. KAMUS BAHASA (Indonesia / English)
# ---------------------------------------------------------------------
TR <- list()
add <- function(k, id, en) { TR[[k]] <<- list(id = id, en = en); invisible(NULL) }
tr  <- function(k, l = "id") {
  if (is.null(k) || length(k) != 1) return("")
  v <- TR[[k]]; if (is.null(v)) k else v[[l]]
}
S   <- function(l, id, en, ...) sprintf(if (identical(l, "en")) en else id, ...)
# teks statis di UI: tampil Indonesia dulu, lalu diganti JS saat bahasa berubah
tx  <- function(k) span(class = "i18n", `data-k` = k, HTML(TR[[k]]$id))

# --- umum ---
add("doc_title",    "Dashboard Ekspedisi Gunung Everest", "Mount Everest Expedition Dashboard")
add("banner_title", "DASHBOARD EKSPEDISI GUNUNG EVEREST", "MOUNT EVEREST EXPEDITION DASHBOARD")
add("banner_sub",   "RINGKASAN EKSPEDISI EVEREST", "EVEREST EXPEDITION OVERVIEW")
add("hdr_nepal",    "Nepal \u00b7 8.849 m", "Nepal \u00b7 8,849 m")
add("nav_home",     "Beranda", "Home")
add("nav_climb",    "Pendakian & Keselamatan", "Climbing & Safety")
add("nav_econ",     "Pariwisata & Ekonomi", "Tourism & Economy")
add("nav_env",      "Lingkungan & SDM", "Environment & Workforce")
add("nav_data",     "Data & Regresi Kustom", "Data & Custom Regression")
add("nav_biz",      "Peluang Bisnis", "Business Opportunities")
add("lbl_range",    "RENTANG TAHUN", "YEAR RANGE")
add("side_note",
    "Filter ini berlaku untuk semua halaman (kecuali Peluang Bisnis). Tahun akhir rentang dipakai sebagai 'tahun fokus' pada indikator & radar.",
    "This filter applies to all pages (except Business Opportunities). The end year of the range is used as the 'focus year' for indicators & radar.")
add("lang_title",   "Pilih bahasa", "Choose language")

# --- beranda ---
add("hero_h",  "Selamat Datang di Dashboard Ekspedisi Gunung Everest",
    "Welcome to the Mount Everest Expedition Dashboard")
add("hero_p1",
    "Halo, pengunjung! Dashboard ini merangkum data ekspedisi pendakian Gunung Everest (Nepal) periode %s\u2013%s: mulai dari jumlah percobaan dan keberhasilan mencapai puncak, keselamatan pendaki, dampak ekonomi dan pariwisata, hingga lingkungan serta peran tenaga pendukung (Sherpa).",
    "Hello, visitor! This dashboard summarizes Mount Everest (Nepal) expedition data for %s\u2013%s: from attempts and summit success, climber safety, economic and tourism impact, to the environment and the role of support staff (Sherpa).")
add("hero_p2",
    "Gunakan menu di sebelah kiri untuk menjelajahi setiap topik. Setiap halaman dilengkapi analisis regresi linear sederhana yang dapat Anda atur sendiri variabelnya, dan halaman Peluang Bisnis mengubah angka-angka ini menjadi gagasan usaha. <b>Catatan:</b> tahun 2020 mencatat aktivitas sangat rendah akibat pandemi COVID-19.",
    "Use the menu on the left to explore each topic. Every page includes a simple linear regression you can configure yourself, and the Business Opportunities page turns these numbers into business ideas. <b>Note:</b> 2020 recorded very low activity because of the COVID-19 pandemic.")
add("kpi_attempts", "Total Percobaan", "Total Attempts")
add("kpi_summit",   "Total Summit", "Total Summits")
add("kpi_deaths",   "Total Kematian", "Total Deaths")
add("kpi_revenue",  "Pendapatan Nepal (jt USD)", "Nepal Revenue (M USD)")
add("pn_donut",     "Komposisi Hasil Percobaan Pendakian", "Climbing Attempt Outcomes")
add("pn_trend",     "Tren Percobaan vs Summit", "Attempts vs Summits Trend")
add("pn_highlights","Sorotan Data", "Data Highlights")
add("pn_guide",     "Panduan Halaman", "Page Guide")
add("g_climb", "Percobaan, summit, tingkat keberhasilan dan kematian.", "Attempts, summits, success rate and deaths.")
add("g_econ",  "Wisatawan, biaya ekspedisi, penghasilan porter, pendapatan Nepal.", "Tourists, expedition cost, porter income, Nepal revenue.")
add("g_env",   "Sampah, limbah, pekerja, staf pendukung dan klien asing.", "Waste, pollution, workers, support staff and foreign clients.")
add("g_data",  "Tabel data lengkap, matriks korelasi, regresi bebas pilih variabel.", "Full data table, correlation matrix, free-choice regression.")
add("g_biz",   "Peluang usaha berbasis data, simulator operator ekspedisi, dan risiko.", "Data-driven business ideas, expedition-operator simulator, and risks.")
add("d_success", "Berhasil Summit", "Reached Summit")
add("d_fail",    "Tidak Summit", "Did Not Summit")
add("d_center",  "sukses", "success")
add("so_best",   "Summit terbanyak: ", "Most summits: ")
add("so_rate",   "Tingkat keberhasilan tertinggi: ", "Highest success rate: ")
add("so_death",  "Kematian terbanyak: ", "Most deaths: ")
add("so_rev",    "Pendapatan Nepal tertinggi: ", "Highest Nepal revenue: ")
add("so_avg",    "Rata-rata keberhasilan periode ini: ", "Average success rate for this period: ")
add("so_avg_n",  " (total summit / total percobaan)", " (total summits / total attempts)")
add("u_climbers","pendaki", "climbers")
add("u_deaths",  "jiwa", "deaths")
add("u_musd",    "juta USD", "million USD")

# --- pendakian ---
add("pn_summit", "Jumlah Summit & Tingkat Keberhasilan", "Summits & Success Rate")
add("pn_death",  "Jumlah Kematian & Tingkat Kematian", "Deaths & Death Rate")
add("pn_rank",   "Peringkat Tahun Berdasarkan Jumlah Summit", "Year Ranking by Number of Summits")
add("th_rank", "Rank", "Rank"); add("th_year", "Tahun", "Year")
add("th_attempts", "Percobaan", "Attempts"); add("th_summit", "Summit", "Summits")
add("th_success", "Keberhasilan", "Success"); add("th_deaths", "Kematian", "Deaths")
add("th_status", "Status", "Status")
add("st_covid", "Terbatas (COVID-19)", "Limited (COVID-19)")
add("st_warn",  "Waspada", "Caution")
add("st_great", "Sangat Baik", "Excellent")
add("st_good",  "Baik", "Good")

# --- ekonomi ---
add("pn_tourists", "Wisatawan Kawasan Everest & Tingkat Keberhasilan", "Everest Region Tourists & Success Rate")
add("pn_indic",    "Indikator Utama (Tahun Akhir Rentang)", "Key Indicators (End Year of Range)")
add("pn_cost",     "Total Biaya Ekspedisi vs Penghasilan Porter Sherpa (USD)", "Total Expedition Cost vs Sherpa Porter Income (USD)")
add("pn_cost_n",   "Celah pada grafik = data biaya ekspedisi tidak tersedia ('-' pada dataset).", "Gaps in the chart = expedition cost data not available ('-' in the dataset).")
add("pn_revenue",  "Pendapatan Nepal (juta USD) & Izin Pendaki Asing", "Nepal Revenue (million USD) & Foreign Climbing Permits")
add("ind_year",    "Tahun %s", "Year %s")
add("ind_vs",      "vs %s", "vs %s")
add("ind_noprev",  "tidak ada tahun sebelumnya", "no previous year")
add("ind_success", "Tingkat Keberhasilan", "Success Rate")
add("ind_death",   "Tingkat Kematian", "Death Rate")
add("ind_rev",     "Pendapatan Nepal (jt USD)", "Nepal Revenue (M USD)")
add("ind_fail",    "Wisatawan Gagal ke Puncak", "Tourists Who Did Not Summit")

# --- lingkungan & SDM ---
add("pn_waste",  "Sampah Diangkut & Total Estimasi Limbah", "Waste Removed & Total Estimated Waste")
add("pn_people", "Klien Asing, Staf Pendukung & Izin Pendaki", "Foreign Clients, Support Staff & Climbing Permits")
add("pn_radar",  "Profil Tahun Fokus vs Rata-rata Rentang", "Focus-Year Profile vs Range Average")
add("pn_radar_n","Skala 0-100 (relatif terhadap nilai tertinggi pada seluruh data)", "Scale 0-100 (relative to the highest value in the whole dataset)")
add("pn_envsum", "Ringkasan Lingkungan & SDM", "Environment & Workforce Summary")
add("rd_summit", "Summit", "Summits"); add("rd_pekerja", "Pekerja", "Workers")
add("rd_staf", "Staf Pendukung", "Support Staff"); add("rd_klien", "Klien Asing", "Foreign Clients")
add("rd_sampah", "Sampah Diangkut", "Waste Removed"); add("rd_pend", "Pendapatan Nepal", "Nepal Revenue")
add("rd_avg",  "Rata-rata rentang", "Range average")
add("rd_year", "Tahun %s", "Year %s")
add("env_waste", "Total sampah diangkut (ton)", "Total waste removed (tons)")
add("env_limbah","Rata-rata estimasi limbah musiman", "Average estimated seasonal waste")
add("env_workers","Jumlah pekerja %s", "Number of workers %s")
add("env_ratio", "Rasio staf : klien %s", "Staff : client ratio %s")
add("env_note",  "Rasio staf : klien menunjukkan berapa staf pendukung (Sherpa/pemandu) untuk setiap satu klien asing.",
    "The staff : client ratio shows how many support staff (Sherpa/guides) there are for each foreign client.")

# --- data ---
add("pn_table", "Tabel Data Lengkap (rentang terpilih)", "Complete Data Table (selected range)")
add("pn_heat",  "Matriks Korelasi Pearson (rentang terpilih)", "Pearson Correlation Matrix (selected range)")
add("heat_note","Biru = korelasi positif, merah = negatif. Dihitung dari pasangan data yang tersedia.",
    "Blue = positive correlation, red = negative. Computed from available data pairs.")
add("tbl_var",  "Variabel", "Variable")
add("tbl_note", "Tanda '-' = data tidak tersedia.", "'-' = data not available.")

# --- regresi ---
add("reg_title", "Analisis Regresi Linear Sederhana  (Y = \u03b2\u2080 + \u03b2\u2081 X)", "Simple Linear Regression Analysis  (Y = \u03b2\u2080 + \u03b2\u2081 X)")
add("lbl_y",     "Variabel Y (dependen)", "Y variable (dependent)")
add("lbl_x",     "Variabel X (independen)", "X variable (independent)")
add("lbl_ex2020","Kecualikan 2020 (anomali COVID-19)", "Exclude 2020 (COVID-19 anomaly)")
add("msg_same",  "Variabel X dan Y tidak boleh sama. Pilih variabel yang berbeda.", "X and Y variables must differ. Please choose different variables.")
add("msg_few",   "Data tidak cukup (minimal 3 tahun). Perlebar rentang tahun atau ganti variabel.", "Not enough data (at least 3 years). Widen the year range or change variables.")
add("msg_const", "Salah satu variabel bernilai konstan pada data terpilih, regresi tidak dapat dihitung.", "One of the variables is constant in the selected data, so the regression cannot be computed.")
add("reg_ci",    "Interval kepercayaan 95%", "95% confidence interval")
add("reg_line",  "Garis regresi", "Regression line")
add("reg_pts",   "Data tahunan", "Yearly data")
add("reg_year",  "Tahun", "Year")
add("reg_resid", "Residual vs Nilai Prediksi", "Residuals vs Fitted Values")
add("reg_fitted","Prediksi", "Fitted")
add("reg_resid1","Residual", "Residual")
add("m_cor",  "Korelasi (r)", "Correlation (r)")
add("m_n",    "n (tahun)", "n (years)")
add("m_p",    "p-value model", "model p-value")
add("c_coef", "Koefisien", "Coefficient"); add("c_est", "Estimasi", "Estimate")
add("c_se",   "Std. Error", "Std. Error"); add("c_t", "t", "t"); add("c_p", "p-value", "p-value")
add("c_int",  "Intersep (\u03b2\u2080)", "Intercept (\u03b2\u2080)")
add("c_slope","Slope (\u03b2\u2081)", "Slope (\u03b2\u2081)")
add("i_eq",   "Persamaan: ", "Equation: ")
add("i_int",  "Interpretasi: ", "Interpretation: ")
add("i_effect",
    "Setiap kenaikan 1 satuan %s, %s diperkirakan %s sebesar %s satuan (hubungan %s). ",
    "For every 1-unit increase in %s, %s is expected to %s by %s units (%s relationship). ")
add("i_up", "naik", "rise"); add("i_down", "turun", "fall")
add("i_pos", "positif", "positive"); add("i_neg", "negatif", "negative")
add("i_sig",
    "Pengaruh X terhadap Y %s pada taraf 5%% (p = %s). ",
    "The effect of X on Y is %s at the 5%% level (p = %s). ")
add("i_sigw", "signifikan", "statistically significant")
add("i_nsigw","tidak signifikan", "not statistically significant")
add("i_r2",   "Model menjelaskan %s%% variasi %s.", "The model explains %s%% of the variation in %s.")
add("i_note",
    "Catatan: n = %s (sampel kecil), sehingga hasil bersifat indikatif. Korelasi tidak otomatis berarti hubungan sebab-akibat.",
    "Note: n = %s (small sample), so results are indicative only. Correlation does not necessarily imply causation.")

# --- peluang bisnis ---
add("biz_title", "Peluang Bisnis dari Data Ekspedisi Everest", "Business Opportunities from Everest Expedition Data")
add("biz_intro",
    "Halaman ini menerjemahkan angka-angka dashboard menjadi gagasan usaha di ekosistem Everest: dari ekspedisi premium, pariwisata kawasan, pengelolaan sampah, hingga SDM dan keselamatan. Setiap kartu memuat sinyal data yang dihitung langsung dari dataset, sehingga ikut berubah bila data diperbarui.",
    "This page turns the dashboard numbers into business ideas in the Everest ecosystem: from premium expeditions, regional tourism and waste management to workforce and safety. Each card shows a data signal computed directly from the dataset, so it updates when the data is updated.")
add("biz_scope",
    "Cakupan: halaman ini selalu memakai seluruh data (%s\u2013%s) agar tren jangka panjang terbaca, jadi tidak terpengaruh filter tahun. KPI menampilkan nilai terbaru yang tersedia. Seluruh angka bersifat indikatif (n kecil, hanya sisi Nepal) dan bukan nasihat investasi.",
    "Scope: this page always uses the full dataset (%s\u2013%s) so long-term trends stay visible, so the year filter does not apply. KPIs show the latest available value. All figures are indicative (small n, Nepal side only) and are not investment advice.")
add("biz_k_market", "Estimasi Nilai Pasar Ekspedisi (juta USD)", "Est. Expedition Market Value (M USD)")
add("biz_k_price",  "Harga Ekspedisi per Klien (USD)", "Expedition Price per Client (USD)")
add("biz_k_waste",  "Sampah Diangkut (ton)", "Waste Removed (tons)")
add("biz_k_ratio",  "Rasio Staf : Klien", "Staff : Client Ratio")
add("biz_c1", "Estimasi Nilai Pasar Ekspedisi & Harga per Klien", "Estimated Expedition Market Value & Price per Client")
add("biz_c1_n",
    "Nilai pasar = klien asing \u00d7 total biaya ekspedisi per klien (estimasi kasar, mengasumsikan biaya dihitung per klien). Celah = biaya tidak tersedia ('-').",
    "Market value = foreign clients \u00d7 total expedition cost per client (rough estimate, assuming cost is per client). Gaps = cost not available ('-').")
add("biz_c2", "Struktur Harga: Biaya Izin vs Biaya Layanan (USD)", "Price Structure: Permit Fee vs Service Cost (USD)")
add("biz_c2_n",
    "Biaya izin tetap sepanjang data, sehingga kenaikan harga paket jatuh pada komponen layanan, yaitu ruang nilai tambah bagi operator.",
    "The permit fee is constant across the data, so package price increases fall on the service component, which is where operators can add value.")
add("biz_c3", "Kebutuhan Tenaga Pendukung: Staf, Klien & Rasio", "Support Workforce Demand: Staff, Clients & Ratio")
add("biz_c4", "Sampah Diangkut & Penghasilan Porter Sherpa", "Waste Removed & Sherpa Porter Income")
add("sr_value",  "Estimasi nilai pasar (juta USD)", "Estimated market value (M USD)")
add("sr_permit", "Biaya izin", "Permit fee")
add("sr_service","Biaya layanan (di luar izin)", "Service cost (excl. permit)")
add("sr_share",  "Porsi layanan (%)", "Service share (%)")
add("sr_ratio",  "Rasio staf : klien", "Staff : client ratio")
add("opp_h",     "Peta Peluang Usaha", "Business Opportunity Map")
add("opp_note",  "Tingkat potensi dan risiko adalah penilaian kualitatif berdasarkan sinyal data di atas, bukan hasil perhitungan model.",
    "Potential and risk levels are qualitative judgments based on the data signals above, not model outputs.")
add("opp_sig",   "Sinyal data:", "Data signal:")
add("opp_idea",  "Peluang:", "Opportunity:")
add("opp_target","Target pasar:", "Target market:")
add("opp_pot",   "Potensi", "Potential")
add("opp_risk",  "Risiko", "Risk")
add("lvl_high",  "Tinggi", "High"); add("lvl_mid", "Sedang", "Medium"); add("lvl_low", "Rendah", "Low")

add("oa_t", "Ekspedisi Premium & Layanan Lengkap", "Premium Expeditions & Full-Service Packages")
add("oa_i", "Paket pendampingan penuh (oksigen, kemah privat, dukungan medis, concierge) untuk klien yang bersedia membayar lebih demi keselamatan dan kenyamanan.",
    "Full-support packages (oxygen, private camps, medical support, concierge) for clients willing to pay more for safety and comfort.")
add("oa_g", "Pendaki berpenghasilan tinggi, ekspedisi privat dan korporat.", "High-income climbers, private and corporate expeditions.")
add("ob_t", "Wisata Kawasan & Trekking Alternatif", "Regional Tourism & Alternative Treks")
add("ob_i", "Paket trekking kawasan Everest, penginapan (teahouse/homestay), pengalaman budaya Sherpa, dan produk alternatif bagi pendaki yang gagal ke puncak.",
    "Everest-region trekking packages, lodging (teahouse/homestay), Sherpa cultural experiences, and alternative products for climbers who miss the summit.")
add("ob_g", "Wisatawan petualang, pendaki yang gagal summit, keluarga dan pelancong budaya.", "Adventure tourists, climbers who miss the summit, families and cultural travellers.")
add("oc_t", "Pengelolaan Sampah & Ekonomi Sirkular", "Waste Management & Circular Economy")
add("oc_i", "Jasa pengangkutan dan pemilahan sampah, daur ulang/upcycling (kerajinan, material), skema deposit sampah, dan kemitraan ESG/CSR dengan operator ekspedisi.",
    "Waste hauling and sorting services, recycling/upcycling (crafts, materials), waste deposit schemes, and ESG/CSR partnerships with expedition operators.")
add("oc_g", "Operator ekspedisi, pemerintah daerah, sponsor ESG, merek outdoor.", "Expedition operators, local government, ESG sponsors, outdoor brands.")
add("od_t", "Pelatihan & Kesejahteraan SDM Sherpa", "Sherpa Workforce Training & Welfare")
add("od_i", "Pelatihan dan sertifikasi pemandu/porter (K3, pertolongan pertama, bahasa), penyewaan dan perawatan peralatan, serta produk keuangan/asuransi untuk pekerja.",
    "Guide/porter training and certification (safety, first aid, languages), equipment rental and maintenance, and financial/insurance products for workers.")
add("od_g", "Operator ekspedisi, asosiasi pemandu, lembaga donor dan pendidikan.", "Expedition operators, guide associations, donor and education institutions.")
add("oe_t", "Keselamatan, Kesehatan & Evakuasi", "Safety, Health & Evacuation")
add("oe_i", "Asuransi dan evakuasi, telemedisin ketinggian, prakiraan cuaca khusus, serta perangkat pemantau kesehatan (wearable) untuk menekan risiko insiden.",
    "Insurance and evacuation, altitude telemedicine, specialised weather forecasting, and wearable health monitors to reduce incident risk.")
add("oe_g", "Pendaki, operator, perusahaan asuransi, penyedia layanan helikopter/medis.", "Climbers, operators, insurers, helicopter/medical service providers.")
add("of_t", "Platform Digital & Konten", "Digital Platform & Content")
add("of_i", "Platform pemesanan dan koordinasi izin/logistik, pelacakan ekspedisi, produksi dokumentasi/konten, dan tur virtual bagi audiens yang tidak mendaki.",
    "Booking and permit/logistics coordination platforms, expedition tracking, documentary/content production, and virtual tours for audiences who do not climb.")
add("of_g", "Operator ekspedisi, pelancong global, merek dan media.", "Expedition operators, global travellers, brands and media.")

add("biz_sim", "Simulasi Sederhana: Ekonomi Satu Operator Ekspedisi (ilustrasi)", "Simple Simulation: Economics of One Expedition Operator (illustration)")
add("sim_n",   "Jumlah klien per musim", "Clients per season")
add("sim_price","Harga paket per klien (USD)", "Package price per client (USD)")
add("sim_var", "Biaya operasional variabel (% dari harga setelah izin)", "Variable operating cost (% of price after permit)")
add("sim_fix", "Biaya tetap per musim (USD)", "Fixed cost per season (USD)")
add("sim_note",
    "Harga awal dan biaya izin diambil dari data terbaru. Persentase biaya variabel dan biaya tetap hanyalah asumsi contoh yang bisa Anda ubah, bukan data dari dataset. Hasil bersifat ilustrasi, bukan proyeksi.",
    "The starting price and permit fee come from the latest data. The variable-cost percentage and fixed cost are example assumptions you can change, not dataset values. Results are illustrative, not a forecast.")
add("sim_invalid", "Isi semua kolom dengan angka nol atau lebih.", "Fill every field with a number of zero or more.")
add("sim_rev",  "Pendapatan (USD)", "Revenue (USD)")
add("sim_perm", "Biaya izin (USD)", "Permit fees (USD)")
add("sim_vcost","Biaya variabel (USD)", "Variable cost (USD)")
add("sim_prof", "Laba bersih (USD)", "Net profit (USD)")
add("sim_marg", "Margin laba", "Profit margin")
add("sim_be",   "Titik impas (klien)", "Break-even (clients)")
add("biz_risk_h", "Risiko & Keterbatasan", "Risks & Limitations")

# JSON kamus untuk dipakai JavaScript di browser
TR_JSON <- as.character(jsonlite::toJSON(TR, auto_unbox = TRUE))

# ---------------------------------------------------------------------
# 3. HELPER
# ---------------------------------------------------------------------
fmt <- function(x, d = 0) {
  ifelse(is.na(x), "-", formatC(x, format = "f", digits = d, big.mark = ","))
}
num  <- function(x) formatC(x, format = "g", digits = 4, big.mark = ",")
pfmt <- function(p) ifelse(is.na(p), "-", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 4)))
yr   <- function(x) as.character(as.integer(x))
# perubahan persen, aman terhadap NA/0
pc <- function(new, old) {
  if (length(new) != 1 || length(old) != 1 || is.na(new) || is.na(old) || old == 0) return(NA_real_)
  (new / old - 1) * 100
}
sg <- function(x, d = 1) ifelse(is.na(x), "-", paste0(ifelse(x >= 0, "+", ""), fmt(x, d), "%"))

COL <- list(blue = "#5b8def", teal = "#2fd4b4", violet = "#8b8cf5",
            yellow = "#ffc94d", orange = "#ff9a5a", navy = "#2f5fc4",
            red = "#ff7a7a", grey = "#c9d3e6")

panel <- function(tkey, ...) {
  div(class = "glass",
      div(class = "ptitle", tx(tkey)),
      div(class = "pbody", ...))
}

kpi <- function(icon_name, label_key, value_id, color) {
  div(class = "kpi",
      div(class = "kpi-icon", style = paste0("background:", color, ";"), icon(icon_name)),
      div(class = "kpi-text",
          div(class = "kpi-label", tx(label_key)),
          div(class = "kpi-value", textOutput(value_id, inline = TRUE))))
}

mbox <- function(val, lab, color = NULL) {
  div(class = "mbox",
      tags$b(style = if (!is.null(color)) paste0("color:", color, ";") else NULL, val),
      span(lab))
}

delta_ui <- function(cur, prev, unit = "", higher_good = TRUE, dec = 1) {
  if (length(prev) == 0 || is.na(prev) || is.na(cur)) return(span(class = "delta", "-"))
  dlt  <- cur - prev
  up   <- dlt >= 0
  good <- if (higher_good) up else !up
  span(class = paste("delta", if (good) "good" else "bad"),
       HTML(if (up) "&#9650;" else "&#9660;"),
       paste0(" ", fmt(abs(dlt), dec), unit))
}

style_plot <- function(p, legend = TRUE, category = TRUE) {
  p %>%
    layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font   = list(size = 11, color = "#4a6a96"),
      margin = list(l = 50, r = 20, t = 10, b = 35),
      showlegend = legend,
      legend = list(orientation = "h", x = 0, y = 1.18, font = list(size = 11)),
      xaxis  = list(type = if (category) "category" else "linear", fixedrange = TRUE,
                    showgrid = !category, gridcolor = "rgba(120,160,220,.18)",
                    linecolor = "rgba(120,160,220,.35)", title = ""),
      yaxis  = list(fixedrange = TRUE, gridcolor = "rgba(120,160,220,.18)",
                    zeroline = FALSE, title = "")
    ) %>%
    config(displayModeBar = FALSE)
}

# ---------------------------------------------------------------------
# 4. MODUL REGRESI LINEAR SEDERHANA
# ---------------------------------------------------------------------
regUI <- function(id, x_keys, y_keys, x_sel, y_sel) {
  ns <- NS(id)
  panel("reg_title",
        fluidRow(
          column(4, selectInput(ns("y"), tx("lbl_y"), choices = vc(y_keys), selected = y_sel)),
          column(4, selectInput(ns("x"), tx("lbl_x"), choices = vc(x_keys), selected = x_sel)),
          column(4, div(style = "margin-top: 26px;",
                        checkboxInput(ns("ex2020"), tx("lbl_ex2020"), TRUE)))
        ),
        fluidRow(
          column(7, plotlyOutput(ns("scatter"), height = "340px")),
          column(5, uiOutput(ns("metrics")), uiOutput(ns("coef")),
                 plotlyOutput(ns("resid"), height = "190px"))
        ),
        uiOutput(ns("interp")))
}

regServer <- function(id, data_r, lang, x_keys, y_keys) {
  moduleServer(id, function(input, output, session) {
    
    # ganti label pilihan variabel saat bahasa berubah (pilihan user dipertahankan)
    observeEvent(lang(), {
      l <- lang()
      updateSelectInput(session, "y", choices = vc(y_keys, l), selected = input$y)
      updateSelectInput(session, "x", choices = vc(x_keys, l), selected = input$x)
    }, ignoreInit = TRUE)
    
    reg <- reactive({
      req(input$x, input$y)
      if (input$x == input$y) return(list(ok = FALSE, msg = "msg_same"))
      dat <- data_r()
      if (isTRUE(input$ex2020)) dat <- dat[dat$tahun != 2020, , drop = FALSE]
      dd <- data.frame(tahun = dat$tahun, x = dat[[input$x]], y = dat[[input$y]])
      dd <- dd[complete.cases(dd), , drop = FALSE]
      if (nrow(dd) < 3) return(list(ok = FALSE, msg = "msg_few"))
      if (var(dd$x) == 0 || var(dd$y) == 0) return(list(ok = FALSE, msg = "msg_const"))
      fit <- lm(y ~ x, data = dd)
      list(ok = TRUE, dd = dd, fit = fit, sm = summary(fit), xk = input$x, yk = input$y)
    })
    
    output$scatter <- renderPlotly({
      l <- lang(); r <- reg(); validate(need(r$ok, tr(r$msg, l)))
      xl <- vlab(r$xk, l); yl <- vlab(r$yk, l)
      dd <- r$dd
      xs <- seq(min(dd$x), max(dd$x), length.out = 60)
      pr <- as.data.frame(predict(r$fit, newdata = data.frame(x = xs), interval = "confidence"))
      plot_ly() %>%
        add_ribbons(x = xs, ymin = pr$lwr, ymax = pr$upr, name = tr("reg_ci", l),
                    fillcolor = "rgba(91,141,239,.22)", line = list(color = "transparent")) %>%
        add_lines(x = xs, y = pr$fit, name = tr("reg_line", l),
                  line = list(color = COL$navy, width = 3)) %>%
        add_markers(x = dd$x, y = dd$y, text = dd$tahun, name = tr("reg_pts", l),
                    marker = list(color = COL$orange, size = 10, line = list(color = "#fff", width = 1.5)),
                    hovertemplate = paste0(tr("reg_year", l), " %{text}<br>", xl, ": %{x}<br>", yl, ": %{y}<extra></extra>")) %>%
        add_text(x = dd$x, y = dd$y, text = dd$tahun, textposition = "top center",
                 showlegend = FALSE, hoverinfo = "skip",
                 textfont = list(size = 10, color = "#4a6a96")) %>%
        style_plot(category = FALSE) %>%
        layout(xaxis = list(title = xl), yaxis = list(title = yl),
               margin = list(l = 65, r = 20, t = 10, b = 50),
               legend = list(orientation = "h", x = 0, y = 1.12))
    })
    
    output$resid <- renderPlotly({
      l <- lang(); r <- reg(); validate(need(r$ok, ""))
      fv <- fitted(r$fit); rs <- resid(r$fit)
      plot_ly(x = fv, y = rs, type = "scatter", mode = "markers", text = r$dd$tahun,
              marker = list(color = COL$violet, size = 8),
              hovertemplate = paste0(tr("reg_year", l), " %{text}<br>", tr("reg_fitted", l),
                                     ": %{x}<br>", tr("reg_resid1", l), ": %{y}<extra></extra>")) %>%
        style_plot(legend = FALSE, category = FALSE) %>%
        layout(title = list(text = tr("reg_resid", l), font = list(size = 11), x = 0.02),
               xaxis = list(title = ""), yaxis = list(title = ""),
               margin = list(l = 50, r = 10, t = 30, b = 25),
               shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0,
                                  line = list(color = "#9fb4d6", dash = "dash"))))
    })
    
    output$metrics <- renderUI({
      l <- lang(); r <- reg()
      if (!r$ok) return(div(class = "note", tr(r$msg, l)))
      sm <- r$sm
      fs <- sm$fstatistic
      fp <- pf(fs[1], fs[2], fs[3], lower.tail = FALSE)
      div(class = "mgrid",
          mbox(fmt(sm$r.squared, 3), "R\u00b2"),
          mbox(fmt(sm$adj.r.squared, 3), "R\u00b2 Adj."),
          mbox(fmt(cor(r$dd$x, r$dd$y), 3), tr("m_cor", l)),
          mbox(num(sqrt(mean(resid(r$fit)^2))), "RMSE"),
          mbox(nrow(r$dd), tr("m_n", l)),
          mbox(pfmt(fp), tr("m_p", l)))
    })
    
    output$coef <- renderUI({
      l <- lang(); r <- reg(); req(r$ok)
      cf <- r$sm$coefficients
      baris <- function(i, lab) {
        sig <- cf[i, 4] < 0.05
        tags$tr(tags$td(lab), tags$td(num(cf[i, 1])), tags$td(num(cf[i, 2])),
                tags$td(fmt(cf[i, 3], 3)),
                tags$td(style = if (sig) "font-weight:700;color:#1fae6a;" else "", pfmt(cf[i, 4])))
      }
      div(style = "margin: 8px 0;",
          tags$table(class = "rank",
                     tags$thead(tags$tr(lapply(c(tr("c_coef", l), tr("c_est", l), tr("c_se", l),
                                                 tr("c_t", l), tr("c_p", l)), tags$th))),
                     tags$tbody(baris(1, tr("c_int", l)), baris(2, tr("c_slope", l)))))
    })
    
    output$interp <- renderUI({
      l <- lang(); r <- reg()
      if (!r$ok) return(NULL)
      b  <- coef(r$fit); p <- r$sm$coefficients[2, 4]; r2 <- r$sm$r.squared
      xl <- vlab(r$xk, l); yl <- vlab(r$yk, l)
      sig <- p < 0.05
      persamaan <- paste0("\u0176 = ", num(b[1]), if (b[2] >= 0) " + " else " \u2212 ", num(abs(b[2])), " \u00b7 X")
      div(class = "interp",
          tags$b(tr("i_eq", l)), persamaan, tags$br(),
          tags$b(tr("i_int", l)),
          sprintf(tr("i_effect", l), xl, yl,
                  tr(if (b[2] >= 0) "i_up" else "i_down", l), num(abs(b[2])),
                  tr(if (b[2] >= 0) "i_pos" else "i_neg", l)),
          sprintf(tr("i_sig", l), tr(if (sig) "i_sigw" else "i_nsigw", l), pfmt(p)),
          sprintf(tr("i_r2", l), fmt(r2 * 100, 1), yl),
          tags$br(),
          tags$small(style = "color:#7f95b8;", sprintf(tr("i_note", l), nrow(r$dd))))
    })
  })
}

# ---------------------------------------------------------------------
# 5. CSS & JAVASCRIPT
# ---------------------------------------------------------------------
css <- "
html, body { font-family: 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif; }
.content-wrapper, .right-side, body {
  background: linear-gradient(160deg, #e3f1ff 0%, #cfe5ff 40%, #e8f4ff 70%, #d6ebff 100%) !important;
  background-attachment: fixed !important;
}
.content { padding: 12px 18px 18px 18px; }

/* ---------- Header & Sidebar ---------- */
.skin-blue .main-header .navbar { background: linear-gradient(90deg, #4f86f0, #2f5fc4) !important; }
.skin-blue .main-header .logo { background: #2f5fc4 !important; font-weight: 700; letter-spacing: 3px; }
.skin-blue .main-header .logo:hover { background: #2a55b0 !important; }
.skin-blue .main-header .navbar .nav > li > a { color: #fff !important; font-weight: 600; }
.skin-blue .main-sidebar { background: rgba(255,255,255,.62) !important; backdrop-filter: blur(8px);
  box-shadow: 2px 0 14px rgba(80,130,200,.18); }
.skin-blue .sidebar a { color: #2c4a7c !important; }
.skin-blue .sidebar-menu > li > a { font-weight: 600; border-left: 3px solid transparent; }
.skin-blue .sidebar-menu > li:hover > a, .skin-blue .sidebar-menu > li.active > a {
  color: #fff !important; background: linear-gradient(90deg, #3b7bf0, #5b8def) !important;
  border-left-color: #1f4aa8; }
.sidebar .form-group { padding: 6px 15px 0 15px; }
.sidebar label { color: #2c4a7c; font-size: 11px; font-weight: 700; }
.sidebar .irs--shiny .irs-bar { background: #3b7bf0; border-color: #3b7bf0; }
.sidebar .irs--shiny .irs-handle { border-color: #3b7bf0; }
.sidebar .irs--shiny .irs-from, .sidebar .irs--shiny .irs-to, .sidebar .irs--shiny .irs-single { background: #3b7bf0; }
.side-note { padding: 4px 15px; font-size: 11px; color: #7f95b8; }

/* ---------- Pilihan bahasa (ID | EN) ---------- */
.lang-switch { padding: 10px 12px 0 6px; }
.lang-switch .form-group { margin: 0; padding: 0; }
.lang-switch .shiny-options-group { display: flex; background: rgba(255,255,255,.22);
  border-radius: 16px; padding: 2px; }
.lang-switch .radio-inline { margin: 0 !important; padding: 0 !important; }
.lang-switch .radio-inline input { position: absolute; opacity: 0; pointer-events: none; margin: 0 !important; }
.lang-switch .radio-inline span { display: inline-block; padding: 3px 13px; border-radius: 14px;
  color: #fff; font-weight: 700; font-size: 12px; cursor: pointer; transition: all .15s; }
.lang-switch .radio-inline input:checked + span { background: #fff; color: #2f5fc4; }

/* ---------- Banner ---------- */
.banner-wrap { display: flex; justify-content: center; margin: -12px -18px 14px -18px; }
.banner {
  min-width: 520px; text-align: center; color: #fff; font-size: 22px; font-weight: 700;
  letter-spacing: 2px; padding: 8px 70px 10px 70px;
  background: linear-gradient(180deg, #4f86f0 0%, #2f5fc4 100%);
  clip-path: polygon(0 0, 100% 0, 94% 100%, 6% 100%);
  box-shadow: 0 6px 18px rgba(47,95,196,.35); text-shadow: 0 2px 4px rgba(0,0,0,.25);
}
.banner small { display: block; font-size: 10px; font-weight: 400; letter-spacing: 3px; opacity: .85; }

/* ---------- Panel kaca ---------- */
.glass {
  background: rgba(255,255,255,.58); border: 1px solid rgba(255,255,255,.9);
  border-radius: 10px; margin-bottom: 14px;
  box-shadow: 0 4px 16px rgba(80,130,200,.15); backdrop-filter: blur(6px); overflow: hidden;
}
.ptitle {
  background: linear-gradient(90deg, #c4dcff 0%, rgba(196,220,255,.2) 100%);
  color: #2f5fc4; font-weight: 700; font-size: 14px; padding: 6px 12px; border-left: 4px solid #3b7bf0;
}
.pbody { padding: 10px 14px 8px 14px; }
.pbody .form-group { margin-bottom: 6px; }
.pbody label { font-size: 12px; color: #4a6a96; font-weight: 700; }

/* ---------- Hero ---------- */
.hero { position: relative; overflow: hidden; border-radius: 14px; padding: 26px 30px; margin-bottom: 14px;
  color: #fff; background: linear-gradient(120deg, #2f5fc4 0%, #3b7bf0 55%, #2fd4b4 100%);
  box-shadow: 0 8px 24px rgba(47,95,196,.3); }
.hero h2 { margin: 0 0 8px 0; font-weight: 800; font-size: 26px; }
.hero p { font-size: 14.5px; line-height: 1.6; max-width: 820px; margin-bottom: 6px; opacity: .96; }
.hero .bg-ico { position: absolute; right: 30px; top: -10px; font-size: 150px; opacity: .15; }
.hero-biz { background: linear-gradient(120deg, #1f4aa8 0%, #3b7bf0 50%, #ffb23e 130%); }

/* ---------- Kartu navigasi & sorotan ---------- */
.navcard { display: flex; gap: 12px; align-items: flex-start; padding: 8px 2px; border-bottom: 1px dashed rgba(100,150,220,.3); }
.navcard:last-child { border-bottom: none; }
.navcard .ni { width: 36px; height: 36px; border-radius: 9px; color: #fff; display: flex; align-items: center;
  justify-content: center; font-size: 16px; flex-shrink: 0; }
.navcard b { color: #1f4aa8; font-size: 13px; } .navcard div div { font-size: 12px; color: #5b78a3; }
ul.sorotan { list-style: none; padding: 0; margin: 0; }
ul.sorotan li { padding: 8px 2px; border-bottom: 1px dashed rgba(100,150,220,.3); font-size: 13px; color: #2c4a7c; line-height: 1.5; }
ul.sorotan li:last-child { border-bottom: none; }
ul.sorotan li i { color: #3b7bf0; width: 22px; }

/* ---------- KPI ---------- */
.kpi { display: flex; align-items: center; gap: 12px; background: rgba(255,255,255,.62);
  border: 1px solid #fff; border-radius: 10px; padding: 12px 14px; margin-bottom: 14px;
  box-shadow: 0 4px 14px rgba(80,130,200,.15); }
.kpi-icon { width: 46px; height: 46px; border-radius: 12px; color: #fff; font-size: 21px;
  display: flex; align-items: center; justify-content: center; flex-shrink: 0; }
.kpi-label { font-size: 12px; color: #5b78a3; font-weight: 600; }
.kpi-value { font-size: 24px; font-weight: 800; color: #1f4aa8; line-height: 1.1; }

/* ---------- Indikator ---------- */
.ind { display: flex; align-items: center; gap: 12px; padding: 9px 4px; border-bottom: 1px dashed rgba(100,150,220,.3); }
.ind:last-child { border-bottom: none; }
.ind-icon { width: 38px; height: 38px; border-radius: 9px; color: #fff; display: flex;
  align-items: center; justify-content: center; font-size: 17px; flex-shrink: 0; }
.ind-main { flex: 1; } .ind-name { font-size: 12px; color: #4a6a96; font-weight: 700; }
.ind-sub { font-size: 11px; color: #7f95b8; }
.ind-val { font-size: 20px; font-weight: 800; color: #1f4aa8; text-align: right; }
.delta { font-size: 11px; font-weight: 700; color: #7f95b8; }
.delta.good { color: #1fae6a; } .delta.bad { color: #e5484d; }

/* ---------- Tabel ---------- */
table.rank { width: 100%; border-collapse: collapse; font-size: 12.5px; color: #2c4a7c; }
table.rank th { background: #4b86ee; color: #fff; padding: 6px 8px; text-align: center; font-weight: 600; white-space: nowrap; }
table.rank td { padding: 5px 8px; text-align: center; border-bottom: 1px solid rgba(120,160,220,.2); }
table.rank tr:nth-child(even) td { background: rgba(190,220,255,.35); }
table.rank td:first-child.left, table.rank td.left { text-align: left; font-weight: 600; white-space: nowrap; }
.medal { display: inline-block; width: 22px; height: 22px; line-height: 22px; border-radius: 5px;
  color: #fff; font-weight: 700; font-size: 12px; }
.badge-s { padding: 2px 10px; border-radius: 10px; font-size: 11.5px; font-weight: 700; color: #fff; }
.b-great { background: #1fae6a; } .b-good { background: #3b7bf0; }
.b-warn { background: #f59e0b; } .b-covid { background: #8b8cf5; }
.note { font-size: 11px; color: #7f95b8; padding: 0 4px 4px 4px; }

/* ---------- Regresi ---------- */
.mgrid { display: grid; grid-template-columns: repeat(3, 1fr); gap: 8px; margin-bottom: 4px; }
.mgrid2 { display: grid; grid-template-columns: repeat(2, 1fr); gap: 10px; }
.mbox { background: rgba(255,255,255,.75); border: 1px solid #fff; border-radius: 8px; text-align: center; padding: 7px 4px; }
.mbox b { display: block; font-size: 17px; color: #1f4aa8; } .mbox span { font-size: 10.5px; color: #7f95b8; }
.interp { background: rgba(255,255,255,.75); border-left: 4px solid #3b7bf0; border-radius: 6px;
  padding: 10px 14px; font-size: 13px; color: #2c4a7c; line-height: 1.6; margin-top: 6px; }

/* ---------- Peluang bisnis ---------- */
.biz-scope { background: rgba(255,255,255,.7); border-left: 4px solid #ffb23e; border-radius: 6px;
  padding: 8px 12px; font-size: 12px; color: #5b78a3; margin-bottom: 14px; line-height: 1.5; }
.opp-grid { display: grid; grid-template-columns: repeat(3, 1fr); gap: 14px; }
@media (max-width: 1250px) { .opp-grid { grid-template-columns: repeat(2, 1fr); } }
@media (max-width: 760px)  { .opp-grid { grid-template-columns: 1fr; } }
.opp { background: rgba(255,255,255,.7); border: 1px solid #fff; border-top: 4px solid #3b7bf0;
  border-radius: 10px; padding: 12px 14px; box-shadow: 0 4px 14px rgba(80,130,200,.15); }
.opp-h { display: flex; align-items: center; gap: 10px; margin-bottom: 8px; }
.opp-ic { width: 36px; height: 36px; border-radius: 9px; color: #fff; display: flex; align-items: center;
  justify-content: center; font-size: 16px; flex-shrink: 0; }
.opp h4 { margin: 0; font-size: 14px; font-weight: 800; color: #1f4aa8; line-height: 1.25; }
.sig { background: rgba(59,123,240,.1); border-radius: 6px; padding: 7px 9px; font-size: 12px;
  color: #2c4a7c; line-height: 1.5; margin-bottom: 8px; }
.opp-p { font-size: 12.5px; color: #2c4a7c; line-height: 1.5; margin: 0 0 6px 0; }
.opp-tags { margin-top: 8px; display: flex; gap: 6px; flex-wrap: wrap; }
.tag { padding: 2px 10px; border-radius: 10px; font-size: 11px; font-weight: 700; color: #fff; }
.t-green { background: #1fae6a; } .t-blue { background: #3b7bf0; }
.t-amber { background: #f59e0b; } .t-red { background: #e5484d; }
"

# JavaScript: kamus + penukar bahasa (teks statis) + jam
lang_js <- paste0("
var TR = ", TR_JSON, ";
function applyLang(l){
  document.documentElement.lang = l;
  $('.i18n').each(function(){
    var k = $(this).attr('data-k');
    if (TR[k] && TR[k][l] !== undefined) { $(this).html(TR[k][l]); }
  });
  if (TR.doc_title) { document.title = TR.doc_title[l]; }
}
$(document).on('change', 'input[name=lang]', function(){ applyLang($(this).val()); });
$(document).on('shiny:connected', function(){
  applyLang($('input[name=lang]:checked').val() || 'id');
});
")

clock_js <- "
function pad(n){ return (n<10?'0':'') + n; }
function tick(){
  var d = new Date();
  var s = d.getFullYear()+'-'+pad(d.getMonth()+1)+'-'+pad(d.getDate())+'  '+
          pad(d.getHours())+':'+pad(d.getMinutes())+':'+pad(d.getSeconds());
  var el = document.getElementById('clock');
  if (el) el.textContent = s;
}
setInterval(tick, 1000); tick();
"

# ---------------------------------------------------------------------
# 6. UI
# ---------------------------------------------------------------------
LAST_BIAYA <- local({ x <- df[!is.na(df$biaya), ]; x$biaya[which.max(x$tahun)] })
KEYS_CLIMB_X <- c("tahun", "percobaan", "summit", "izin_pendaki", "klien", "staf", "pekerja", "wisatawan")
KEYS_CLIMB_Y <- c("summit", "kematian", "sukses", "rate_mati", "gagal_wisatawan")
KEYS_ECON_X  <- c("tahun", "izin_pendaki", "klien", "staf", "percobaan", "summit", "wisatawan", "porter", "biaya")
KEYS_ECON_Y  <- c("pendapatan", "porter", "biaya", "wisatawan")
KEYS_ENV_X   <- c("tahun", "percobaan", "summit", "klien", "staf", "pekerja", "izin_pendaki")
KEYS_ENV_Y   <- c("limbah", "sampah", "pekerja", "staf")
KEYS_DATA_X  <- names(VAR_LAB$id)
KEYS_DATA_Y  <- setdiff(names(VAR_LAB$id), "tahun")

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = "EVEREST",
    tags$li(class = "dropdown", tags$a(href = "#", icon("mountain"), " ", tx("hdr_nepal"))),
    tags$li(class = "dropdown", tags$a(href = "#", icon("clock"), " ", span(id = "clock", "--"))),
    tags$li(class = "dropdown lang-switch", title = "Bahasa / Language",
            radioButtons("lang", NULL, choices = c("ID" = "id", "EN" = "en"),
                         selected = "id", inline = TRUE))
  ),
  
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem(tx("nav_home"),  tabName = "beranda",    icon = icon("home")),
      menuItem(tx("nav_climb"), tabName = "pendakian",  icon = icon("hiking")),
      menuItem(tx("nav_econ"),  tabName = "ekonomi",    icon = icon("coins")),
      menuItem(tx("nav_env"),   tabName = "lingkungan", icon = icon("leaf")),
      menuItem(tx("nav_data"),  tabName = "data",       icon = icon("table")),
      menuItem(tx("nav_biz"),   tabName = "bisnis",     icon = icon("lightbulb"))
    ),
    hr(style = "border-color: rgba(100,150,220,.3);"),
    sliderInput("rentang", tx("lbl_range"), min = min(YEARS), max = max(YEARS),
                value = c(min(YEARS), max(YEARS)), step = 1, sep = "", ticks = FALSE),
    div(class = "side-note", tx("side_note"))
  ),
  
  dashboardBody(
    tags$head(tags$title("Dashboard Ekspedisi Gunung Everest"), tags$style(HTML(css))),
    
    div(class = "banner-wrap",
        div(class = "banner", tx("banner_title"),
            tags$small(tx("banner_sub")))),
    
    tabItems(
      
      # ============================ 1. BERANDA ============================
      tabItem(tabName = "beranda",
              uiOutput("hero"),
              fluidRow(
                column(3, kpi("hiking",         "kpi_attempts", "k_percobaan",  "#5b8def")),
                column(3, kpi("flag-checkered", "kpi_summit",   "k_summit",     "#2fd4b4")),
                column(3, kpi("heartbeat",      "kpi_deaths",   "k_kematian",   "#ff7a7a")),
                column(3, kpi("coins",          "kpi_revenue",  "k_pendapatan", "#ffb23e"))
              ),
              fluidRow(
                column(5, panel("pn_donut", plotlyOutput("donut", height = "250px"))),
                column(7, panel("pn_trend", plotlyOutput("line_trend", height = "250px")))
              ),
              fluidRow(
                column(6, panel("pn_highlights", uiOutput("sorotan"))),
                column(6, panel("pn_guide",
                                div(class = "navcard", div(class = "ni", style = "background:#5b8def;", icon("hiking")),
                                    div(tags$b(tx("nav_climb")), div(tx("g_climb")))),
                                div(class = "navcard", div(class = "ni", style = "background:#ffb23e;", icon("coins")),
                                    div(tags$b(tx("nav_econ")), div(tx("g_econ")))),
                                div(class = "navcard", div(class = "ni", style = "background:#2fd4b4;", icon("leaf")),
                                    div(tags$b(tx("nav_env")), div(tx("g_env")))),
                                div(class = "navcard", div(class = "ni", style = "background:#8b8cf5;", icon("table")),
                                    div(tags$b(tx("nav_data")), div(tx("g_data")))),
                                div(class = "navcard", div(class = "ni", style = "background:#ff9a5a;", icon("lightbulb")),
                                    div(tags$b(tx("nav_biz")), div(tx("g_biz"))))
                ))
              )
      ),
      
      # ============================ 2. PENDAKIAN ============================
      tabItem(tabName = "pendakian",
              fluidRow(
                column(6, panel("pn_summit", plotlyOutput("summit_combo", height = "270px"))),
                column(6, panel("pn_death",  plotlyOutput("kematian_combo", height = "270px")))
              ),
              panel("pn_rank", uiOutput("tabel_rank")),
              regUI("reg_pendakian", KEYS_CLIMB_X, KEYS_CLIMB_Y, x_sel = "percobaan", y_sel = "summit")
      ),
      
      # ============================ 3. EKONOMI ============================
      tabItem(tabName = "ekonomi",
              fluidRow(
                column(8, panel("pn_tourists", plotlyOutput("combo_wisata", height = "270px"))),
                column(4, panel("pn_indic", uiOutput("indikator")))
              ),
              fluidRow(
                column(6, panel("pn_cost",
                                plotlyOutput("combo_biaya", height = "260px"),
                                div(class = "note", tx("pn_cost_n")))),
                column(6, panel("pn_revenue", plotlyOutput("bar_pendapatan", height = "260px")))
              ),
              regUI("reg_ekonomi", KEYS_ECON_X, KEYS_ECON_Y, x_sel = "izin_pendaki", y_sel = "pendapatan")
      ),
      
      # ============================ 4. LINGKUNGAN & SDM ============================
      tabItem(tabName = "lingkungan",
              fluidRow(
                column(6, panel("pn_waste",  plotlyOutput("bar_sampah", height = "260px"))),
                column(6, panel("pn_people", plotlyOutput("bar_tenaga", height = "260px")))
              ),
              fluidRow(
                column(6, panel("pn_radar",
                                plotlyOutput("radar", height = "300px"),
                                div(class = "note", tx("pn_radar_n")))),
                column(6, panel("pn_envsum", uiOutput("env_sum")))
              ),
              regUI("reg_lingkungan", KEYS_ENV_X, KEYS_ENV_Y, x_sel = "percobaan", y_sel = "limbah")
      ),
      
      # ============================ 5. DATA & REGRESI KUSTOM ============================
      tabItem(tabName = "data",
              panel("pn_table", uiOutput("tabel_data")),
              panel("pn_heat",
                    plotlyOutput("heat", height = "430px"),
                    div(class = "note", tx("heat_note"))),
              regUI("reg_data", KEYS_DATA_X, KEYS_DATA_Y, x_sel = "percobaan", y_sel = "kematian")
      ),
      
      # ============================ 6. PELUANG BISNIS (BARU) ============================
      tabItem(tabName = "bisnis",
              div(class = "hero hero-biz",
                  icon("lightbulb", class = "bg-ico"),
                  h2(tx("biz_title")),
                  p(tx("biz_intro"))),
              uiOutput("biz_scope"),
              fluidRow(
                column(3, kpi("chart-line",    "biz_k_market", "b_market", "#5b8def")),
                column(3, kpi("tags",          "biz_k_price",  "b_price",  "#ffb23e")),
                column(3, kpi("recycle",       "biz_k_waste",  "b_waste",  "#2fd4b4")),
                column(3, kpi("user-friends",  "biz_k_ratio",  "b_ratio",  "#8b8cf5"))
              ),
              fluidRow(
                column(6, panel("biz_c1", plotlyOutput("biz_c1", height = "270px"),
                                div(class = "note", tx("biz_c1_n")))),
                column(6, panel("biz_c2", plotlyOutput("biz_c2", height = "270px"),
                                div(class = "note", tx("biz_c2_n"))))
              ),
              panel("opp_h", uiOutput("biz_opps"), div(class = "note", style = "margin-top:8px;", tx("opp_note"))),
              fluidRow(
                column(6, panel("biz_c3", plotlyOutput("biz_c3", height = "270px"))),
                column(6, panel("biz_c4", plotlyOutput("biz_c4", height = "270px")))
              ),
              fluidRow(
                column(7, panel("biz_sim",
                                fluidRow(
                                  column(6, numericInput("sim_n", tx("sim_n"), value = 20, min = 0, step = 1)),
                                  column(6, numericInput("sim_price", tx("sim_price"), value = LAST_BIAYA, min = 0, step = 1000))
                                ),
                                fluidRow(
                                  column(6, sliderInput("sim_var", tx("sim_var"), min = 20, max = 95, value = 60,
                                                        step = 5, post = "%", ticks = FALSE)),
                                  column(6, numericInput("sim_fix", tx("sim_fix"), value = 100000, min = 0, step = 5000))
                                ),
                                uiOutput("sim_out"),
                                div(class = "note", style = "margin-top:8px;", tx("sim_note")))),
                column(5, panel("biz_risk_h", uiOutput("biz_risk")))
              )
      )
    ),
    tags$script(HTML(lang_js)),
    tags$script(HTML(clock_js))
  )
)

# ---------------------------------------------------------------------
# 7. DATA TURUNAN UNTUK HALAMAN PELUANG BISNIS
# ---------------------------------------------------------------------
Y1 <- max(YEARS)    # tahun terbaru pada dataset
Y0 <- 2021          # tahun dasar pembanding (tahun pertama pasca-pandemi)

bz <- df %>%
  mutate(
    th       = as.character(tahun),
    # estimasi nilai pasar ekspedisi (juta USD) = klien asing x total biaya per klien
    nilai    = ifelse(!is.na(biaya) & !is.na(klien) & klien > 0, klien * biaya / 1e6, NA_real_),
    izin_plot = ifelse(!is.na(biaya), izin_biaya, NA_real_),
    layanan  = ifelse(!is.na(biaya), biaya - izin_biaya, NA_real_),
    pangsa_layanan = ifelse(!is.na(biaya), (biaya - izin_biaya) / biaya * 100, NA_real_),
    rasio    = ifelse(!is.na(klien) & klien > 0, staf / klien, NA_real_)
  )

# baris terbaru yang nilainya tersedia untuk sebuah kolom
lv <- function(col) {
  x <- bz[!is.na(bz[[col]]), , drop = FALSE]
  x[which.max(x$tahun), , drop = FALSE]
}
val <- function(r, col) if (nrow(r) == 1) r[[col]][1] else NA_real_

level_cls <- function(level, kind) {
  if (kind == "pot") c(high = "t-green", mid = "t-blue", low = "t-amber")[[level]]
  else               c(high = "t-red",   mid = "t-amber", low = "t-green")[[level]]
}

opp_card <- function(ic, color, k, signal, l, pot, risk) {
  div(class = "opp", style = paste0("border-top-color:", color, ";"),
      div(class = "opp-h",
          div(class = "opp-ic", style = paste0("background:", color, ";"), icon(ic)),
          tags$h4(tr(paste0(k, "_t"), l))),
      div(class = "sig", icon("chart-line"), " ", tags$b(tr("opp_sig", l)), " ", signal),
      p(class = "opp-p", tags$b(tr("opp_idea", l)), " ", tr(paste0(k, "_i"), l)),
      p(class = "opp-p", tags$b(tr("opp_target", l)), " ", tr(paste0(k, "_g"), l)),
      div(class = "opp-tags",
          span(class = paste("tag", level_cls(pot, "pot")),
               paste0(tr("opp_pot", l), ": ", tr(paste0("lvl_", pot), l))),
          span(class = paste("tag", level_cls(risk, "risk")),
               paste0(tr("opp_risk", l), ": ", tr(paste0("lvl_", risk), l)))))
}

# ---------------------------------------------------------------------
# 8. SERVER
# ---------------------------------------------------------------------
server <- function(input, output, session) {
  
  # bahasa aktif: "id" atau "en"
  L <- reactive(if (identical(input$lang, "en")) "en" else "id")
  
  d <- reactive({
    req(input$rentang)
    df %>% filter(tahun >= input$rentang[1], tahun <= input$rentang[2]) %>%
      arrange(tahun) %>% mutate(th = as.character(tahun))
  })
  fy     <- reactive({ req(input$rentang); input$rentang[2] })
  fokus  <- reactive(df %>% filter(tahun == fy()))
  prev   <- reactive(df %>% filter(tahun == fy() - 1))
  
  # ---------- Modul regresi ----------
  regServer("reg_pendakian",  d, L, KEYS_CLIMB_X, KEYS_CLIMB_Y)
  regServer("reg_ekonomi",    d, L, KEYS_ECON_X,  KEYS_ECON_Y)
  regServer("reg_lingkungan", d, L, KEYS_ENV_X,   KEYS_ENV_Y)
  regServer("reg_data",       d, L, KEYS_DATA_X,  KEYS_DATA_Y)
  
  # ================= BERANDA =================
  output$hero <- renderUI({
    l <- L()
    div(class = "hero",
        icon("mountain", class = "bg-ico"),
        h2(tr("hero_h", l)),
        p(sprintf(tr("hero_p1", l), min(YEARS), max(YEARS))),
        p(HTML(tr("hero_p2", l))))
  })
  
  output$k_percobaan  <- renderText(fmt(sum(d()$percobaan,  na.rm = TRUE)))
  output$k_summit     <- renderText(fmt(sum(d()$summit,     na.rm = TRUE)))
  output$k_kematian   <- renderText(fmt(sum(d()$kematian,   na.rm = TRUE)))
  output$k_pendapatan <- renderText(fmt(sum(d()$pendapatan, na.rm = TRUE), 2))
  
  output$donut <- renderPlotly({
    l <- L(); x <- d()
    summit <- sum(x$summit, na.rm = TRUE)
    coba   <- sum(x$percobaan, na.rm = TRUE)
    gagal  <- max(coba - summit, 0)
    rate   <- if (coba > 0) summit / coba * 100 else 0
    plot_ly(labels = c(tr("d_success", l), tr("d_fail", l)), values = c(summit, gagal),
            type = "pie", hole = 0.62,
            marker = list(colors = c(COL$teal, COL$violet), line = list(color = "#ffffff", width = 2)),
            textinfo = "percent", textfont = list(color = "#fff", size = 12),
            sort = FALSE, direction = "clockwise") %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
             margin = list(l = 10, r = 10, t = 10, b = 10),
             legend = list(orientation = "h", x = 0.05, y = -0.05),
             font = list(color = "#4a6a96"),
             annotations = list(list(text = paste0("<b>", fmt(rate, 1), "%</b><br>", tr("d_center", l)),
                                     x = 0.5, y = 0.5, showarrow = FALSE,
                                     font = list(size = 15, color = "#1f4aa8")))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$line_trend <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_trace(y = ~percobaan, type = "scatter", mode = "lines+markers", name = slab("percobaan", l),
                line = list(color = COL$blue, width = 2.5), marker = list(color = COL$blue, size = 6)) %>%
      add_trace(y = ~summit, type = "scatter", mode = "lines+markers", name = slab("summit", l),
                line = list(color = COL$yellow, width = 2.5), marker = list(color = COL$yellow, size = 6)) %>%
      style_plot()
  })
  
  output$sorotan <- renderUI({
    l <- L(); x <- d(); req(nrow(x) > 0)
    best  <- x[which.max(x$summit), ]
    worst <- x[which.max(x$kematian), ]
    srate <- x[which.max(x$sukses), ]
    inc   <- x[which.max(x$pendapatan), ]
    wavg  <- sum(x$summit, na.rm = TRUE) / sum(x$percobaan, na.rm = TRUE) * 100
    tags$ul(class = "sorotan",
            tags$li(icon("flag-checkered"), tr("so_best", l), tags$b(best$tahun),
                    paste0(" (", fmt(best$summit), " ", tr("u_climbers", l), ")")),
            tags$li(icon("percent"), tr("so_rate", l), tags$b(srate$tahun),
                    paste0(" (", fmt(srate$sukses, 1), "%)")),
            tags$li(icon("heartbeat"), tr("so_death", l), tags$b(worst$tahun),
                    paste0(" (", fmt(worst$kematian), " ", tr("u_deaths", l), ")")),
            tags$li(icon("coins"), tr("so_rev", l), tags$b(inc$tahun),
                    paste0(" (", fmt(inc$pendapatan, 2), " ", tr("u_musd", l), ")")),
            tags$li(icon("chart-line"), tr("so_avg", l),
                    tags$b(paste0(fmt(wavg, 1), "%")), tr("so_avg_n", l))
    )
  })
  
  # ================= PENDAKIAN =================
  output$summit_combo <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~summit, name = vlab("summit", l), marker = list(color = COL$teal)) %>%
      add_trace(y = ~sukses, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("sukses", l),
                line = list(color = COL$yellow, width = 3), marker = list(color = COL$yellow, size = 7)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, ticksuffix = "%",
                           range = c(0, 100), fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 45, t = 10, b = 35))
  })
  
  output$kematian_combo <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~kematian, name = vlab("kematian", l), marker = list(color = COL$red)) %>%
      add_trace(y = ~rate_mati, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("rate_mati", l),
                line = list(color = COL$navy, width = 3), marker = list(color = COL$navy, size = 7)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, ticksuffix = "%",
                           rangemode = "tozero", fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 50, t = 10, b = 35))
  })
  
  output$tabel_rank <- renderUI({
    l <- L()
    x <- d() %>% arrange(desc(summit)) %>% mutate(rank = row_number())
    medal_col <- c("#ef5350", "#26c6da", "#ffb300")
    status <- function(coba, sukses, mati) {
      if (coba < 100) return(span(class = "badge-s b-covid", tr("st_covid", l)))
      if (mati >= 1.5 || sukses < 60) return(span(class = "badge-s b-warn", tr("st_warn", l)))
      if (sukses >= 75) return(span(class = "badge-s b-great", tr("st_great", l)))
      span(class = "badge-s b-good", tr("st_good", l))
    }
    rows <- lapply(seq_len(nrow(x)), function(i) {
      r <- x[i, ]
      mc <- if (r$rank <= 3) medal_col[r$rank] else "#9fb4d6"
      tags$tr(
        tags$td(span(class = "medal", style = paste0("background:", mc, ";"), r$rank)),
        tags$td(tags$b(r$tahun)), tags$td(fmt(r$percobaan)), tags$td(fmt(r$summit)),
        tags$td(paste0(fmt(r$sukses, 1), "%")), tags$td(fmt(r$kematian)),
        tags$td(status(r$percobaan, r$sukses, r$rate_mati)))
    })
    heads <- c("th_rank", "th_year", "th_attempts", "th_summit", "th_success", "th_deaths", "th_status")
    div(style = "max-height: 330px; overflow-y: auto;",
        tags$table(class = "rank",
                   tags$thead(tags$tr(lapply(unname(sapply(heads, tr, l = l)), tags$th))),
                   tags$tbody(rows)))
  })
  
  # ================= EKONOMI =================
  output$combo_wisata <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~wisatawan, name = vlab("wisatawan", l), marker = list(color = COL$blue)) %>%
      add_trace(y = ~sukses, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("sukses", l),
                line = list(color = COL$yellow, width = 3), marker = list(color = COL$yellow, size = 7)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, ticksuffix = "%",
                           range = c(0, 100), fixedrange = TRUE, title = ""),
             margin = list(l = 60, r = 45, t = 10, b = 35))
  })
  
  output$combo_biaya <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~biaya, name = vlab("biaya", l), marker = list(color = COL$violet)) %>%
      add_trace(y = ~porter, type = "scatter", mode = "lines+markers", name = vlab("porter", l),
                line = list(color = COL$teal, width = 3), marker = list(color = COL$teal, size = 7)) %>%
      style_plot()
  })
  
  output$bar_pendapatan <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~pendapatan, name = vlab("pendapatan", l), marker = list(color = COL$orange)) %>%
      add_trace(y = ~izin_pendaki, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("izin_pendaki", l),
                line = list(color = COL$navy, width = 2.5), marker = list(color = COL$navy, size = 6)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE,
                           rangemode = "tozero", fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 45, t = 10, b = 35))
  })
  
  output$indikator <- renderUI({
    l <- L(); f <- fokus(); p <- prev()
    req(nrow(f) == 1)
    pv <- function(col) if (nrow(p) == 1) p[[col]] else NA_real_
    sub_lbl <- if (nrow(p) == 1) sprintf(tr("ind_vs", l), yr(p$tahun)) else tr("ind_noprev", l)
    row <- function(ic, color, nama, nilai, delta) {
      div(class = "ind",
          div(class = "ind-icon", style = paste0("background:", color, ";"), icon(ic)),
          div(class = "ind-main", div(class = "ind-name", nama), div(class = "ind-sub", sub_lbl, " ", delta)),
          div(class = "ind-val", nilai))
    }
    tagList(
      div(class = "note", style = "font-weight:700;", sprintf(tr("ind_year", l), yr(f$tahun))),
      row("trophy", COL$teal, tr("ind_success", l), paste0(fmt(f$sukses, 1), "%"),
          delta_ui(f$sukses, pv("sukses"), " pp", TRUE)),
      row("heartbeat", "#ff7a7a", tr("ind_death", l), paste0(fmt(f$rate_mati, 2), "%"),
          delta_ui(f$rate_mati, pv("rate_mati"), " pp", FALSE, 2)),
      row("coins", COL$orange, tr("ind_rev", l), fmt(f$pendapatan, 2),
          delta_ui(f$pendapatan, pv("pendapatan"), "", TRUE, 2)),
      row("walking", COL$violet, tr("ind_fail", l), fmt(f$gagal_wisatawan),
          delta_ui(f$gagal_wisatawan, pv("gagal_wisatawan"), "", FALSE, 0))
    )
  })
  
  # ================= LINGKUNGAN & SDM =================
  output$bar_sampah <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~sampah, name = vlab("sampah", l), marker = list(color = COL$blue)) %>%
      add_bars(y = ~limbah, name = vlab("limbah", l), marker = list(color = COL$violet)) %>%
      style_plot() %>% layout(barmode = "group")
  })
  
  output$bar_tenaga <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~klien, name = vlab("klien", l), marker = list(color = COL$violet)) %>%
      add_bars(y = ~staf, name = vlab("staf", l), marker = list(color = COL$teal)) %>%
      add_trace(y = ~izin_pendaki, type = "scatter", mode = "lines+markers", name = vlab("izin_pendaki", l),
                line = list(color = COL$yellow, width = 2), marker = list(color = COL$yellow, size = 5)) %>%
      style_plot() %>% layout(barmode = "group")
  })
  
  output$radar <- renderPlotly({
    l <- L()
    metrik <- c(summit = "rd_summit", pekerja = "rd_pekerja", staf = "rd_staf",
                klien = "rd_klien", sampah = "rd_sampah", pendapatan = "rd_pend")
    mx <- sapply(names(metrik), function(k) max(df[[k]], na.rm = TRUE))
    f  <- fokus(); req(nrow(f) == 1)
    nf <- sapply(names(metrik), function(k) f[[k]][1] / mx[k] * 100)
    na <- sapply(names(metrik), function(k) mean(d()[[k]], na.rm = TRUE) / mx[k] * 100)
    lab <- unname(sapply(metrik, tr, l = l))
    plot_ly(type = "scatterpolar", mode = "lines+markers", fill = "toself") %>%
      add_trace(r = c(na, na[1]), theta = c(lab, lab[1]), name = tr("rd_avg", l),
                fillcolor = "rgba(47,212,180,.35)", line = list(color = COL$teal, width = 2),
                marker = list(color = COL$teal, size = 5)) %>%
      add_trace(r = c(nf, nf[1]), theta = c(lab, lab[1]), name = sprintf(tr("rd_year", l), yr(fy())),
                fillcolor = "rgba(139,140,245,.45)", line = list(color = COL$violet, width = 2),
                marker = list(color = COL$violet, size = 5)) %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)", font = list(size = 11, color = "#4a6a96"),
             margin = list(l = 50, r = 50, t = 20, b = 30),
             polar = list(bgcolor = "rgba(255,255,255,.25)",
                          radialaxis = list(range = c(0, 100), showticklabels = FALSE,
                                            gridcolor = "rgba(120,160,220,.3)"),
                          angularaxis = list(gridcolor = "rgba(120,160,220,.3)")),
             legend = list(orientation = "h", x = 0.02, y = -0.08)) %>%
      config(displayModeBar = FALSE)
  })
  
  output$env_sum <- renderUI({
    l <- L(); x <- d(); f <- fokus(); req(nrow(x) > 0, nrow(f) == 1)
    rasio <- if (!is.na(f$klien) && f$klien > 0) f$staf / f$klien else NA_real_
    tagList(
      div(class = "mgrid2",
          mbox(fmt(sum(x$sampah, na.rm = TRUE)), tr("env_waste", l)),
          mbox(fmt(mean(x$limbah, na.rm = TRUE), 1), tr("env_limbah", l)),
          mbox(fmt(f$pekerja), sprintf(tr("env_workers", l), yr(f$tahun))),
          mbox(fmt(rasio, 2), sprintf(tr("env_ratio", l), yr(f$tahun)))),
      div(class = "note", style = "margin-top:10px;", tr("env_note", l))
    )
  })
  
  # ================= DATA & REGRESI KUSTOM =================
  output$tabel_data <- renderUI({
    l <- L(); x <- d(); req(nrow(x) > 0)
    keys <- setdiff(names(VAR_LAB$id), "tahun")
    head <- tags$tr(tags$th(tr("tbl_var", l)), lapply(x$tahun, tags$th))
    body <- lapply(keys, function(k) {
      dec <- if (k %in% names(DEC)) DEC[[k]] else 0
      tags$tr(tags$td(class = "left", vlab(k, l)), lapply(x[[k]], function(v) tags$td(fmt(v, dec))))
    })
    div(style = "overflow-x: auto;",
        tags$table(class = "rank", tags$thead(head), tags$tbody(body)),
        div(class = "note", style = "margin-top:6px;", tr("tbl_note", l)))
  })
  
  output$heat <- renderPlotly({
    l <- L()
    keys <- names(SHORT$id)
    x <- d(); req(nrow(x) >= 3)
    sub <- x[, keys]
    sub <- sub[, sapply(sub, function(v) isTRUE(sd(v, na.rm = TRUE) > 0)), drop = FALSE]
    cm <- suppressWarnings(cor(sub, use = "pairwise.complete.obs"))
    lab <- slab(colnames(cm), l)
    plot_ly(x = lab, y = lab, z = round(cm, 2), type = "heatmap",
            zmin = -1, zmax = 1, text = round(cm, 2), texttemplate = "%{text}",
            colorscale = list(c(0, "#ef5350"), c(0.5, "#ffffff"), c(1, "#3b7bf0")),
            hovertemplate = "%{y} vs %{x}<br>r = %{z}<extra></extra>") %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
             font = list(size = 11, color = "#4a6a96"),
             margin = list(l = 90, r = 20, t = 10, b = 90),
             xaxis = list(fixedrange = TRUE, tickangle = -40),
             yaxis = list(fixedrange = TRUE, autorange = "reversed")) %>%
      config(displayModeBar = FALSE)
  })
  
  # ================= PELUANG BISNIS =================
  output$biz_scope <- renderUI({
    l <- L()
    div(class = "biz-scope", icon("info-circle"), " ", sprintf(tr("biz_scope", l), min(YEARS), max(YEARS)))
  })
  
  output$b_market <- renderText(fmt(lv("nilai")$nilai, 1))
  output$b_price  <- renderText(fmt(lv("biaya")$biaya))
  output$b_waste  <- renderText(fmt(lv("sampah")$sampah))
  output$b_ratio  <- renderText(fmt(lv("rasio")$rasio, 2))
  
  output$biz_c1 <- renderPlotly({
    l <- L()
    plot_ly(bz, x = ~th) %>%
      add_bars(y = ~nilai, name = tr("sr_value", l), marker = list(color = COL$blue)) %>%
      add_trace(y = ~biaya, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("biaya", l),
                line = list(color = COL$orange, width = 3), marker = list(color = COL$orange, size = 7)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE,
                           rangemode = "tozero", fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 60, t = 10, b = 35))
  })
  
  output$biz_c2 <- renderPlotly({
    l <- L()
    plot_ly(bz, x = ~th) %>%
      add_bars(y = ~izin_plot, name = tr("sr_permit", l), marker = list(color = COL$grey)) %>%
      add_bars(y = ~layanan, name = tr("sr_service", l), marker = list(color = COL$violet)) %>%
      add_trace(y = ~pangsa_layanan, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = tr("sr_share", l),
                line = list(color = COL$teal, width = 3), marker = list(color = COL$teal, size = 7)) %>%
      style_plot() %>%
      layout(barmode = "stack",
             yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, ticksuffix = "%",
                           range = c(0, 100), fixedrange = TRUE, title = ""),
             margin = list(l = 55, r = 45, t = 10, b = 35))
  })
  
  output$biz_c3 <- renderPlotly({
    l <- L()
    plot_ly(bz, x = ~th) %>%
      add_bars(y = ~klien, name = vlab("klien", l), marker = list(color = COL$violet)) %>%
      add_bars(y = ~staf, name = vlab("staf", l), marker = list(color = COL$teal)) %>%
      add_trace(y = ~rasio, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = tr("sr_ratio", l),
                line = list(color = COL$yellow, width = 3), marker = list(color = COL$yellow, size = 7)) %>%
      style_plot() %>%
      layout(barmode = "group",
             yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE,
                           rangemode = "tozero", fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 45, t = 10, b = 35))
  })
  
  output$biz_c4 <- renderPlotly({
    l <- L()
    plot_ly(bz, x = ~th) %>%
      add_bars(y = ~sampah, name = vlab("sampah", l), marker = list(color = COL$blue)) %>%
      add_trace(y = ~porter, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("porter", l),
                line = list(color = COL$orange, width = 3), marker = list(color = COL$orange, size = 7)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE,
                           rangemode = "tozero", fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 60, t = 10, b = 35))
  })
  
  output$biz_opps <- renderUI({
    l <- L()
    A  <- bz[bz$tahun == Y1, , drop = FALSE]          # tahun terbaru
    B  <- bz[bz$tahun == Y0, , drop = FALSE]          # tahun dasar
    F0 <- bz[bz$tahun == min(YEARS), , drop = FALSE]  # tahun pertama dataset
    lb <- lv("biaya"); ln <- lv("nilai")
    pk <- bz[which.max(bz$kematian), , drop = FALSE]
    peak_w   <- max(bz$wisatawan, na.rm = TRUE)
    peak_wy  <- bz$tahun[which.max(bz$wisatawan)]
    ratio_w  <- val(A, "wisatawan") / val(A, "percobaan")
    waste0   <- val(F0, "sampah")
    mult     <- if (!is.na(waste0) && waste0 > 0) val(A, "sampah") / waste0 else NA_real_
    ratio_av <- mean(bz$rasio[bz$tahun >= Y0], na.rm = TRUE)
    
    sigA <- S(l,
              "Harga paket berubah %s (USD %s pada %s menjadi USD %s pada %s); estimasi nilai pasar berubah %s menjadi USD %s juta. Porsi biaya layanan di luar izin bergeser dari %s%% ke %s%%.",
              "Package price changed by %s (USD %s in %s to USD %s in %s); estimated market value changed by %s to USD %s million. The service share outside permits moved from %s%% to %s%%.",
              sg(pc(lb$biaya, val(B, "biaya"))), fmt(val(B, "biaya")), yr(Y0), fmt(lb$biaya), yr(lb$tahun),
              sg(pc(ln$nilai, val(B, "nilai"))), fmt(ln$nilai, 1),
              fmt(val(B, "pangsa_layanan"), 1), fmt(lb$pangsa_layanan, 1))
    
    sigB <- S(l,
              "Wisatawan kawasan Everest tercatat %s pada %s, sekitar %s\u00d7 jumlah percobaan pendakian; %s dibanding puncaknya (%s pada %s). Wisatawan yang gagal ke puncak: %s.",
              "Everest-region tourists totalled %s in %s, about %s\u00d7 the number of climbing attempts; %s versus the peak (%s in %s). Tourists who did not summit: %s.",
              fmt(val(A, "wisatawan")), yr(Y1), fmt(ratio_w, 0), sg(pc(val(A, "wisatawan"), peak_w)),
              fmt(peak_w), yr(peak_wy), fmt(val(A, "gagal_wisatawan")))
    
    sigC <- S(l,
              "Sampah diangkut berubah dari %s ton (%s) menjadi %s ton (%s), atau sekitar %s kali lipat; estimasi limbah musiman %s.",
              "Waste removed changed from %s tons (%s) to %s tons (%s), about %s times; estimated seasonal waste is %s.",
              fmt(waste0), yr(min(YEARS)), fmt(val(A, "sampah")), yr(Y1), fmt(mult, 1), fmt(val(A, "limbah"), 1))
    
    sigD <- S(l,
              "Jumlah pekerja berubah %s (%s \u2192 %s, %s\u2013%s) dan penghasilan porter Sherpa berubah %s (USD %s \u2192 USD %s). Rata-rata ada %s staf pendukung per klien asing.",
              "The number of workers changed by %s (%s \u2192 %s, %s\u2013%s) and Sherpa porter income changed by %s (USD %s \u2192 USD %s). On average there are %s support staff per foreign client.",
              sg(pc(val(A, "pekerja"), val(B, "pekerja"))), fmt(val(B, "pekerja")), fmt(val(A, "pekerja")),
              yr(Y0), yr(Y1), sg(pc(val(A, "porter"), val(B, "porter"))),
              fmt(val(B, "porter")), fmt(val(A, "porter")), fmt(ratio_av, 2))
    
    sigE <- S(l,
              "Kematian %s jiwa (%s%%) pada %s, dibanding puncak %s jiwa (%s%%) pada %s; percobaan pendakian berubah %s sejak %s.",
              "Deaths were %s (%s%%) in %s, versus a peak of %s (%s%%) in %s; climbing attempts changed by %s since %s.",
              fmt(val(A, "kematian")), fmt(val(A, "rate_mati"), 2), yr(Y1),
              fmt(pk$kematian), fmt(pk$rate_mati, 2), yr(pk$tahun),
              sg(pc(val(A, "percobaan"), val(B, "percobaan"))), yr(Y0))
    
    sigF <- S(l,
              "Percobaan pendakian berubah %s (%s \u2192 %s, %s\u2013%s) dan izin pendaki asing berubah %s; volume yang makin besar menuntut koordinasi izin, logistik, dan komunikasi yang lebih terstruktur.",
              "Climbing attempts changed by %s (%s \u2192 %s, %s\u2013%s) and foreign climbing permits changed by %s; growing volume calls for more structured permit, logistics and communication coordination.",
              sg(pc(val(A, "percobaan"), val(B, "percobaan"))), fmt(val(B, "percobaan")), fmt(val(A, "percobaan")),
              yr(Y0), yr(Y1), sg(pc(val(A, "izin_pendaki"), val(B, "izin_pendaki"))))
    
    div(class = "opp-grid",
        opp_card("gem",              COL$orange, "oa", sigA, l, "high", "mid"),
        opp_card("campground",       COL$blue,   "ob", sigB, l, "high", "mid"),
        opp_card("recycle",          COL$teal,   "oc", sigC, l, "mid",  "mid"),
        opp_card("user-graduate",    COL$violet, "od", sigD, l, "mid",  "low"),
        opp_card("briefcase-medical", COL$red,   "oe", sigE, l, "high", "mid"),
        opp_card("laptop-code",      COL$navy,   "of", sigF, l, "mid",  "low"))
  })
  
  output$biz_risk <- renderUI({
    l <- L()
    pk <- bz[which.max(bz$kematian), , drop = FALSE]
    c20 <- bz[bz$tahun == 2020, , drop = FALSE]
    tags$ul(class = "sorotan",
            tags$li(icon("balance-scale"), S(l,
                                             "Regulasi: biaya izin tetap USD %s per orang sepanjang data; perubahan kebijakan izin atau kuota dapat langsung mengubah struktur biaya dan permintaan.",
                                             "Regulation: the permit fee stays at USD %s per person throughout the data; changes to permit or quota policy can immediately reshape costs and demand.",
                                             fmt(max(df$izin_biaya, na.rm = TRUE)))),
            tags$li(icon("exclamation-triangle"), S(l,
                                                    "Guncangan eksternal: pada 2020 hanya ada %s percobaan dan pendapatan Nepal USD %s juta (pandemi COVID-19). Bisnis sangat bergantung pada satu destinasi dan satu musim.",
                                                    "External shocks: in 2020 there were only %s attempts and Nepal revenue of USD %s million (COVID-19 pandemic). The business depends heavily on a single destination and season.",
                                                    fmt(val(c20, "percobaan")), fmt(val(c20, "pendapatan"), 2))),
            tags$li(icon("heartbeat"), S(l,
                                         "Keselamatan & reputasi: puncak kematian %s jiwa (%s%%) pada %s dapat memukul kepercayaan pelanggan dan biaya asuransi.",
                                         "Safety & reputation: the peak of %s deaths (%s%%) in %s can hurt customer trust and raise insurance costs.",
                                         fmt(pk$kematian), fmt(pk$rate_mati, 2), yr(pk$tahun))),
            tags$li(icon("database"), S(l,
                                        "Keterbatasan data: hanya %s tahun (sisi Nepal), sebagian biaya ekspedisi kosong ('-'), dan data wisatawan 2019\u20132021 tampak tidak konsisten dengan tahun lain. Anggap semua angka indikatif, bukan nasihat investasi.",
                                        "Data limitations: only %s years (Nepal side), some expedition costs are blank ('-'), and the 2019\u20132021 tourist figures look inconsistent with other years. Treat all numbers as indicative, not investment advice.",
                                        length(YEARS)))
    )
  })
  
  # ---- simulator ekonomi operator ekspedisi ----
  permit_now <- lv("izin_biaya")$izin_biaya
  
  output$sim_out <- renderUI({
    l <- L()
    n <- input$sim_n; pr <- input$sim_price; v <- input$sim_var; fx <- input$sim_fix
    validate(need(isTRUE(!is.na(n) && !is.na(pr) && !is.na(fx) && n >= 0 && pr >= 0 && fx >= 0),
                  tr("sim_invalid", l)))
    pendapatan <- n * pr
    izin_tot   <- n * permit_now
    vcost      <- n * max(pr - permit_now, 0) * v / 100
    laba       <- pendapatan - izin_tot - vcost - fx
    marjin     <- if (pendapatan > 0) laba / pendapatan * 100 else NA_real_
    kontribusi <- max(pr - permit_now, 0) * (1 - v / 100)     # laba kotor per klien
    impas      <- if (kontribusi > 0) ceiling(fx / kontribusi) else NA_real_
    warna      <- if (laba >= 0) "#1fae6a" else "#e5484d"
    div(class = "mgrid",
        mbox(fmt(pendapatan), tr("sim_rev", l)),
        mbox(fmt(izin_tot),   tr("sim_perm", l)),
        mbox(fmt(vcost),      tr("sim_vcost", l)),
        mbox(fmt(laba),       tr("sim_prof", l), color = warna),
        mbox(if (is.na(marjin)) "-" else paste0(fmt(marjin, 1), "%"), tr("sim_marg", l), color = warna),
        mbox(fmt(impas),      tr("sim_be", l)))
  })
}

shinyApp(ui, server)