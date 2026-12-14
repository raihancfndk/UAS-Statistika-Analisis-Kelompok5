library(psych); library(forecast); library(tseries)

# 1. IMPORT & PREPROCESSING -----------------------------------------------
baca_data <- function(file_detail = "Detail_Transaksi_Seblak_Tandes_View.csv",
                      file_menu   = "Daftar_Harga_Menu_Seblak_Tandes_View.csv") {
  d <- read.csv(file_detail, fileEncoding = "UTF-8-BOM")
  m <- read.csv(file_menu, fileEncoding = "UTF-8-BOM")
  wajib <- c("Tanggal","Waktu","Qty_Item_Terbaca","Total_Transaksi_Rp","Detail_Item_Terbaca")
  stopifnot(all(wajib %in% names(d)))              # validasi struktur
  d$Tanggal <- as.Date(d$Tanggal)
  list(detail = d[order(d$Tanggal, d$Waktu), ], menu = m)
}

# Indikator harian dari transaksi (satu sumber agar konsisten)
buat_indikator <- function(x) {
  d <- x$detail; m <- x$menu
  pasangan <- regmatches(d$Detail_Item_Terbaca,
                         gregexpr("[^:]+:[0-9]+", d$Detail_Item_Terbaca))
  item <- do.call(rbind, lapply(seq_along(pasangan), function(i) {
    p <- trimws(pasangan[[i]])
    data.frame(Tanggal = d$Tanggal[i],
               nama = trimws(sub(":[0-9]+$", "", p)),
               qty  = as.numeric(sub("^.*:", "", p)))
  }))
  kat <- m$Kategori[match(tolower(item$nama), tolower(m$Nama_Item_Kanonik))]
  stopifnot(!anyNA(kat))
  item$kat <- factor(sub("^(\\w+).*", "\\1", kat))  # Frozen, Menu, Minuman, Topping
  K <- as.data.frame.matrix(xtabs(qty ~ Tanggal + kat, item))
  per <- function(v, f) as.numeric(tapply(v, d$Tanggal, f))
  jam <- as.numeric(substr(d$Waktu, 1, 2))
  data.frame(
    Tanggal = sort(unique(d$Tanggal)),
    transaksi = per(d$Total_Transaksi_Rp, length),
    frozen = K$Frozen, topping = K$Topping, menu_utama = K$Menu, minuman = K$Minuman,
    transaksi_malam = per(jam >= 18, function(z) sum(z, na.rm = TRUE)),
    rata_nilai = per(d$Total_Transaksi_Rp, mean),
    median_nilai = per(d$Total_Transaksi_Rp, median),
    qty_per_transaksi = per(d$Qty_Item_Terbaca, mean))
}

# Outlier dibatasi pada pagar 1,5 x IQR (winsorizing); missing diisi median
bersihkan <- function(ind) {
  jumlah <- 0
  for (v in names(ind)[-1]) {
    z <- ind[[v]]; z[is.na(z)] <- median(z, na.rm = TRUE)
    q <- quantile(z, c(.25, .75)); pagar <- q + c(-1.5, 1.5) * diff(q)
    jumlah <- jumlah + sum(z < pagar[1] | z > pagar[2])
    ind[[v]] <- pmin(pmax(z, pagar[1]), pagar[2])
  }
  list(data = ind, n_outlier = jumlah)
}

# 2. ANALISIS FAKTOR -------------------------------------------------------
analisis_faktor <- function(ind, nf = 2) {
  Z <- scale(ind[, -1])                              # standardisasi
  set.seed(123)
  list(Z = Z, kmo = KMO(Z),
       bartlett = cortest.bartlett(cor(Z), n = nrow(Z)),
       eigen = eigen(cor(Z))$values,
       fit = fa(Z, nf, rotate = "oblimin", fm = "ml", scores = "regression"))
}

# 3. DERET WAKTU: kalender lengkap, hari kosong diinterpolasi --------------
buat_deret <- function(tanggal, skor) {
  kal <- seq(min(tanggal), max(tanggal), by = "day")
  y <- ts(skor[match(kal, tanggal)], frequency = 7)
  list(tanggal = kal, hilang = kal[is.na(y)], y = na.interp(y))
}

# 5. PEMODELAN -------------------------------------------------------------
daftar_model <- list(
  SARIMA = function(y, h) forecast(auto.arima(y, stepwise = FALSE,
                                   approximation = FALSE), h = h),
  ETS    = function(y, h) forecast(ets(y), h = h),
  SNaive = function(y, h) snaive(y, h = h))          # pembanding dasar

evaluasi <- function(y, h = 7) {
  latih <- subset(y, end = length(y) - h)
  uji   <- subset(y, start = length(y) - h + 1)
  fc <- lapply(daftar_model, function(f) f(latih, h))
  akurasi <- t(sapply(fc, function(f)
    accuracy(f, uji)[2, c("RMSE","MAE","MAPE","MASE")]))
  diagnostik <- sapply(fc, function(f)
    Box.test(na.omit(residuals(f)), lag = 14, type = "Ljung-Box")$p.value)
  list(fc = fc, uji = uji, akurasi = akurasi, ljung = diagnostik)
}
