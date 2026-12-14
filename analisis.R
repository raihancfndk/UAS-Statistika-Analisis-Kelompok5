# Jalankan per baris dengan Cmd + Enter. Angka muncul di Console, grafik di tab Plots.
source("fungsi.R")

# 1. Import dan preprocessing
x <- baca_data()
str(x$detail)
ind_awal <- buat_indikator(x)
colSums(is.na(ind_awal))                    # cek missing value
b <- bersihkan(ind_awal)                    # tangani outlier
ind <- b$data
b$n_outlier
head(ind)
summary(ind)

# 2. Analisis Faktor
af <- analisis_faktor(ind)
round(af$kmo$MSA, 3)                        # KMO
round(af$kmo$MSAi, 3)                       # MSA tiap variabel
af$bartlett$p.value                         # Bartlett
round(af$eigen, 3)                          # eigenvalue
plot(af$eigen, type = "b", main = "Scree Plot", ylab = "Eigenvalue")
abline(h = 1, lty = 2)
set.seed(123)
pa <- fa.parallel(af$Z, fa = "fa")          # parallel analysis
print(af$fit$loadings, cutoff = 0)          # factor loading
round(af$fit$communality, 3)                # communality

# Faktor 1 = faktor yang memuat jumlah transaksi
L <- unclass(af$fit$loadings)
i <- which.max(abs(L["transaksi", ]))
skor <- af$fit$scores[, c(i, setdiff(1:2, i))]
colnames(skor) <- c("Volume_Penjualan", "Nilai_Belanja")

# 3. Deret waktu factor scores
head(data.frame(Tanggal = ind$Tanggal, round(skor, 3)), 10)
s1 <- buat_deret(ind$Tanggal, skor[, 1])
s2 <- buat_deret(ind$Tanggal, skor[, 2])
y1 <- s1$y
y2 <- s2$y
s1$hilang                                   # tanggal yang diinterpolasi

# 4. Analisis Time Series - Faktor 1
plot(s1$tanggal, as.numeric(y1), type = "l", main = "Volume Penjualan",
     xlab = "Tanggal", ylab = "Skor")
plot(decompose(y1))
round(decompose(y1)$figure, 3)              # efek musiman
s1$tanggal[1:7]                             # urutan tanggal efek musiman
tren1 <- lm(as.numeric(y1) ~ seq_along(y1))
summary(tren1)$coefficients
adf.test(y1)
Acf(y1)
Pacf(y1)

# Analisis Time Series - Faktor 2
plot(s2$tanggal, as.numeric(y2), type = "l", main = "Nilai Belanja",
     xlab = "Tanggal", ylab = "Skor")
plot(decompose(y2))
round(decompose(y2)$figure, 3)
tren2 <- lm(as.numeric(y2) ~ seq_along(y2))
summary(tren2)$coefficients
adf.test(y2)
Acf(y2)
Pacf(y2)

# 5. Pemodelan dan evaluasi (data uji 7 hari terakhir)
ev1 <- evaluasi(y1)
ev1$fc$SARIMA$method
ev1$fc$ETS$method
round(ev1$akurasi, 3)
round(ev1$ljung, 3)                         # diagnostik residual

ev2 <- evaluasi(y2)
ev2$fc$SARIMA$method
ev2$fc$ETS$method
round(ev2$akurasi, 3)
round(ev2$ljung, 3)

checkresiduals(ev1$fc$ETS)
checkresiduals(ev2$fc$ETS)

# Ramalan 7 hari ke depan (ETS, RMSE terkecil), dilatih dengan seluruh data
f1 <- forecast(ets(y1), h = 7)
f2 <- forecast(ets(y2), h = 7)
f1
f2
plot(f1, main = "Ramalan Volume Penjualan")
plot(f2, main = "Ramalan Nilai Belanja")

# Tanggal ramalan
max(s1$tanggal) + 1:7
