## =====================================================================
## Simulasi sendiri dengan data buatan untuk pkforest 0.1.0
## (deteksi peserta yang sudah tahu soal sebelum tes / item preknowledge)
##
## Isi:
##   Bagian 0. Instal dan muat paket
##   Bagian 1. Atur kondisi simulasi (ubah di sini)
##   Bagian 2. Bangkitkan data buatan: jawaban 0/1 dan waktu respons
##   Bagian 3. Simpan data ke CSV, lalu baca lagi seperti data asli
##   Bagian 4. Jalankan pkforest
##   Bagian 5. Bandingkan hasil dengan kunci (siapa yang curang, soal mana bocor)
##   Bagian 6. Bandingkan tiga metode
##   Bagian 7. Replikasi banyak data sekaligus (opsional, lebih lama)
##
## Semua file hasil ditulis ke folder kerja (lihat getwd()).
## =====================================================================

## ---------------------------------------------------------------------
## Bagian 0. Instal dan muat paket
## ---------------------------------------------------------------------
## Sekali saja: paket ranger dari CRAN, lalu pkforest dari file tarball.
## Browser kadang mengganti akhiran .tar.gz menjadi .tar.bin saat diunduh;
## sintaks ini mencari keduanya di folder Downloads. Ganti folder bila perlu.
if (!requireNamespace("ranger", quietly = TRUE)) install.packages("ranger")
if (!requireNamespace("pkforest", quietly = TRUE)) {
  calon <- path.expand(c("~/Downloads/pkforest_0.1.0.tar.gz",
                         "~/Downloads/pkforest_0.1.0.tar.bin"))
  calon <- calon[file.exists(calon)]
  if (!length(calon)) stop("File pkforest_0.1.0 tidak ditemukan di Downloads.")
  install.packages(calon[1], repos = NULL, type = "source")
}
library(pkforest)

## ---------------------------------------------------------------------
## Bagian 1. Atur kondisi simulasi (ubah angka di sini)
## ---------------------------------------------------------------------
seed        <- 2026   # agar hasil bisa diulang persis
n_peserta   <- 1000   # jumlah peserta
n_soal      <- 40     # jumlah soal
soal_bocor  <- c(3, 8, 12, 17, 21, 26, 30, 35, 38, 40)  # nomor soal yang bocor
prop_curang <- 0.10   # proporsi peserta yang sudah tahu soal bocor
p_benar     <- 0.90   # peluang peserta curang menjawab benar soal bocor
pengurang_waktu <- 0.7  # log waktu soal bocor dikurangi sebesar ini
                        # (0.7 berarti waktu kira-kira setengahnya)
tebakan     <- 0      # 0 = model 2PL; misal 0.2 = ada tebakan (3PL),
                      # untuk mengecek ketahanan saat model tidak pas
korelasi_kemampuan_kecepatan <- 0.3

## ---------------------------------------------------------------------
## Bagian 2. Bangkitkan data buatan
## ---------------------------------------------------------------------
## Jawaban: model logistik 2 parameter (2PL), ditambah tebakan bila diisi.
## Waktu respons: model lognormal van der Linden (2006):
##   log(waktu) = beta_soal - tau_peserta + galat / alpha_soal
set.seed(seed)
nama_soal <- sprintf("PG_%d", seq_len(n_soal))

## Parameter soal
a     <- exp(rnorm(n_soal, 0, 0.25))   # daya beda
b     <- rnorm(n_soal, 0, 1)           # tingkat kesukaran
beta  <- rnorm(n_soal, 4, 0.3)         # intensitas waktu (exp(4) ~ 55 detik)
alpha <- runif(n_soal, 1.5, 2.5)       # ketelitian waktu

## Parameter peserta: kemampuan (theta) dan kecepatan (tau) berkorelasi
z1 <- rnorm(n_peserta); z2 <- rnorm(n_peserta)
theta <- z1
tau   <- 0.3 * (korelasi_kemampuan_kecepatan * z1 +
                sqrt(1 - korelasi_kemampuan_kecepatan^2) * z2)

## Siapa yang curang
curang <- rep(FALSE, n_peserta)
curang[sample.int(n_peserta, round(prop_curang * n_peserta))] <- TRUE

## Peluang benar
P <- tebakan + (1 - tebakan) *
  plogis(sweep(outer(theta, b, "-"), 2, a, "*"))
## Peserta curang pada soal bocor: peluang benar minimal p_benar
P[curang, soal_bocor] <- pmax(P[curang, soal_bocor], p_benar)
jawaban <- matrix(rbinom(length(P), 1, P), n_peserta, n_soal)

## Log waktu respons
log_waktu <- outer(-tau, beta, "+") +
  sweep(matrix(rnorm(n_peserta * n_soal), n_peserta, n_soal), 2, alpha, "/")
## Peserta curang lebih cepat pada soal bocor
log_waktu[curang, soal_bocor] <- log_waktu[curang, soal_bocor] - pengurang_waktu
waktu <- round(exp(log_waktu), 1)   # detik

colnames(jawaban) <- colnames(waktu) <- nama_soal

## Ringkasan cepat: soal bocor harus lebih mudah dan lebih cepat bagi yang curang
cat("Rata-rata benar soal bocor   - curang:", round(mean(jawaban[curang, soal_bocor]), 2),
    "| jujur:", round(mean(jawaban[!curang, soal_bocor]), 2), "\n")
cat("Median waktu soal bocor (dtk) - curang:", median(waktu[curang, soal_bocor]),
    "| jujur:", median(waktu[!curang, soal_bocor]), "\n")

## ---------------------------------------------------------------------
## Bagian 3. Simpan ke CSV, lalu baca lagi (meniru alur data asli)
## ---------------------------------------------------------------------
id <- sprintf("P%04d", seq_len(n_peserta))
write.csv(data.frame(id = id, jawaban), "sim_jawaban.csv", row.names = FALSE)
write.csv(data.frame(id = id, waktu),   "sim_waktu.csv",   row.names = FALSE)
write.csv(data.frame(id = id, curang = curang, theta = theta, tau = tau),
          "sim_kunci_peserta.csv", row.names = FALSE)
write.csv(data.frame(soal = nama_soal, bocor = seq_len(n_soal) %in% soal_bocor,
                     a = a, b = b, beta = beta, alpha = alpha),
          "sim_kunci_soal.csv", row.names = FALSE)

## Baca lagi. Untuk data asli, cukup ganti nama file di sini.
## Syarat: baris = peserta, kolom = soal, urutan soal sama di kedua file,
## jawaban 0/1, waktu dalam detik (> 0). Sel kosong (NA) boleh.
dj <- read.csv("sim_jawaban.csv")
dw <- read.csv("sim_waktu.csv")
X  <- as.matrix(dj[, -1]); rownames(X) <- dj$id
RT <- as.matrix(dw[, -1]); rownames(RT) <- dw$id
stopifnot(identical(colnames(X), colnames(RT)), identical(dj$id, dw$id))

## ---------------------------------------------------------------------
## Bagian 4. Jalankan pkforest (metode bawaan: self-training)
## ---------------------------------------------------------------------
## Tidak perlu memberi tahu soal mana yang bocor.
## n_null = jumlah data tanpa bocoran yang disimulasikan untuk ambang;
## alpha = batas p setelah koreksi Benjamini-Hochberg.
waktu_mulai <- Sys.time()
fit <- pkforest(X, RT, method = "self-training", n_null = 10, alpha = 0.05,
                adjust = "BH", purify = TRUE, seed = seed)
print(Sys.time() - waktu_mulai)
print(fit)
summary(fit)

## Grafik: kiri sebaran skor teramati vs skor nol, kanan peringkat soal
png("sim_plot.png", width = 1000, height = 500)
plot(fit)
dev.off()

## Laporan Markdown lengkap dengan rujukan, halaman, dan kutipan asli
pk_report(fit, "sim_laporan.md")

## Tabel per peserta dan per soal
write.csv(fit$table, "sim_hasil_peserta.csv", row.names = FALSE)
write.csv(fit$items, "sim_hasil_soal.csv",    row.names = FALSE)

## ---------------------------------------------------------------------
## Bagian 5. Bandingkan dengan kunci
## ---------------------------------------------------------------------
kunci <- read.csv("sim_kunci_peserta.csv")
flag  <- fit$table$flag
benar <- kunci$curang

tabel <- table(Ditandai = flag, Curang = benar)
print(tabel)

TP <- sum(flag & benar);  FP <- sum(flag & !benar)
FN <- sum(!flag & benar); TN <- sum(!flag & !benar)
evaluasi <- data.frame(
  ukuran = c("Sensitivitas (curang yang tertangkap)",
             "Spesifisitas (jujur yang tidak ditandai)",
             "Proporsi tanda yang salah (FDR)",
             "Peserta jujur dengan p < .05 tanpa koreksi",
             "AUC skor"),
  nilai = c(TP / (TP + FN),
            TN / (TN + FP),
            ifelse(TP + FP > 0, FP / (TP + FP), 0),
            mean(fit$table$p[!benar] < 0.05),
            {r <- rank(fit$table$score)
             (sum(r[benar]) - sum(benar) * (sum(benar) + 1) / 2) /
               (sum(benar) * sum(!benar))}))
evaluasi$nilai <- round(evaluasi$nilai, 3)
print(evaluasi, row.names = FALSE)

## Soal: berapa soal bocor yang masuk peringkat teratas (sebanyak jumlah soal bocor)?
k <- length(soal_bocor)
teratas <- head(fit$items$item, k)
cat("Soal teratas  :", teratas, "\n")
cat("Soal bocor    :", nama_soal[soal_bocor], "\n")
cat("Soal bocor yang tertangkap di", k, "teratas:",
    sum(teratas %in% nama_soal[soal_bocor]), "dari", k, "\n")
write.csv(evaluasi, "sim_evaluasi.csv", row.names = FALSE)

## ---------------------------------------------------------------------
## Bagian 6. Bandingkan tiga metode pada data yang sama
## ---------------------------------------------------------------------
## "isolation" = isolation forest saja (cara Smith dkk., 2027)
## "supervised" = random forest dengan label sintetis; butuh daftar soal
##                yang dicurigai (di sini diberi daftar yang benar)
fit_iso <- pkforest(X, RT, method = "isolation", seed = seed, verbose = FALSE)
fit_sup <- pkforest(X, RT, method = "supervised", ci = nama_soal[soal_bocor],
                    seed = seed, verbose = FALSE)
ringkas <- function(f, nama) {
  fl <- f$table$flag
  data.frame(metode = nama, ditandai = sum(fl), benar_curang = sum(fl & benar),
             salah_tanda = sum(fl & !benar),
             sensitivitas = round(sum(fl & benar) / sum(benar), 3))
}
banding <- rbind(ringkas(fit, "self-training"), ringkas(fit_iso, "isolation"),
                 ringkas(fit_sup, "supervised (daftar soal benar)"))
print(banding, row.names = FALSE)
write.csv(banding, "sim_banding_metode.csv", row.names = FALSE)

## ---------------------------------------------------------------------
## Bagian 7. Replikasi banyak data (opsional)
## ---------------------------------------------------------------------
## Mengulang simulasi pada beberapa kondisi untuk melihat rata-rata
## sensitivitas dan salah tanda. Fungsi sim_pk() di paket membangkitkan
## data dengan model yang sama seperti Bagian 2 (soal bocor = seperempat
## soal pertama).
## Setiap data butuh sekitar 2-4 detik; 5 kondisi x 20 replikasi ~ 5 menit.
jalankan_replikasi <- TRUE
n_replikasi <- 20
inti <- 1   # di Mac/Linux boleh diisi lebih dari 1, mis. parallel::detectCores() - 1

if (jalankan_replikasi) {
  kondisi <- data.frame(
    n     = c(1000, 1000, 500, 1000, 1000),
    soal  = c(40,   40,   40,  20,   40),
    prop  = c(0,    0.10, 0.10, 0.10, 0.10),
    guess = c(0,    0,    0,   0,    0.2))
  pekerjaan <- expand.grid(k = seq_len(nrow(kondisi)), r = seq_len(n_replikasi))
  satu <- function(i) {
    kk <- kondisi[pekerjaan$k[i], ]; s <- 10000 * pekerjaan$k[i] + pekerjaan$r[i]
    d <- sim_pk(n = kk$n, n_items = kk$soal, prop_ewp = kk$prop,
                guess = kk$guess, seed = s)
    f <- pkforest(d$responses, d$rt, seed = s, verbose = FALSE)
    fl <- f$table$flag; y <- d$ewp
    data.frame(kondisi = pekerjaan$k[i], replikasi = pekerjaan$r[i],
               n = kk$n, soal = kk$soal, prop = kk$prop, guess = kk$guess,
               ditandai = sum(fl), TP = sum(fl & y), FP = sum(fl & !y),
               ada_salah_tanda = sum(fl & !y) > 0,
               sensitivitas = if (any(y)) sum(fl & y) / sum(y) else NA,
               FDR = if (any(fl)) sum(fl & !y) / sum(fl) else 0,
               jujur_p05 = mean(f$table$p[!y] < 0.05))
  }
  hasil <- if (inti > 1) {
    do.call(rbind, parallel::mclapply(seq_len(nrow(pekerjaan)), satu,
                                      mc.cores = inti))
  } else {
    do.call(rbind, lapply(seq_len(nrow(pekerjaan)), function(i) {
      if (i %% 10 == 0) cat("data ke-", i, "dari", nrow(pekerjaan), "\n")
      satu(i)
    }))
  }
  write.csv(hasil, "sim_replikasi_mentah.csv", row.names = FALSE)
  rekap <- aggregate(cbind(ditandai, FP, ada_salah_tanda, sensitivitas, FDR,
                           jujur_p05) ~ n + soal + prop + guess,
                     data = transform(hasil, sensitivitas =
                                        ifelse(is.na(sensitivitas), 0, sensitivitas)),
                     FUN = mean)
  rekap$sensitivitas[rekap$prop == 0] <- NA   # tidak ada yang curang
  print(rekap, digits = 3, row.names = FALSE)
  write.csv(rekap, "sim_replikasi_rekap.csv", row.names = FALSE)
}
