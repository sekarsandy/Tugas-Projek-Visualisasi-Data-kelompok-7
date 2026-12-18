# 0. PERSIAPAN PACKAGE
pkgs <- c("readxl", "dplyr", "tidyr", "ggplot2", "ggrepel",
          "car", "lmtest", "sandwich")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
invisible(lapply(pkgs, library, character.only = TRUE))


# 1. IMPOR DATA
dat <- read_excel("C:/Users/user/Downloads/Dataset Gabungan 2025.xlsx")

str(dat)
dim(dat)
head(dat)


# 2. VALIDASI DATA
cat("\nMISSING VALUE:\n")
print(colSums(is.na(dat)))

cat("\nProvinsi dengan data tidak lengkap:\n")
print(dat$provinsi[!complete.cases(dat)])

cat("\nDuplikasi nama provinsi:\n")
print(sum(duplicated(dat$provinsi)))

cat("\nDuplikasi seluruh baris:\n")
print(sum(duplicated(dat)))

cat("\nPemeriksaan spasi nama provinsi:\n")
print(all(dat$provinsi == trimws(dat$provinsi)))

# Validasi rentang Gini
gini_cols <- grep("^gini", names(dat), value = TRUE)

print(all(unlist(dat[gini_cols]) > 0 &
            unlist(dat[gini_cols]) < 1, na.rm = TRUE))

# Validasi nilai positif
print(all(unlist(dat[c("peng_makanan",
                       "peng_bukan_makanan",
                       "peng_total",
                       "ump_2025")]) > 0,
          na.rm = TRUE))

# Validasi komponen pengeluaran
cat("\nSelisih maksimum komponen pengeluaran:\n")
print(max(abs(dat$peng_makanan +
                dat$peng_bukan_makanan -
                dat$peng_total), na.rm = TRUE))

# 3. PEMERIKSAAN OUTLIER (IQR 1.5)
cek_outlier <- function(x, nama) {
  
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  
  lo <- q[1] - 1.5 * iqr
  hi <- q[2] + 1.5 * iqr
  
  idx <- which(!is.na(x) & (x < lo | x > hi))
  
  cat(nama, "-> batas:", round(lo, 3), "-",
      round(hi, 3), "| outlier:",
      if (length(idx)) {
        paste(dat$provinsi[idx], collapse = ", ")
      } else {
        "tidak ada"
      }, "\n")
}

cek_outlier(dat$gini_kota_mar, "Gini kota (Mar)")
cek_outlier(dat$gini_desa_mar, "Gini desa (Mar)")
cek_outlier(dat$gini_total_mar, "Gini total (Mar)")
cek_outlier(dat$peng_total, "Pengeluaran total")
cek_outlier(dat$ump_2025, "UMP 2025")


# 4. PEMBENTUKAN VARIABEL TURUNAN
dat <- dat %>%
  mutate(
    gap_mar = gini_kota_mar - gini_desa_mar,
    log_peng = log(peng_total),
    log_ump = log(ump_2025),
    ump_juta = ump_2025 / 1e6,
    peng_juta = peng_total / 1e6,
    rasio_peng_ump = peng_total / ump_2025 * 100,
    share_makanan = peng_makanan / peng_total * 100
  )

# Data khusus uji kota dan desa
d1 <- dat %>%
  filter(!is.na(gini_kota_mar),
         !is.na(gini_desa_mar))

cat("\nJumlah provinsi untuk uji beda:", nrow(d1), "\n")

# Menyimpan data hasil persiapan
write.csv(dat, "dataset_bersih_2025.csv", row.names = FALSE)


# 5. STATISTIKA DESKRIPTIF
data_ringkas <- dat %>%
  select(gini_kota_mar, gini_desa_mar, gini_total_mar,
         gap_mar, ump_2025, peng_total,
         rasio_peng_ump, share_makanan)

tabel_deskriptif <- data.frame(
  Variabel = names(data_ringkas),
  N = sapply(data_ringkas, function(x) sum(!is.na(x))),
  Mean = sapply(data_ringkas, mean, na.rm = TRUE),
  SD = sapply(data_ringkas, sd, na.rm = TRUE),
  Median = sapply(data_ringkas, median, na.rm = TRUE),
  IQR = sapply(data_ringkas, IQR, na.rm = TRUE),
  Min = sapply(data_ringkas, min, na.rm = TRUE),
  Max = sapply(data_ringkas, max, na.rm = TRUE),
  row.names = NULL
)

print(tabel_deskriptif)

write.csv(tabel_deskriptif,
          "Tabel_Statistika_Deskriptif_2025.csv",
          row.names = FALSE)

# Lima provinsi dengan Gini tertinggi
dat %>%
  arrange(desc(gini_total_mar)) %>%
  select(provinsi, gini_total_mar) %>%
  head(5)

# Lima provinsi dengan Gini terendah
dat %>%
  arrange(gini_total_mar) %>%
  select(provinsi, gini_total_mar) %>%
  head(5)


# 6. VISUALISASI DATA
tema_grafik <- theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12.5),
    plot.subtitle = element_text(size = 9.5, color = "grey30"),
    plot.caption = element_text(size = 8, color = "grey45", hjust = 0),
    panel.grid.minor = element_blank(),
    legend.position = "top"
  )


# GRAFIK 1: DUMBBELL GINI KOTA VS DESA
# Menghitung jumlah provinsi berdasarkan arah kesenjangan
n_kota_tinggi <- sum(d1$gap_mar > 0)
n_desa_tinggi <- sum(d1$gap_mar < 0)
n_sama <- sum(d1$gap_mar == 0)

df_vis1 <- d1 %>%
  mutate(
    arah_gap = ifelse(
      gap_mar >= 0,
      paste0("Kota > Desa (", n_kota_tinggi, " Provinsi)"),
      paste0("Desa > Kota (", n_desa_tinggi, " Provinsi)")
    ),
    provinsi = reorder(provinsi, gap_mar)
  )

prov_desa <- as.character(
  df_vis1$provinsi[df_vis1$gap_mar < 0]
)

sub1 <- sprintf(
  "Gini kota lebih tinggi di %d provinsi; Gini desa lebih tinggi di %d provinsi",
  n_kota_tinggi, n_desa_tinggi
)

warna_arah <- setNames(
  c("#F4A261", "#457B9D"),
  c(
    paste0("Kota > Desa (", n_kota_tinggi, " Provinsi)"),
    paste0("Desa > Kota (", n_desa_tinggi, " Provinsi)")
  )
)

vis1 <- ggplot(df_vis1, aes(y = provinsi)) +
  geom_segment(
    aes(x = gini_desa_mar, xend = gini_kota_mar,
        color = arah_gap),
    linewidth = 1.1
  ) +
  geom_point(
    aes(x = gini_kota_mar, shape = "Perkotaan"),
    color = "#D95F02", size = 2.7
  ) +
  geom_point(
    aes(x = gini_desa_mar, shape = "Perdesaan"),
    color = "#1B9E77", size = 2.7
  ) +
  scale_color_manual(values = warna_arah) +
  scale_shape_manual(
    values = c("Perkotaan" = 16, "Perdesaan" = 17)
  ) +
  xlim(0.15, 0.55) +
  labs(
    title = "Disparitas Rasio Gini Perkotaan vs. Perdesaan di 37 Provinsi (Maret 2025)",
    subtitle = sub1,
    x = "Rasio Gini (Indeks 0 - 1)",
    y = "Provinsi",
    color = "Arah Kesenjangan:",
    shape = "Wilayah:",
    caption = "Sumber: BPS (Susenas Maret 2025). DKI Jakarta dikecualikan karena tidak memiliki wilayah desa."
  ) +
  tema_grafik

print(vis1)

ggsave("Vis1_Dumbbell_Gini_Kota_Desa.png",
       vis1, width = 9.5, height = 8.5, dpi = 300)


# GRAFIK 2: PERBANDINGAN UMP VS PENGELUARAN PER KAPITA
top2 <- dat %>%
  arrange(desc(rasio_peng_ump)) %>%
  slice(1:2)

sub2 <- sprintf(
  "Rasio pengeluaran terhadap UMP tertinggi: %s (%.0f%%) dan %s (%.0f%%)",
  top2$provinsi[1], top2$rasio_peng_ump[1],
  top2$provinsi[2], top2$rasio_peng_ump[2]
)

df_vis2 <- dat %>%
  select(provinsi, ump_juta, peng_juta) %>%
  mutate(provinsi = reorder(provinsi, ump_juta)) %>%
  pivot_longer(
    cols = c(ump_juta, peng_juta),
    names_to = "indikator",
    values_to = "nilai"
  ) %>%
  mutate(
    indikator = ifelse(
      indikator == "ump_juta",
      "Upah Minimum Provinsi (UMP)",
      "Rata-rata Pengeluaran per Kapita"
    )
  )

vis2 <- ggplot(
  df_vis2,
  aes(x = nilai, y = provinsi, fill = indikator)
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.7
  ) +
  scale_fill_manual(
    values = c(
      "Upah Minimum Provinsi (UMP)" = "#1D3557",
      "Rata-rata Pengeluaran per Kapita" = "#E76F51"
    )
  ) +
  labs(
    title = "Perbandingan UMP dan Rata-rata Pengeluaran per Kapita Sebulan (2025)",
    subtitle = sub2,
    x = "Nilai per Bulan (Juta Rupiah)",
    y = "Provinsi",
    fill = "Indikator:",
    caption = paste0(
      "Sumber: BPS (Susenas 2025) & Kemnaker RI (Permenaker No. 16 Tahun 2024). ",
      "Catatan: UMP adalah upah per pekerja, pengeluaran adalah per kapita; ",
      "keduanya hanya pembanding kasar."
    )
  ) +
  tema_grafik

print(vis2)

ggsave("Vis2_Bar_UMP_vs_Pengeluaran.png",
       vis2, width = 9.5, height = 8.5, dpi = 300)


# GRAFIK 3: SCATTERPLOT KUADRAN
rata_peng <- mean(dat$peng_juta, na.rm = TRUE)
rata_gini <- mean(dat$gini_total_mar, na.rm = TRUE)

prov_label <- c(
  "DKI Jakarta", "DI Yogyakarta", "Jawa Barat",
  "Kepulauan Riau", "Papua Selatan", "Papua",
  "Kepulauan Bangka Belitung", "Nusa Tenggara Timur"
)

vis3 <- ggplot(
  dat,
  aes(x = peng_juta, y = gini_total_mar)
) +
  geom_vline(
    xintercept = rata_peng,
    linetype = "dashed", color = "grey50"
  ) +
  geom_hline(
    yintercept = rata_gini,
    linetype = "dashed", color = "grey50"
  ) +
  geom_smooth(
    method = "lm", formula = y ~ x, se = TRUE,
    color = "#1D3557", fill = "#A8DADC", alpha = 0.25
  ) +
  geom_point(
    aes(size = ump_juta, color = ump_juta),
    alpha = 0.85
  ) +
  geom_text_repel(
    data = dat %>% filter(provinsi %in% prov_label),
    aes(label = provinsi),
    size = 3, fontface = "bold",
    box.padding = 0.5,
    point.padding = 0.4,
    min.segment.length = 0,
    segment.color = "grey40",
    seed = 42
  ) +
  scale_color_gradient(
    low = "#F4A261",
    high = "#6A040F",
    name = "UMP 2025 (Juta Rp):"
  ) +
  scale_size_continuous(
    range = c(2.5, 7.5),
    name = "UMP 2025 (Juta Rp):"
  ) +
  annotate(
    "text", x = 2.65, y = 0.475,
    label = "Kuadran I:\nPengeluaran Tinggi,\nKetimpangan Tinggi",
    size = 2.8, fontface = "italic", color = "grey25"
  ) +
  annotate(
    "text", x = 1.15, y = 0.475,
    label = "Kuadran II:\nPengeluaran Rendah,\nKetimpangan Tinggi",
    size = 2.8, fontface = "italic", color = "grey25"
  ) +
  annotate(
    "text", x = 1.15, y = 0.205,
    label = "Kuadran III:\nPengeluaran Rendah,\nKetimpangan Rendah",
    size = 2.8, fontface = "italic", color = "grey25"
  ) +
  annotate(
    "text", x = 2.65, y = 0.205,
    label = "Kuadran IV:\nPengeluaran Tinggi,\nKetimpangan Rendah",
    size = 2.8, fontface = "italic", color = "grey25"
  ) +
  labs(
    title = "Peta Kuadran: Pengeluaran per Kapita, UMP, dan Rasio Gini (Maret 2025)",
    subtitle = "Setiap titik mewakili satu provinsi. Garis putus-putus menunjukkan nilai rata-rata.",
    x = "Rata-rata Pengeluaran per Kapita Sebulan (Juta Rupiah)",
    y = "Rasio Gini Total (Indeks 0 - 1)",
    caption = paste0(
      "Sumber: Diolah dari BPS & Kemnaker RI (2025). ",
      "Garis biru menunjukkan tren linear sebagai ilustrasi."
    )
  ) +
  tema_grafik

print(vis3)

ggsave("Vis3_Scatter_Kuadran_SDGS10.png",
       vis3, width = 9.5, height = 6.5, dpi = 300)


# 7. ANALISIS STATISTIK
# ANALISIS 1: UJI BEDA BERPASANGAN GINI KOTA VS DESA
selisih <- d1$gini_kota_mar - d1$gini_desa_mar

# Uji normalitas selisih
sw1 <- shapiro.test(selisih)

cat("\nShapiro-Wilk (normalitas selisih): W =",
    round(sw1$statistic, 4),
    ", p =", round(sw1$p.value, 4), "\n")

# Pemilihan uji berdasarkan normalitas selisih
if (sw1$p.value > 0.05) {
  
  uji1 <- t.test(
    d1$gini_kota_mar,
    d1$gini_desa_mar,
    paired = TRUE
  )
  
  cat("Normalitas terpenuhi -> Paired t-test\n")
  
} else {
  
  uji1 <- wilcox.test(
    d1$gini_kota_mar,
    d1$gini_desa_mar,
    paired = TRUE,
    exact = FALSE
  )
  
  cat("Normalitas tidak terpenuhi -> Wilcoxon signed-rank test\n")
}

print(uji1)

n <- nrow(d1)
# Rank-biserial correlation (ukuran efek untuk Wilcoxon berpasangan)
r_rb <- unname(2 * uji1$statistic / (n * (n + 1) / 2) - 1)

# Ringkasan hasil uji beda
cat("Rata-rata Gini kota:",
    round(mean(d1$gini_kota_mar), 4),"\n")
cat("\nRata-rata Gini desa:",
    round(mean(d1$gini_desa_mar), 4),"\n")
cat("\nRata-rata selisih:",
    round(mean(selisih), 4),"\n")
cat("\nRank-biserial r:", round(r_rb, 3), "\n")
cat("Provinsi Gini kota > desa:",
    sum(selisih > 0), "dari", length(selisih), "\n")
cat("Provinsi Gini desa > kota:",
    sum(selisih < 0), "dari", length(selisih), "\n")

# ANALISIS 2: KORELASI ANTARVARIABEL
vars <- c("gini_total_mar", "peng_juta", "ump_juta", "share_makanan")
# Mengambil data lengkap untuk korelasi
data_kor <- dat %>%
  select(all_of(vars)) %>%
  filter(complete.cases(.))

# Uji normalitas setiap variabel
norm_tab <- sapply(
  data_kor,
  function(x) shapiro.test(x)$p.value
)

cat("\nP-value Shapiro-Wilk tiap variabel:\n")
print(round(norm_tab, 4))

# Menentukan metode korelasi
metode_kor <- ifelse(
  all(norm_tab > 0.05),
  "pearson",
  "spearman"
)

cat("\nMetode korelasi yang dipakai:",
    metode_kor, "\n")

# Matriks korelasi
cor_mat <- cor(
  data_kor,
  method = metode_kor
)

cat("\nMatriks korelasi:\n")
print(round(cor_mat, 3))

# Uji korelasi Gini Total Maret dengan variabel lainnya
hasil_kor <- do.call(
  rbind,
  lapply(vars[-1], function(v) {
    
    ct <- cor.test(
      data_kor$gini_total_mar,
      data_kor[[v]],
      method = metode_kor,
      exact = FALSE
    )
    
    data.frame(
      Variabel = v,
      Koefisien = unname(ct$estimate),
      P_value = ct$p.value,
      Signifikan = ifelse(
        ct$p.value < 0.05,
        "Ya",
        "Tidak"
      )
    )
  })
)

cat("\nKorelasi Gini Total Maret dengan variabel lain:\n")

print(
  hasil_kor,
  digits = 4,
  row.names = FALSE
)


# ANALISIS 3: REGRESI LINEAR BERGANDA
# Mengambil observasi lengkap untuk model regresi
data_model <- dat %>%
  filter(
    complete.cases(
      gini_total_mar,
      log_peng,
      ump_juta
    )
  )

# Membentuk model
model <- lm(
  gini_total_mar ~ log_peng + ump_juta,
  data = data_model
)

# Hasil regresi
print(summary(model))

# Selang kepercayaan 95%
cat("\nSelang kepercayaan 95% koefisien:\n")
print(round(confint(model), 4))

# Persamaan regresi
cat("\nPersamaan regresi:\n")
print(coef(model))


# 8. UJI ASUMSI REGRESI
# (a) Normalitas residual
sw_res <- shapiro.test(residuals(model))

cat("\n(a) Normalitas residual: W =",
    round(sw_res$statistic, 4),
    ", p =", round(sw_res$p.value, 4),
    ifelse(
      sw_res$p.value > 0.05,
      "-> terpenuhi",
      "-> tidak terpenuhi"
    ), "\n")


# (b) Homoskedastisitas
bp <- bptest(model)

cat("(b) Breusch-Pagan: BP =",
    round(bp$statistic, 4),
    ", p =", round(bp$p.value, 4),
    ifelse(
      bp$p.value > 0.05,
      "-> tidak terdapat indikasi heteroskedastisitas",
      "-> terdapat indikasi heteroskedastisitas"
    ), "\n")


# (c) Multikolinearitas
vif_val <- vif(model)

cat("(c) VIF:\n")
print(round(vif_val, 3))

cat(
  ifelse(
    all(vif_val < 10),
    "VIF < 10 -> tidak ada multikolinearitas serius\n",
    "VIF >= 10 -> terdapat indikasi multikolinearitas serius\n"
  )
)


# (d) Observasi berpengaruh (Cook's Distance)
cooks <- cooks.distance(model)

batas <- 4 / nobs(model)

cat("\n(d) Provinsi berpengaruh (Cook's D >",
    round(batas, 3), "):\n")

print(
  data_model$provinsi[cooks > batas]
)


# Robust SE jika terdapat heteroskedastisitas
if (bp$p.value <= 0.05) {
  
  cat("\nHeteroskedastisitas terdeteksi -> robust SE (HC3):\n")
  
  print(
    coeftest(
      model,
      vcov = vcovHC(model, type = "HC3")
    )
  )
}


# 9. RINGKASAN MODEL
fs <- summary(model)$fstatistic

cat("\nR-squared:",
    round(summary(model)$r.squared, 4))

cat("\nAdjusted R-squared:",
    round(summary(model)$adj.r.squared, 4))

cat("\nF-test p-value:",
    signif(
      pf(fs[1], fs[2], fs[3], lower.tail = FALSE),
      3
    ), "\n")


# 10. DIAGNOSTIC PLOT REGRESI
par(mfrow = c(2, 2))
plot(model)
par(mfrow = c(1, 1))