# Tugas-Projek-Visualisasi-Data-kelompok-7
# Analisis Disparitas Kota–Desa serta Pengaruh UMP dan Pengeluaran per Kapita terhadap Rasio Gini di Indonesia

Proyek Visualisasi Data **Kelompok 7** yang menganalisis ketimpangan pengeluaran (SDG 10: *Reduced Inequalities*) di 38 provinsi Indonesia menggunakan data BPS dan Kemnaker tahun 2025.

## Anggota Kelompok 7

| Nama | NIM |
| :--- | :--- |
| Putri Sitanggang | K1D025002 |
| Sekar Sandy Setiawan | K1D025004 |
| Tasya Apriani Siregar | K1D025023 |
| Hilya Naura Saflina | K1D025027 |
| Herlina Mesya Indah Sari | K1D025035 |

## Struktur Repositori

```text
Tugas-Projek-Visualisasi-Data-kelompok-7/
├── Data/
│   ├── Dataset Gabungan 2025 (1).xlsx
│   ├── Tabel_Statistika_Deskriptif_2025.csv
│   └── dataset_bersih_2025.csv
├── Kode R/
│   └── project visdat kelompok 7.R
├── Laporan Akhir/
│   └── Laporan Visdat Kelompok 7.pdf
├── PPT/
│   └── Kelompok 7_Analisis Disparitas Ketimpangan Ekonomi Antarprovinsi di Indonesia Tahun 2025.pdf
├── Poster Infografis/
│   └── Poster Infografis Kelompok 7.pdf
├── Visualisasi/
│   ├── Disparitas rasio gini kota vs desa.jpeg
│   ├── Perbandingan UMP dan Rata-rata Pengeluaran per Kapita.jpeg
│   └── Peta Kuadran.jpeg
└── README.md
```

## Petunjuk Menjalankan Kode R

1. **Unduh repositori** melalui **Code → Download ZIP** atau jalankan perintah berikut di terminal:

   ```bash
   git clone [https://github.com/sekarsandy/Tugas-Projek-Visualisasi-Data-kelompok-7.git](https://github.com/sekarsandy/Tugas-Projek-Visualisasi-Data-kelompok-7.git)
   ```

2. **Pasang paket R** di *Console* RStudio:

   ```r
   install.packages(c("readxl", "dplyr", "tidyr", "ggplot2", "ggrepel", "car", "lmtest", "sandwich"))
   ```

3. **Atur *working directory*** ke folder utama repositori (`Session → Set Working Directory → Choose Directory...`), lalu pilih folder `Tugas-Projek-Visualisasi-Data-kelompok-7`.

4. **Pastikan *path* impor data** di dalam skrip R mengarah ke `Data/Dataset Gabungan 2025 (1).xlsx`, lalu jalankan:

   ```r
   source("Kode R/project visdat kelompok 7.R")
   ```
