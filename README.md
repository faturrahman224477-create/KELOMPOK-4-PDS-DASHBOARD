# KELOMPOK 4 PDS DASHBOARD

**The Silver Coast — Dashboard Analisis Ekonometrika & Bioclimatic Tourism**

Proyek penelitian ilmiah Kelompok 4 PDS (Panel Data Science). Aplikasi dashboard interaktif berbasis **R Shiny** untuk menganalisis data pariwisata pesisir dengan pendekatan ekonometrika dan pemodelan rekomendasi destinasi.

---

## Fitur Utama

- **BioSync Radar** — visualisasi indikator bioclimatic tourism
- **Structured Business Ideas** — modul rekomendasi ide bisnis
- **Panel Regresi OLS** — regresi ekonometrika dengan *robust standard errors* (`sandwich` + `lmtest`)
- **Rekomendasi Pantai & Peta Lokasi** — model TOPSIS + peta interaktif Leaflet
- **Multi-bahasa** — UI default Bahasa Inggris dengan pengalih EN / ES / JA / ID

## Teknologi

| Komponen | Library |
|---|---|
| Framework | `shiny` |
| Visualisasi | `plotly`, `leaflet` |
| Tabel interaktif | `DT` |
| HTTP & JSON | `httr`, `jsonlite` |
| Ekonometrika | `sandwich`, `lmtest` |

## Struktur Project

```
app.R                      # Aplikasi utama Shiny (UI + server)
run_auto.R                 # Entry point: cek dependensi lalu jalankan app
JALANKAN_APP.bat           # Launcher Windows (klik dua kali)
www/                       # Aset statis: gambar, logo, background
voice_alternatives/        # Sampel audio narasi & perbandingan voice
index.html, prototype.html # Prototype UI versi HTML
test_*.R, check_timers.py  # Script pengujian
app_backup_*.R             # Arsip versi sebelumnya
```

## Cara Menjalankan

### Prasyarat
- R 4.x
- Paket: `shiny`, `DT`, `plotly`, `httr`, `jsonlite`, `leaflet` (opsional: `sandwich`, `lmtest`)

```r
install.packages(c("shiny","DT","plotly","httr","jsonlite","leaflet","sandwich","lmtest"))
```

### Menjalankan

**Windows** — klik dua kali `JALANKAN_APP.bat`, atau lewat terminal:

```bash
Rscript run_auto.R
```

**Manual dari RStudio** — buka `app.R` lalu klik *Run App*.

## Konfigurasi (Environment Variable)

Aplikasi membaca kredensial dari environment variable, **bukan** dari kode:

| Variable | Kegunaan |
|---|---|
| `SUPABASE_KEY` | Kunci akses Supabase untuk sinkronisasi data |

Buat file `.Renviron` di root project (sudah masuk `.gitignore`, tidak akan ter-commit):

```
SUPABASE_KEY=your_key_here
```

## Catatan Keamanan

Repo ini **publik**. File berikut sengaja dikecualikan via `.gitignore`:

- `.Renviron` — berisi secret key
- `.Rproj.user/`, `.Rhistory`, `.RData` — artefak sesi RStudio
- `rsconnect/` — metadata deploy shinyapps.io
- `.workbuddy-ai/` — data tooling lokal

Jangan pernah meng-commit kredensial. Gunakan environment variable.

## Lisensi

Proyek akademik Kelompok 4 PDS. Silakan digunakan untuk keperluan pembelajaran dengan mencantumkan sumber.
