# Spatial Autoregressive Using R Studio
## Deskripsi Proyek
Proyek ini merupakan penelitian skripsi pada Program Studi Statistika yang menganalisis persentase balita stunting pada 35 kabupaten/kota di Provinsi Jawa Tengah tahun 2022 menggunakan pendekatan *Spatial Econometrics*.

Analisis dilakukan untuk menguji keberadaan autokorelasi spasial serta membandingkan model regresi linear berganda (OLS) dengan model *Spatial Autoregressive (SAR)* menggunakan matriks pembobot **Rook Contiguity** dan **Queen Contiguity**.

---

## Tujuan Analisis
- Mengidentifikasi autokorelasi spasial menggunakan uji Moran’s I.
- Mendeteksi wilayah hotspot balita stunting.
- Menerapkan model SAR dengan pembobot Rook dan Queen.
- Membandingkan performa OLS dan SAR untuk menentukan model terbaik.

---

## Wilayah Studi 
35 kabupaten/kota di Provinsi Jawa Tengah tahun 2022

---

## Alur Analisis (Workflow)

### Data Preparation
- Pembersihan dan penyesuaian format data
- Penggabungan data spasial (shapefile) dan data numerik

### Exploratory Data Analysis
- Statistik deskriptif
- Analisis korelasi antar variabel

### Baseline Model
- Estimasi Regresi Linear Berganda (OLS)
- Uji asumsi klasik

### Spatial Weight Matrix Construction
- Penyusunan matriks pembobot Rook Contiguity
- Penyusunan matriks pembobot Queen Contiguity

### Spatial Diagnostics
- Uji Moran’s I (Global Spatial Autocorrelation)
- Uji Lagrange Multiplier

### Spatial Modeling
- Estimasi model SAR (Rook & Queen)

### Model Evaluation & Comparison
- MAPE
- RMSE
- R²
- Pemilihan model terbaik

---

## Hasil Utama

- Ditemukan autokorelasi spasial yang signifikan pada data stunting.
- Kabupaten Wonosobo teridentifikasi sebagai wilayah **hotspot (high-high cluster)**.
- Model terbaik adalah **SAR dengan pembobot Rook Contiguity**, ditunjukkan oleh:
  - MAPE paling kecil  
  - RMSE paling kecil
  - R² paling besar
  - Performa lebih baik dibandingkan OLS dan SAR-Queen

---

## Insight Analitis
Hasil menunjukkan bahwa mengabaikan ketergantungan spasial dapat menghasilkan estimasi yang kurang efisien.  
Penggunaan model spasial terbukti meningkatkan akurasi dan ketepatan pemodelan, sehingga lebih relevan untuk analisis kebijakan berbasis wilayah.
