#Input Data
path = ("D:/SKRIPSI ANNISA/")
setwd(path) #Menetapkan direktori kerja (setwd) ke folder tempat file CSV berada.
data <- read.csv("Data Skripsi.csv", head=TRUE)
data
#Statistika deskriptif 
summary(data) 
#Mencari sd.deviasi setiap variabel (ukuran penyebaran data)
sd(data$PBS) 
sd(data$PPM) 
sd(data$PSAML) 
sd(data$PIMD) 
sd(data$PIDL) 
#REGRESI LINEAR
#Estimasi regresi linear
reglin=lm(PBS~PPM+PSAML+PIMD+PIDL,data=data) #lm() membentuk model regresi linear dengan PBS sebagai Y (dependen), dan 4 X (independen).
summary(reglin) 

#Package Uji Asumsi
library(car) #Menghitung multikolinearitas dengan vif()
library(lmtest) #Uji asumsi klasik: heteroskedastisitas (bptest()), autokorelasi (dwtest())
#Normalitas
shapiro.test(reglin$residuals) 
#Heterogenitas 
bptest(reglin, data=data)
#Autokorelasi
dwtest(reglin)
#Multikolinearitas
vif(reglin)

##############SAR##############
library(spdep) #membuat bobot spasial (Membuat matriks bobot spasial (poly2nb, nb2listw, localmoran, lm.morantest, lagsarlm))
library(sp) #Format data spasial lama (support spdep, rgdal, dsb)
library(rgdal) #Membaca shapefile dengan fungsi readOGR() (paket lama, digantikan sf)
library(ggplot2) #Visualisasi umum (tidak terlalu digunakan dalam skripmu saat ini)
#library(ggmap) #Digunakan untuk peta berbasis Google Maps (tidak digunakan eksplisit di skripmu)
library(maps) #Peta dasar (jarang digunakan karena kamu pakai shapefile sendiri)
library(tmap) #Membuat peta tematik: tm_shape(), tm_fill(), tm_text(), dll
#library(mapdata) #Data tambahan untuk maps (tidak digunakan langsung)
library(maptools) #Manipulasi data spasial berbasis sp (opsional, tergantung versi)

path2 <- ("C:/Users/USER/Downloads/[geosai.my.id]Jawa_Tengah_Kab/")
setwd(path2) 
spJateng <- st_read("Jawa_Tengah_ADMIN_BPS.shp")

spJateng <- st_make_valid(spJateng) #memastikan poligon tidak rusak.

kode = spJateng$Kabupaten
kode 

#Bobot Rook Contiguity
rook.nb <- poly2nb(spJateng,queen=FALSE) #membuat matriks tetangga dengan kriteria rook (sisi berbatasan).
summary(rook.nb)

rook.listw <- nb2listw(rook.nb, zero.policy = TRUE) #mengonversi menjadi listw (format standar spatial weight).
rook.jateng = rook.listw
bobot.rook = listw2mat(rook.listw)

plot(st_geometry(spJateng), border="gray", main="Rook Contiguity")
plot(rook.nb, st_coordinates(st_centroid(st_geometry(spJateng))), add=TRUE, col="blue") 

#Bobot Queen Contiguity
queen.nb <- poly2nb(spJateng)
summary(queen.nb)

queen.listw <- nb2listw(queen.nb, zero.policy = TRUE)
queen.jateng = queen.listw
bobot.queen = listw2mat(queen.listw)

plot(st_geometry(spJateng), border="gray", main="Queen Contiguity")
plot(queen.nb, st_coordinates(st_centroid(st_geometry(spJateng))), add=TRUE, col="blue") 

#Uji Moran's
#Uji morans'I menggunakan Rook contiguity  
lm.morantest(reglin, rook.listw, zero.policy=NULL, alternative="greater", 
             spChk=NULL, resfun=weighted.residuals, naSubset=TRUE)

#Uji morans'I Queen Qontiguity
lm.morantest(reglin, queen.listw, zero.policy=NULL, alternative="greater", 
             spChk=NULL, resfun=weighted.residuals, naSubset=TRUE)

#Lokal Moran Menggunakan Matriks Pembobot Rook Contiguity
r <- moran.plot(data$PBS, rook.listw, labels = FALSE, xlab = "Kasus Balita Stunting di Jawa Tengah Tahun 2022 
    dengan Pembobot Rook Contiguity",  
                ylab = "Spatially Lagged Kasus Balita Stunting", pch = 20) 
text(r, spJateng$Kabupaten, cex = 0.6, col = "black")

#Lokal Moran Menggunakan Matriks Pembobot Queen Contiguity
q <- moran.plot(data$PBS, queen.listw, labels = FALSE, xlab = "Kasus Balita Stunting di Jawa Tengah Tahun 2022 
    dengan Pembobot Queen Contiguity",  
                ylab = "Spatially Lagged Kasus Balita Stunting", pch = 20) 
text(q, spJateng$Kabupaten, cex = 0.6, col = "black") 

#Local moran variabel PBS
localmoran(data$PBS, rook.listw) #menghitung nilai Local Moran’s I: apakah wilayah punya pola klaster tinggi/tinggi, rendah/rendah, dsb.
localmoran(data$PBS, queen.listw)

###PLOT LISA Rook Contiguity###
local.rc <- localmoran(data$PBS, rook.listw)
head(local.rc)
moran.map<-cbind(spJateng,local.rc)

# buat vektor quadrant 
quadrant <- vector(mode="numeric",length=nrow(local.rc))
m.qualification <- data$PBS - mean(data$PBS)     
m.local.rc <- local.rc[,"Ii"] - mean(local.rc[,"Ii"])    
signif <- 0.05

# klasifikasi quadrant
quadrant[m.qualification >0 & m.local.rc>0] <- 4 #high-high
quadrant[m.qualification <0 & m.local.rc<0] <- 1 #low-low     
quadrant[m.qualification <0 & m.local.rc>0] <- 2 #low-high
quadrant[m.qualification >0 & m.local.rc<0] <- 3 #high-low
quadrant[local.rc[,5]>signif] <- 0 #insignificant

#Peta LIS Cluster
#Tambah variabel ke data spasial
moran.map$cluster <- factor(
  quadrant,
  levels = 0:4,
  labels = c("insignificant", "low-low", "low-high", "high-low", "high-high")
)
#Tambahkan label kabupaten 
moran.map$kode <- kode

#Palet warna
colors <- c("white", "blue", rgb(0,0,1,0.4), rgb(1,0,0,0.4), "red")

#Tampilkan peta
tm_shape(moran.map) +
  tm_fill(col = "cluster", palette = colors,title = "LISA Cluster") +
  tm_borders(col = "gray40") +
  tm_text(text = "kode",  size = 0.5, col = "black") +
  tm_layout(
    legend.outside = TRUE,
    frame = FALSE,
    main.title = "Peta LISA Cluster - Rook Contiguity",
    main.title.size = 1.2
  )

###PLOT LISA Queen Contiguity###
local.qc <- localmoran(data$PBS, queen.listw)
head(local.qc)
moran.map<-cbind(spJateng,local.qc)

# buat vektor quadrant 
quadrant <- vector(mode="numeric",length=nrow(local.qc))
m.qualification <- data$PBS - mean(data$PBS)     
m.local.qc <- local.qc[,"Ii"] - mean(local.qc[,"Ii"])    
signif <- 0.05

# klasifikasi quadrant
quadrant[m.qualification >0 & m.local.qc>0] <- 4 #high-high
quadrant[m.qualification <0 & m.local.qc<0] <- 1 #low-low     
quadrant[m.qualification <0 & m.local.qc>0] <- 2 #low-high
quadrant[m.qualification >0 & m.local.qc<0] <- 3 #high-low
quadrant[local.qc[,5]>signif] <- 0 #insignificant

#Peta LIS Cluster
#Tambah variabel ke data spasial
moran.map$cluster <- factor(
  quadrant,
  levels = 0:4,
  labels = c("insignificant", "low-low", "low-high", "high-low", "high-high")
)
#Tambahkan label kabupaten 
moran.map$kode <- kode

#Palet warna
colors <- c("white", "blue", rgb(0,0,1,0.4), rgb(1,0,0,0.4), "red")

#Tampilkan peta
tm_shape(moran.map) +
  tm_fill(col = "cluster", palette = colors,title = "LISA Cluster") +
  tm_borders(col = "gray40") +
  tm_text(text = "kode",  size = 0.5, col = "black") +
  tm_layout(
    legend.outside = TRUE,
    frame = FALSE,
    main.title = "Peta LISA Cluster - Rook Contiguity",
    main.title.size = 1.2
  )

#Uji Lagrange Multiple 
LM = lm.RStests(reglin, listw = queen.listw, test = c("LMerr", "LMlag")) 
summary(LM)
LM = lm.RStests(reglin, listw = rook.listw, test = c("LMerr", "LMlag")) 
summary(LM)

##########Spatial Autoregressive Model (SAR)########
library(spatialreg)

#Estimasi Parameter SAR menggunakan Pembobot Rook Contiguity
SAR_RC=lagsarlm(PBS~PPM+PSAML+PIMD+PIDL, data=data, rook.listw, zero.policy = TRUE) 
summary(SAR_RC)
SAR_RC2=lagsarlm(PBS~PPM+PSAML+PIDL, data=data, rook.listw, zero.policy = TRUE) 
summary(SAR_RC2)

#Estimasi Parameter SAR menggunakan Pembobot Queen Contiguity
SAR_QC=lagsarlm(PBS~PPM+PSAML+PIMD+PIDL, data=data, queen.listw, zero.policy = TRUE) 
summary(SAR_QC)
SAR_QC2=lagsarlm(PBS~PPM+PSAML+PIDL, data=data, queen.listw, zero.policy = TRUE) 
summary(SAR_QC2)

##Pemilihan model terbaik
#MAPE OLS (seberapa besar kesalahan relatif prediksi, makin kecil makin baik)
actual <- data$PBS #Nilai aktual
pred_ols <- predict(reglin) #Nilai prediksi dari model regresi linear
mape_ols <- mean(abs((actual - pred_ols) / actual)) * 100

#MAPE SAR Rook
pred_sar_rc <- predict(SAR_RC) #Prediksi SAR model (dari hasil SAR_RC atau SAR_RC2)
mape_sar_rc <- mean(abs((actual - pred_sar_rc) / actual)) * 100
pred_sar_rc2 <- predict(SAR_RC2)
mape_sar_rc2 <- mean(abs((actual - pred_sar_rc2) / actual)) * 100

#MAPE SAR Queen
pred_sar_qc <- predict(SAR_QC)
mape_sar_qc <- mean(abs((actual - pred_sar_qc) / actual)) * 100
pred_sar_qc2 <- predict(SAR_QC2)
mape_sar_qc2 <- mean(abs((actual - pred_sar_qc2) / actual)) * 100

#RMSE Reglin (akar dari rerata error kuadrat, mengukur deviasi prediksi dari aktual.)
y_pred_lm <- predict(reglin) #Prediksi nilai Y dari model regresi linear
rmse_lm <- sqrt(mean((data$PBS - y_pred_lm)^2))
#RMSE SAR dengan Rook Contiguity
y_pred_sar_rc <- fitted(SAR_RC) #Prediksi nilai Y dari model pertama SAR Rook 
rmse_sar_rc <- sqrt(mean((data$PBS - y_pred_sar_rc)^2)) 
y_pred_sar_rc2 <- fitted(SAR_RC2) #Prediksi nilai Y dari model kedua SAR Rook
rmse_sar_rc2 <- sqrt(mean((data$PBS - y_pred_sar_rc2)^2)) 
#RMSE SAR dengan Queen Contiguity
y_pred_sar_qc <- fitted(SAR_QC) #Prediksi nilai Y dari model pertama SAR Queen
rmse_sar_qc <- sqrt(mean((data$PBS - y_pred_sar_qc)^2))
y_pred_sar_qc2 <- fitted(SAR_QC2) #Prediksi nilai Y dari model pertama SAR Queen
rmse_sar_qc2 <- sqrt(mean((data$PBS - y_pred_sar_qc2)^2))

#Koefisien Determinasi (proporsi variasi Y yang bisa dijelaskan model.)
r2_lm <- summary(reglin)$r.squared
#Model SAR Rook 1
r2_sar_rc <- 1 - sum((SAR_RC$y - fitted(SAR_RC))^2) / sum((SAR_RC$y - mean(SAR_RC$y))^2)
#Model SAR Rook 2
r2_sar_rc2 <- 1 - sum((SAR_RC2$y - fitted(SAR_RC2))^2) / sum((SAR_RC2$y - mean(SAR_RC2$y))^2)
#Model SAR Queen 1
r2_sar_qc <- 1 - sum((SAR_QC$y - fitted(SAR_QC))^2) / sum((SAR_QC$y - mean(SAR_QC$y))^2)
#Model SAR Queen 2
r2_sar_qc2 <- 1 - sum((SAR_QC2$y - fitted(SAR_QC2))^2) / sum((SAR_QC2$y - mean(SAR_QC2$y))^2)

data.frame(
  Model = c("Regresi Linear", "Model 1 SAR Rook", "Model 2 SAR Rook", "Model 1 SAR Queen", "Model 2 SAR Queen"),
  MAPE  = c(mape_ols, mape_sar_rc, mape_sar_rc2, mape_sar_qc, mape_sar_qc2),
  RMSE  = c(rmse_lm, rmse_sar_rc, rmse_sar_rc2, rmse_sar_qc, rmse_sar_qc2),
  KD    = c(r2_lm, r2_sar_rc, r2_sar_rc2, r2_sar_qc, r2_sar_qc2)
)
