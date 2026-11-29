# ==========================================================
# LAMPIRAN SYNTAX ANALISIS ARIMAX IHSG
# PERIODE DATA: JANUARI 2016 - JUNI 2026
# ==========================================================

# ==========================================================
# 1. MEMANGGIL LIBRARY
# ==========================================================
library(forecast)
library(ggplot2)
library(Metrics)
library(dplyr)
library(tseries)
library(lmtest)
library(car)
library(FinTS)
library(readxl)

# ==========================================================
# 2. MEMBACA DAN MEMFORMAT DATA
# ==========================================================
# Import data

data <- Data_Arimax_sampai_juni_2026

# Mengubah nama kolom
colnames(data) <- c("Tanggal", "IHSG", "Kurs", "DowJones")

# Mengubah format tanggal
data$Tanggal <- as.Date(data$Tanggal, format = "%d/%m/%Y")

# Melihat struktur data
head(data)
str(data)
summary(data)

# ==========================================================
# 3. EKSPLORASI DATA
# ==========================================================

# ----------------------------------------------------------
# 3.1 Statistik Deskriptif IHSG
# ----------------------------------------------------------
statistik_ihsg <- data.frame(
  Statistik = c("Jumlah Data (n)", "Mean", "Median", "Minimum", "Maksimum"),
  Nilai = c(
    length(data$IHSG),
    round(mean(data$IHSG, na.rm = TRUE), 2),
    round(median(data$IHSG, na.rm = TRUE), 2),
    round(min(data$IHSG, na.rm = TRUE), 2),
    round(max(data$IHSG, na.rm = TRUE), 2)
  )
)

print(statistik_ihsg)

# ----------------------------------------------------------
# 3.2 Statistik Deskriptif Variabel Eksogen
# ----------------------------------------------------------
statistik_x <- data.frame(
  Variabel = c("Kurs Rupiah", "Dow Jones Industrial Average"),
  Mean = c(
    round(mean(data$Kurs, na.rm = TRUE), 2),
    round(mean(data$DowJones, na.rm = TRUE), 2)
  ),
  Median = c(
    round(median(data$Kurs, na.rm = TRUE), 2),
    round(median(data$DowJones, na.rm = TRUE), 2)
  ),
  Minimum = c(
    round(min(data$Kurs, na.rm = TRUE), 2),
    round(min(data$DowJones, na.rm = TRUE), 2)
  ),
  Maximum = c(
    round(max(data$Kurs, na.rm = TRUE), 2),
    round(max(data$DowJones, na.rm = TRUE), 2)
  )
)

print(statistik_x)

# ----------------------------------------------------------
# 3.3 Boxplot IHSG
# ----------------------------------------------------------
par(mar = c(4, 5, 4, 2))

boxplot(
  data$IHSG,
  main = "Boxplot Indeks Harga Saham Gabungan (IHSG)",
  ylab = "IHSG (Poin)",
  xlab = "",
  col = "goldenrod4",
  border = "black",
  outcol = "black",
  outpch = 1,
  outcex = 1,
  whisklty = 2,
  staplewex = 0.5,
  boxwex = 0.4,
  frame.plot = TRUE
)

# ----------------------------------------------------------
# 3.4 Plot Pergerakan IHSG
# ----------------------------------------------------------
ggplot(data, aes(x = Tanggal, y = IHSG)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "darkblue", size = 1) +
  labs(
    title = "Pergerakan IHSG Januari 2016 - Juni 2026",
    x = "Waktu",
    y = "IHSG (Poin)"
  ) +
  theme_minimal()

# ----------------------------------------------------------
# 3.5 Plot Pergerakan Kurs Rupiah
# ----------------------------------------------------------
ggplot(data, aes(x = Tanggal, y = Kurs)) +
  geom_line(color = "steelblue", linewidth = 1) +
  labs(
    title = "Pergerakan Kurs Rupiah Januari 2016 - Juni 2026",
    x = "Waktu",
    y = "Kurs Rupiah (Rp/USD)"
  ) +
  theme_minimal()

# ----------------------------------------------------------
# 3.6 Plot Pergerakan Dow Jones Industrial Average
# ----------------------------------------------------------
ggplot(data, aes(x = Tanggal, y = DowJones)) +
  geom_line(color = "steelblue", linewidth = 1) +
  labs(
    title = "Pergerakan Dow Jones Industrial Average Januari 2016 - Juni 2026",
    x = "Waktu",
    y = "Dow Jones Industrial Average (Poin)"
  ) +
  theme_minimal()

# ==========================================================
# 4. PEMBENTUKAN DATA TIME SERIES DAN PEMBAGIAN DATA
# ==========================================================
# Variabel dependen
Y <- data$IHSG
ihsg_ts <- ts(Y, start = c(2016, 1), frequency = 12)

# Variabel eksogen
X <- cbind(
  Kurs = data$Kurs,
  DowJones = data$DowJones
)

X <- as.matrix(X)

# Pembagian data 80% training dan 20% testing
n_all <- length(ihsg_ts)
n_train <- floor(0.8 * n_all)

ihsg_train <- ihsg_ts[1:n_train]
ihsg_test  <- ihsg_ts[(n_train + 1):n_all]

X_train <- X[1:n_train, ]
X_test  <- X[(n_train + 1):n_all, ]

# Tanggal data testing
tanggal_test <- data$Tanggal[(n_train + 1):n_all]

# Melihat jumlah data training dan testing
length(ihsg_train)
length(ihsg_test)

# ==========================================================
# 5. ANALISIS STASIONERITAS DATA IHSG
# ==========================================================

# ----------------------------------------------------------
# 5.1 Uji Stasioneritas terhadap Varians
# ----------------------------------------------------------
lambda_train <- BoxCox.lambda(ihsg_train)
lambda_train

# ----------------------------------------------------------
# 5.2 Uji Stasioneritas terhadap Rata-rata
# ----------------------------------------------------------
# Uji ADF pada data asli
adf.test(ihsg_train)

# Differencing satu kali
ihsg_diff <- diff(ihsg_train)

# Uji ADF setelah differencing
adf.test(ihsg_diff)

# Menampilkan data hasil differencing
ihsg_diff

# ==========================================================
# 6. PLOT ACF DAN PACF
# ==========================================================

# ----------------------------------------------------------
# 6.1 Plot ACF dan PACF Sebelum Differencing
# ----------------------------------------------------------
par(mfrow = c(1, 2))

acf(
  ihsg_train,
  lag.max = 40,
  main = "Plot ACF IHSG",
  xlab = "Lag",
  ylab = "ACF",
  ci.col = "blue"
)

pacf(
  ihsg_train,
  lag.max = 40,
  main = "Plot PACF IHSG",
  xlab = "Lag",
  ylab = "Partial ACF",
  ci.col = "blue"
)

par(mfrow = c(1, 1))

# ----------------------------------------------------------
# 6.2 Plot ACF dan PACF Setelah Differencing Satu Kali
# ----------------------------------------------------------
par(mfrow = c(1, 2))

acf(
  ihsg_diff,
  lag.max = 40,
  main = "Plot ACF IHSG Setelah Differencing",
  xlab = "Lag",
  ylab = "ACF",
  ci.col = "blue"
)

pacf(
  ihsg_diff,
  lag.max = 40,
  main = "Plot PACF IHSG Setelah Differencing",
  xlab = "Lag",
  ylab = "Partial ACF",
  ci.col = "blue"
)

par(mfrow = c(1, 1))

# ----------------------------------------------------------
# 6.3 Membuat Tabel ACF dan PACF Setelah Differencing
# ----------------------------------------------------------
# Jumlah observasi data differencing
n_diff <- length(ihsg_diff)

# Batas signifikansi ACF/PACF
batas <- 1.96 / sqrt(n_diff)

# Menghitung ACF dan PACF tanpa plot
acf_obj <- acf(ihsg_diff, plot = FALSE)
pacf_obj <- pacf(ihsg_diff, plot = FALSE)

# Mengambil nilai ACF dan PACF
acf_val <- as.numeric(acf_obj$acf)
pacf_val <- as.numeric(pacf_obj$acf)

# Membuat lag agar tampil dalam bilangan bulat
lag_acf <- 0:(length(acf_val) - 1)
lag_pacf <- 1:length(pacf_val)

# Membuat tabel ACF
acf_table <- data.frame(
  Lag = lag_acf,
  Nilai = acf_val,
  Batas = batas,
  Signifikansi = ifelse(
    abs(acf_val) > batas,
    "Signifikan",
    "Tidak Signifikan"
  ),
  Jenis = "ACF"
)

# Membuat tabel PACF
pacf_table <- data.frame(
  Lag = lag_pacf,
  Nilai = pacf_val,
  Batas = batas,
  Signifikansi = ifelse(
    abs(pacf_val) > batas,
    "Signifikan",
    "Tidak Signifikan"
  ),
  Jenis = "PACF"
)

# Menggabungkan tabel ACF dan PACF serta menghapus lag 0
acf_pacf_table <- rbind(acf_table, pacf_table)
acf_pacf_table <- acf_pacf_table[acf_pacf_table$Lag != 0, ]

# Menampilkan tabel ACF dan PACF
print(acf_pacf_table)

# ==========================================================
# 7. ESTIMASI DAN UJI SIGNIFIKANSI MODEL ARIMA
# ==========================================================

# ----------------------------------------------------------
# 7.1 Estimasi Kandidat Model ARIMA
# ----------------------------------------------------------
model_111 <- Arima(ihsg_train, order = c(1, 1, 1), method = "ML")
model_110 <- Arima(ihsg_train, order = c(1, 1, 0), method = "ML")
model_011 <- Arima(ihsg_train, order = c(0, 1, 1), method = "ML")
model_211 <- Arima(ihsg_train, order = c(2, 1, 1), method = "ML")
model_112 <- Arima(ihsg_train, order = c(1, 1, 2), method = "ML")
model_012 <- Arima(ihsg_train, order = c(0, 1, 2), method = "ML")
model_116 <- Arima(ihsg_train, order = c(1, 1, 6), method = "ML")
model_611 <- Arima(ihsg_train, order = c(6, 1, 1), method = "ML")

# ----------------------------------------------------------
# 7.2 Ringkasan Model ARIMA
# ----------------------------------------------------------
summary(model_111)
summary(model_110)
summary(model_011)
summary(model_211)
summary(model_112)
summary(model_012)
summary(model_116)
summary(model_611)

# ----------------------------------------------------------
# 7.3 Uji Signifikansi Parameter Model ARIMA
# ----------------------------------------------------------
coeftest(model_111)
coeftest(model_110)
coeftest(model_011)
coeftest(model_211)
coeftest(model_112)
coeftest(model_012)
coeftest(model_116)
coeftest(model_611)

# ==========================================================
# 8. DIAGNOSTIK RESIDUAL MODEL ARIMA
# ==========================================================
# Model yang diuji lebih lanjut: ARIMA(1,1,2) dan ARIMA(2,1,1)

# ----------------------------------------------------------
# 8.1 Uji White Noise Residual ARIMA
# ----------------------------------------------------------
Box.test(
  residuals(model_112),
  lag = 20,
  type = "Ljung-Box"
)

Box.test(
  residuals(model_211),
  lag = 20,
  type = "Ljung-Box"
)

# ----------------------------------------------------------
# 8.2 Uji Normalitas Residual ARIMA
# ----------------------------------------------------------
ks.test(
  na.omit(residuals(model_112)),
  "pnorm",
  mean = mean(residuals(model_112), na.rm = TRUE),
  sd = sd(residuals(model_112), na.rm = TRUE)
)

ks.test(
  na.omit(residuals(model_211)),
  "pnorm",
  mean = mean(residuals(model_211), na.rm = TRUE),
  sd = sd(residuals(model_211), na.rm = TRUE)
)

# ==========================================================
# 9. PEMILIHAN MODEL ARIMA TERBAIK
# ==========================================================
# Perbandingan AIC dan BIC
AIC(model_112, model_211)
BIC(model_112, model_211)

# Forecast model ARIMA terbaik, yaitu ARIMA(1,1,2)
fc_arima <- forecast(model_112, h = length(ihsg_test))

# Menghitung MAPE data testing ARIMA
mape_arima_test <- mape(
  as.numeric(ihsg_test),
  as.numeric(fc_arima$mean)
) * 100

cat(
  "MAPE Out-of-sample ARIMA(1,1,2) (%):",
  round(mape_arima_test, 2),
  "\n"
)

# ==========================================================
# 10. ANALISIS ARIMAX
# ==========================================================

# ----------------------------------------------------------
# 10.1 Uji Multikolinearitas Variabel Eksogen
# ----------------------------------------------------------
Y_train <- as.numeric(ihsg_train)

lm_fit <- lm(
  Y_train ~ Kurs + DowJones,
  data = as.data.frame(X_train)
)

vif(lm_fit)

# ----------------------------------------------------------
# 10.2 Estimasi Model ARIMAX
# ----------------------------------------------------------
fit_arimax <- Arima(
  ihsg_train,
  order = c(1, 1, 2),
  xreg = X_train,
  method = "ML"
)

summary(fit_arimax)
coeftest(fit_arimax)

# ==========================================================
# 11. DIAGNOSTIK RESIDUAL MODEL ARIMAX
# ==========================================================

# ----------------------------------------------------------
# 11.1 Uji Heteroskedastisitas Residual ARIMAX
# ----------------------------------------------------------
res_arimax <- na.omit(residuals(fit_arimax))

# ARCH Test
arch_test <- ArchTest(res_arimax, lags = 12)
print(arch_test)

# Breusch-Pagan Test
res_df <- data.frame(
  residual = as.numeric(residuals(fit_arimax)),
  fitted = as.numeric(fitted(fit_arimax))
)

res_df <- na.omit(res_df)

bp_test <- bptest(residual ~ fitted, data = res_df)
print(bp_test)

# ----------------------------------------------------------
# 11.2 Uji White Noise Residual ARIMAX
# ----------------------------------------------------------
Box.test(
  residuals(fit_arimax),
  lag = 20,
  type = "Ljung-Box"
)

# ----------------------------------------------------------
# 11.3 Uji Normalitas Residual ARIMAX
# ----------------------------------------------------------
ks.test(
  na.omit(residuals(fit_arimax)),
  "pnorm",
  mean = mean(residuals(fit_arimax), na.rm = TRUE),
  sd = sd(residuals(fit_arimax), na.rm = TRUE)
)

# ==========================================================
# 12. EVALUASI AKURASI MODEL ARIMAX
# ==========================================================
# Forecast ARIMAX pada data testing
fc_test <- forecast(
  fit_arimax,
  xreg = X_test,
  h = length(ihsg_test)
)

# Menghitung MAPE data testing ARIMAX
mape_arimax_test <- mape(
  as.numeric(ihsg_test),
  as.numeric(fc_test$mean)
) * 100

cat(
  "MAPE Out-of-sample ARIMAX (%):",
  round(mape_arimax_test, 2),
  "\n"
)

# Melihat MAPE data training dari summary model
summary(fit_arimax)

# ==========================================================
# 13. REFIT MODEL FINAL MENGGUNAKAN SELURUH DATA
# ==========================================================
fit_final <- Arima(
  ihsg_ts,
  order = c(1, 1, 2),
  xreg = X,
  method = "ML"
)

summary(fit_final)
coeftest(fit_final)

# ==========================================================
# 14. PERAMALAN VARIABEL EKSOGEN
# ==========================================================
# Membentuk data time series variabel eksogen
kurs_ts <- ts(data$Kurs, start = c(2016, 1), frequency = 12)
dj_ts <- ts(data$DowJones, start = c(2016, 1), frequency = 12)

# Membentuk model ARIMA otomatis untuk variabel eksogen
fit_kurs <- auto.arima(kurs_ts)
fit_dj <- auto.arima(dj_ts)

# Horizon peramalan 6 bulan
h <- 6

# Forecast Kurs dan Dow Jones
fc_kurs <- forecast(fit_kurs, h = h)
fc_dj <- forecast(fit_dj, h = h)

# Membentuk data eksogen masa depan
X_future <- data.frame(
  Kurs = as.numeric(fc_kurs$mean),
  DowJones = as.numeric(fc_dj$mean)
)

X_future_matrix <- as.matrix(X_future[, colnames(X)])

# ==========================================================
# 15. PERAMALAN IHSG JULI 2026 - DESEMBER 2026
# ==========================================================

fc_final <- forecast(
  fit_final,
  xreg = X_future_matrix,
  h = h
)

# Membuat periode bulan hasil peramalan
bulan_future <- seq(
  as.Date("2026-07-01"),
  by = "month",
  length.out = h
)

# Membuat tabel hasil forecast
hasil_forecast <- data.frame(
  Bulan = format(bulan_future, "%B %Y"),
  Forecast_IHSG = round(as.numeric(fc_final$mean), 2)
)

print(hasil_forecast)

# ==========================================================
# 16. PLOT DATA HISTORIS DAN HASIL FORECAST
# ==========================================================
# Menggabungkan data historis dan hasil forecast
ihsg_all <- ts(
  c(as.numeric(ihsg_ts), as.numeric(fc_final$mean)),
  start = start(ihsg_ts),
  frequency = 12
)

n_hist <- length(ihsg_ts)

plot(
  ihsg_all,
  type = "l",
  col = "black",
  lwd = 1.5,
  main = "Forecast IHSG Juli 2026 - Desember 2026",
  xlab = "Waktu",
  ylab = "IHSG (Poin)"
)

lines(
  window(ihsg_all, start = time(ihsg_all)[n_hist + 1]),
  col = "blue",
  lwd = 2
)

legend(
  "topleft",
  legend = c("Historis", "Forecast"),
  col = c("black", "blue"),
  lwd = c(1.5, 2),
  bty = "n"
)

# ==========================================================
# 17. PLOT DATA TESTING, PREDIKSI TESTING, DAN FORECAST
# ==========================================================
# Data aktual testing
plot_actual <- data.frame(
  Tanggal = tanggal_test,
  Nilai = as.numeric(ihsg_test),
  Jenis = "Data Testing"
)

# Data prediksi testing dan forecast 6 bulan ke depan
tanggal_prediksi <- c(tanggal_test, bulan_future)

nilai_prediksi <- c(
  as.numeric(fc_test$mean),
  as.numeric(fc_final$mean)
)

plot_prediksi <- data.frame(
  Tanggal = tanggal_prediksi,
  Nilai = nilai_prediksi,
  Jenis = "Prediksi"
)

# Plot aktual testing dan prediksi
ggplot() +
  geom_line(
    data = plot_actual,
    aes(x = Tanggal, y = Nilai, color = "Data Testing"),
    linewidth = 1
  ) +
  geom_line(
    data = plot_prediksi,
    aes(x = Tanggal, y = Nilai, color = "Prediksi"),
    linewidth = 1,
    linetype = "dashed"
  ) +
  scale_color_manual(
    values = c(
      "Data Testing" = "black",
      "Prediksi" = "red"
    )
  ) +
  labs(
    title = "Prediksi IHSG: Data Testing dan Forecast 6 Bulan ke Depan",
    x = "Waktu",
    y = "IHSG (Poin)",
    color = ""
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right"
  )

