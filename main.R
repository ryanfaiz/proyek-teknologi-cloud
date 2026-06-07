# ==============================================================================
# RANCANG BANGUN SISTEM MONITORING SUHU DAN KELEMBABAN GREENHOUSE
# BERBASIS IoT MENGGUNAKAN SENSOR DHT22
#
# Kelompok 7
# ----------------------------------------------------------------------
# Dzaky Naufal Putra Raditio      (J0404241020)
# Ryan Faiz Sanie                 (J0404241078)
# Laras Rahmawati Syamsudin       (J0404241155)
# ----------------------------------------------------------------------
#
# Mata Kuliah : Teknologi Cloud
#
# Analisis Data Time Series:
# - Trend Analysis
# - Seasonal Analysis
# - Anomaly Detection
# - Forecasting (ARIMA)
#
# Interval Data : 1 Menit
# Durasi Data   : 3 Jam (180 Data)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. IMPORT DATA
# ------------------------------------------------------------------------------

data <- read.csv("datasheet.csv")

head(data)
str(data)

data$Timestamp <- as.POSIXct(
  data$Timestamp,
  format = "%Y-%m-%d %H:%M:%S"
)

# ------------------------------------------------------------------------------
# 2. LOAD PACKAGE
# ------------------------------------------------------------------------------

if (!require(ggplot2)) {
  install.packages("ggplot2")
  library(ggplot2)
}

if (!require(reshape2)) {
  install.packages("reshape2")
  library(reshape2)
}

if (!require(forecast)) {
  install.packages("forecast")
  library(forecast)
}

if (!require(Metrics)) {
  install.packages("Metrics")
  library(Metrics)
}

# ------------------------------------------------------------------------------
# 3. MEMBUAT OBJEK TIME SERIES
# ------------------------------------------------------------------------------

ts_suhu <- ts(
  data$Temperature,
  frequency = 60
)

ts_kelembaban <- ts(
  data$Humidity,
  frequency = 60
)

# ------------------------------------------------------------------------------
# 4. VISUALISASI TIME SERIES
# ------------------------------------------------------------------------------

data_long <- melt(
  data,
  id.vars = "Timestamp"
)

ggplot(
  data_long,
  aes(
    x = Timestamp,
    y = value,
    color = variable
  )
) +
  geom_line(linewidth = 1) +
  labs(
    title = "Visualisasi Data Time Series Suhu dan Kelembaban Greenhouse",
    subtitle = "Data hasil monitoring sensor DHT22 dengan interval pembacaan 1 menit selama 3 jam",
    x = "Waktu Pengamatan",
    y = "Nilai Sensor",
    color = "Parameter"
  ) +
  theme_minimal()

# ------------------------------------------------------------------------------
# 5. ANALISIS TREND DAN SEASONAL
# ------------------------------------------------------------------------------

decomp_suhu <- decompose(ts_suhu)

decomp_kelembaban <- decompose(ts_kelembaban)

plot(decomp_suhu)

plot(decomp_kelembaban)

# ------------------------------------------------------------------------------
# 6. DETEKSI ANOMALI
# ------------------------------------------------------------------------------

anomali_suhu <- tsoutliers(ts_suhu)

anomali_kelembaban <- tsoutliers(ts_kelembaban)

# --------------------------------------------------------------------------
# Deteksi Anomali Suhu
# --------------------------------------------------------------------------

df_suhu <- data.frame(
  waktu = 1:length(ts_suhu),
  suhu = as.numeric(ts_suhu)
)

anomali_df <- data.frame(
  waktu = anomali_suhu$index,
  suhu = as.numeric(ts_suhu[anomali_suhu$index])
)

ggplot(df_suhu, aes(waktu, suhu)) +
  geom_line(
    color = "blue",
    linewidth = 1
  ) +
  geom_point(
    data = anomali_df,
    aes(waktu, suhu),
    color = "red",
    size = 4
  ) +
  labs(
    title = "Deteksi Anomali Data Suhu Greenhouse",
    subtitle = "Titik merah menunjukkan pengamatan yang menyimpang dari pola normal",
    x = "Waktu (Menit)",
    y = "Suhu (°C)"
  ) +
  theme_minimal()

# --------------------------------------------------------------------------
# Deteksi Anomali Kelembaban
# --------------------------------------------------------------------------

df_hum <- data.frame(
  waktu = 1:length(ts_kelembaban),
  kelembaban = as.numeric(ts_kelembaban)
)

anomali_hum <- data.frame(
  waktu = anomali_kelembaban$index,
  kelembaban = as.numeric(
    ts_kelembaban[anomali_kelembaban$index]
  )
)

ggplot(df_hum, aes(waktu, kelembaban)) +
  geom_line(
    color = "darkgreen",
    linewidth = 1
  ) +
  geom_point(
    data = anomali_hum,
    aes(waktu, kelembaban),
    color = "red",
    size = 4
  ) +
  labs(
    title = "Deteksi Anomali Data Kelembaban Greenhouse",
    subtitle = "Titik merah menunjukkan pengamatan yang menyimpang dari pola normal",
    x = "Waktu (Menit)",
    y = "Kelembaban (%)"
  ) +
  theme_minimal()

# ------------------------------------------------------------------------------
# 7. FORECASTING ARIMA
# ------------------------------------------------------------------------------

model_suhu <- auto.arima(ts_suhu)

forecast_suhu <- forecast(
  model_suhu,
  h = 60
)

forecast_suhu

plot(
  forecast_suhu,
  main = "Peramalan Suhu Greenhouse Menggunakan Model ARIMA (60 Menit Ke Depan)",
  xlab = "Periode Waktu",
  ylab = "Suhu (°C)"
)

# --------------------------------------------------------------------------

model_kelembaban <- auto.arima(ts_kelembaban)

forecast_kelembaban <- forecast(
  model_kelembaban,
  h = 60
)

forecast_kelembaban

plot(
  forecast_kelembaban,
  main = "Peramalan Kelembaban Greenhouse Menggunakan Model ARIMA (60 Menit Ke Depan)",
  xlab = "Periode Waktu",
  ylab = "Kelembaban (%)"
)

