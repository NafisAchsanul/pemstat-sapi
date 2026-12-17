library(readxl)
library(forecast)
library(ggplot2)

#data download
url <- "https://raw.githubusercontent.com/NafisAchsanul/pemstat-sapi/main/data%20sapi.xlsx"
temp <- tempfile(fileext = ".xlsx")
download.file(
  url,
  destfile = temp,
  mode = "wb"
)
df <- read_excel(temp, skip = 1)
head(df)

#time series
ts_sapi <- ts(
  df$`data sapi`,
  start = c(2010, 1),
  frequency = 12
)
ts_sapi

#visualisasi ts
autoplot(ts_sapi) +
  labs(
    title = "Jumlah Data Sapi Tahun 2010-2019",
    x = "Tahun",
    y = "Jumlah Sapi"
  ) +
  theme(plot.title = element_text(hjust = 0.5))

#seasonal
ggseasonplot(
  ts_sapi,
  year.labels = TRUE,
  year.labels.left = TRUE
) +
  labs(
    title = "Seasonal Jumlah Sapi",
    x = "Bulan",
    y= "Jumlah Sapi"
  ) +
  theme(plot.title = element_text(hjust = 0.5))

#seasonal subseries (rata-rata)
ggsubseriesplot(ts_sapi) +
  labs(
    title = "Seasonal Subseries Jumlah Sapi",
    x = "Bulan",
    y = "Jumlah Sapi"
  ) +
  
  theme(plot.title = element_text(hjust = 0.5))

#dekomposisi STL
dekomposisi <- stl(
  ts_sapi,
  s.window = "periodic",
  robust = TRUE
)

autoplot(dekomposisi) +
  labs(
    title = "Dekomposisi Time Series Jumlah Sapi"
  ) +
  theme(plot.title = element_text(hjust = 0.5))

#model forecast
model_arima <- auto.arima(
  ts_sapi,
  seasonal = TRUE,
  stepwise = FALSE,
  approximation = FALSE
)
summary(model_arima)

#forecast
hasil_forecast <- forecast(
  model_arima,
  h = 12,
  level = c(80, 95)
)
hasil_forecast

#plot forecast
autoplot(hasil_forecast) + 
  labs(
    title = "Forecast Jumlah Sapi",
    subtitle = "Periode Januari-Desember 2020",
    x = "Tahun",
    y = "Jumlah Sapi"
  ) + 
  theme(plot.title = element_text(hjust = 0.5))

#eval model
checkresiduals(model_arima)