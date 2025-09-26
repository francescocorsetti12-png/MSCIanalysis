##########----------ex9--------##############################
if (!require("readxl")) install.packages("readxl")
library(readxl)
if (!require("gridExtra")) install.packages("gridExtra")
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("tsibble")) install.packages("tsibble")
if (!require("feasts")) install.packages("feasts")
if (!require("patchwork")) install.packages("patchwork")

library(ggplot2)
library(forecast)
library(gridExtra)
library(tseries)
library(tidyverse)
library(tsibble)
library(feasts)
library(patchwork)


# Leggi il file Excel (puoi specificare il nome del foglio se necessario)
df <- read_excel("/Users/rosciobookair/Desktop/multipletseries/ex8/MSCI_world_daily.xlsx")
head(df)
df$date <- as.Date(df$date)

#i) plot the series in logs and their acf/pacf and comment. 
sectors <- c("wm_en", "wm_fn", "wm_it", "wm_re")

###MSCI ENERGY+
log_wm_en <- log(df$wm_en)
dates_en <- df$date[!is.na(log_wm_en)]
log_wm_en <- log_wm_en[!is.na(log_wm_en)] #####series

p_en <- ggplot(data.frame(date = dates_en, value = log_wm_en), aes(x = date, y = value)) +
  geom_line(color = "darkred") +
  labs(title = "Log-series: MSCI ENERGY", x = "Date", y = "log(value)") +
  theme_minimal()
acf_en <- ggAcf(log_wm_en, lag.max = 40) + ggtitle("ACF - MSCI ENERGY")
pacf_en <- ggPacf(log_wm_en, lag.max = 40) + ggtitle("PACF - MSCI ENERGY")
p_en / acf_en / pacf_en



###MSCI Financials

log_wm_fn <- log(df$wm_fn)
dates_fn <- df$date[!is.na(log_wm_fn)]
log_wm_fn <- log_wm_fn[!is.na(log_wm_fn)]

p_fn <- ggplot(data.frame(date = dates_fn, value = log_wm_fn), aes(x = date, y = value)) +
  geom_line(color = "darkblue") +
  labs(title = "Log-series: MSCI FINANCIALS", x = "Date", y = "log(value)") +
  theme_minimal()

acf_fn <- ggAcf(log_wm_fn, lag.max = 40) + ggtitle("ACF - MSCI FINANCIALS")
pacf_fn <- ggPacf(log_wm_fn, lag.max = 40) + ggtitle("PACF - MSCI FINANCIALS")

p_fn / acf_fn / pacf_fn



###MSCI Information Technology

log_wm_it <- log(df$wm_it)
dates_it <- df$date[!is.na(log_wm_it)]
log_wm_it <- log_wm_it[!is.na(log_wm_it)]

p_it <- ggplot(data.frame(date = dates_it, value = log_wm_it), aes(x = date, y = value)) +
  geom_line(color = "darkgreen") +
  labs(title = "Log-series: MSCI IT", x = "Date", y = "log(value)") +
  theme_minimal()

acf_it <- ggAcf(log_wm_it, lag.max = 40) + ggtitle("ACF - MSCI IT")
pacf_it <- ggPacf(log_wm_it, lag.max = 40) + ggtitle("PACF - MSCI IT")

p_it / acf_it / pacf_it


###MSCI Real Estate

log_wm_re <- log(df$wm_re)
dates_re <- df$date[!is.na(log_wm_re)]
log_wm_re <- log_wm_re[!is.na(log_wm_re)]

p_re <- ggplot(data.frame(date = dates_re, value = log_wm_re), aes(x = date, y = value)) +
  geom_line(color = "purple") +
  labs(title = "Log-series: MSCI REAL ESTATE", x = "Date", y = "log(value)") +
  theme_minimal()

acf_re <- ggAcf(log_wm_re, lag.max = 40) + ggtitle("ACF - MSCI REAL ESTATE")
pacf_re <- ggPacf(log_wm_re, lag.max = 40) + ggtitle("PACF - MSCI REAL ESTATE")

p_re / acf_re / pacf_re


#2

cat("----- MSCI ENERGY -----\n")
adf.test(log_wm_en)
kpss.test(log_wm_en)

cat("----- MSCI FINANCIALS -----\n")
adf.test(log_wm_fn)
kpss.test(log_wm_fn)

cat("----- MSCI INFORMATION TECHNOLOGY -----\n")
adf.test(log_wm_it)
kpss.test(log_wm_it)

cat("----- MSCI REAL ESTATE -----\n")
adf.test(log_wm_re)
kpss.test(log_wm_re)

####anche considerando solo il primo lag non sono stazionarie 
adf.test(log_wm_en, k = 1)
adf.test(log_wm_it, k=1)


##3 correlations


log_series <- data.frame(
  ENERGY     = log_wm_en,
  FINANCIALS = log_wm_fn,
  IT         = log_wm_it,
  REAL_ESTATE= log_wm_re
)
cor_matrix_levels <- cor(log_series, use = "complete.obs")
cat("Correlation matrix (log-levels):\n")
print(round(cor_matrix_levels, 3))

# log returns correlations
diff_series <- apply(log_series, 2, diff)
cor_matrix_diff <- cor(diff_series, use = "complete.obs")
cat("\nCorrelation matrix (log-returns):\n")
print(round(cor_matrix_diff, 3))

#4 regression


### -------- REGRESSION IN LOG-LEVELS --------

# Real Estate ~ Energy + Financials + IT (log)
model_lv <- lm(log_wm_re ~ log_wm_en + log_wm_fn + log_wm_it)
summary(model_lv)

res_lv <- residuals(model_lv)
dw_lv <- dwtest(model_lv)
adf_lv <- adf.test(res_lv)

cat("=== Diagnostic Tests - Log-level Regression ===\n")
cat("R-squared:", summary(model_lv)$r.squared, "\n")
cat("Durbin-Watson statistic:", dw_lv$statistic, "(p-value:", dw_lv$p.value, ")\n")
cat("ADF p-value:", adf_lv$p.value, "\n")

acf(res_lv, main = "ACF of residuals - Log-level regression")



### -------- REGRESSION IN DIFFERENCES --------

# (log-returns)
diff_log_re <- diff(log_wm_re)
diff_log_en <- diff(log_wm_en)
diff_log_fn <- diff(log_wm_fn)
diff_log_it <- diff(log_wm_it)

# ΔReal Estate ~ ΔEnergy + ΔFinancials + ΔIT
model_diff <- lm(diff_log_re ~ diff_log_en + diff_log_fn + diff_log_it)
summary(model_diff)

res_diff <- residuals(model_diff)

dw_diff <- dwtest(model_diff)
adf_diff <- adf.test(res_diff)

cat("\n=== Diagnostic Tests - Differenced Regression ===\n")
cat("R-squared:", summary(model_diff)$r.squared, "\n")
cat("Durbin-Watson statistic:", dw_diff$statistic, "(p-value:", dw_diff$p.value, ")\n")
cat("ADF p-value:", adf_diff$p.value, "\n")

acf(res_diff, main = "ACF of residuals - Differenced regression")
