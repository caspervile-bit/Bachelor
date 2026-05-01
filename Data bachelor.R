
## Preliminary codes 

library(readxl)
library(dplyr)
library(rugarch)
library(rmgarch)
install.packages("moments")
install.packages("tseries")
library(ggplot2)

install.packages("rmgarch")

library(moments)
library(tseries)
library(ggplot2)
library(tidyr)
library(dplyr)

setwd("C:/Users/casperlaursen/Downloads")




##  

oil_data <- read_excel(file.choose(), sheet = "Daily")
stock_data <- read_excel(file.choose(), sheet = "Daily")

oil_data <- oil_data %>%
  rename(
    Date = observation_date,
    Price = DCOILWTICO
  )

stock_data <- stock_data %>%
  rename(
    Date = `Exchange Date`,
    Price = Close
  )

stock_data <- stock_data %>% arrange(Date)
 
data_merged <- merge(oil_data, stock_data, by = "Date")
data_merged <- na.omit(data_merged)

data_merged <- data_merged %>%
  rename(
    Oil_price = Price.x,
    Stock_price = Price.y
  )
data_merged <- data_merged %>%
  filter(Oil_price > 0)

load(data_merged)

data_merged <- data_merged %>%
  mutate(
    r_oil = log(Oil_price / lag(Oil_price)),
    r_stock = log(Stock_price / lag(Stock_price))
  )


data_merged <- data_merged %>%
  mutate(
    r_oil = 100 * r_oil,
    r_stock = 100 * r_stock
  )

returns <- as.matrix(data_merged[, c("r_oil", "r_stock")])
colnames(returns) <- c("r_oil", "r_stock")

data_merged <- na.omit(data_merged)

## Table 1 simple correlations

# Vælg dine to serier
returns <- data_merged[, c("r_stock", "r_oil")]

# Beregn korrelation
cor_matrix <- cor(returns, use = "complete.obs")

# Print
cor_matrix



# Squared returns
returns_sq <- returns^2

# Beregn korrelation
cor_matrix_sq <- cor(returns_sq, use = "complete.obs")

# Print
cor_matrix_sq






## GARCH(1,1) estimation 

# GARCH(1,1)-specifikation
garch_spec <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "norm"
)

# Estimér for olie
garch_oil_fit <- ugarchfit(
  spec = garch_spec,
  data = data_merged$r_oil
)

# Estimér for aktieindeks
garch_stock_fit <- ugarchfit(
  spec = garch_spec,
  data = data_merged$r_stock
)

# Output
garch_oil_fit
garch_stock_fit




## Descriptive statistics of log returns 

desc_stats <- function(x) {
  jb <- jarque.bera.test(x)
  
  c(
    Mean = mean(x),
    Median = median(x),
    Maximum = max(x),
    Minimum = min(x),
    Std_Dev = sd(x),
    Skewness = skewness(x),
    Kurtosis = kurtosis(x),
    "Student_t" = mean(x) / (sd(x) / sqrt(length(x))),
    "Jarque_Bera" = jb$statistic,
    "Probability" = jb$p.value,
    Observations = length(x)
  )
}
oil_stats <- desc_stats(data_merged$r_oil)
stock_stats <- desc_stats(data_merged$r_stock)

stats_table <- cbind(
  OIL = oil_stats,
  STOCK = stock_stats
)

round(stats_table, 3)




## DCC estimation

# Univariate specs til DCC
uspec <- multispec(replicate(2, garch_spec))

# DCC(1,1)-specifikation
dcc_spec <- dccspec(
  uspec = uspec,
  dccOrder = c(1, 1),
  model = "DCC",
  distribution = "mvnorm"
)

# Estimér DCC
dcc_fit <- dccfit(
  spec = dcc_spec,
  data = returns
)

# Output
dcc_fit


## ADCC estimation

# ADCC(1,1)-specifikation
adcc_spec <- dccspec(
  uspec = uspec,
  dccOrder = c(1, 1),
  model = "aDCC",
  distribution = "mvnorm"
)

# Estimér ADCC
adcc_fit <- dccfit(
  spec = adcc_spec,
  data = returns
)

# Output
adcc_fit


dcc_corr_array <- rcor(dcc_fit)

# Korrelationsserie mellem serie 1 og 2
dcc_corr <- as.numeric(dcc_corr_array[1, 2, ])
plot_dates <- data_merged$Date

dcc_corr_array <- rcor(dcc_fit)
dcc_corr <- as.numeric(dcc_corr_array[1, 2, ])

plot_dates <- data_merged$Date

# Tjek at længderne passer
length(plot_dates)
length(dcc_corr)

dcc_corr_array <- rcor(dcc_fit)
dcc_corr <- as.numeric(dcc_corr_array[1, 2, ])

plot_dates <- data_merged$Date

# Plot uden ekstra margin
plot(
  plot_dates,
  dcc_corr,
  type = "l",
  col = "blue",
  lwd = 1.2,
  main = "Correlations between ECO and OIL",
  xlab = "",
  ylab = "",
  ylim = c(min(dcc_corr), max(dcc_corr)),
  xaxt = "n",
  yaxt = "n",
  xaxs = "i"   # 🔥 fjerner luft i siderne
)

# Y-akse
axis(
  2,
  at = seq(round(min(dcc_corr),1), round(max(dcc_corr),1), by = 0.2),
  las = 1
)

# X-akse med 1 års spring
years <- seq(
  from = as.Date(format(min(plot_dates), "%Y-01-01")),
  to   = as.Date(format(max(plot_dates), "%Y-01-01")),
  by   = "1 year"
)

axis(
  1,
  at = years,
  labels = format(years, "%y")
)

box()

# Ekstraher DCC-korrelationerne
dcc_corr_array <- rcor(dcc_fit)
dcc_corr <- as.numeric(dcc_corr_array[1, 2, ])

# Datoer
plot_dates <- data_merged$Date

# Tjek at længderne passer
stopifnot(length(plot_dates) == length(dcc_corr))

# Sæt marginer lidt pænere
par(mar = c(4, 4, 3, 1))

# Plot
plot(
  x = plot_dates,
  y = dcc_corr,
  type = "l",
  lwd = 1.5,
  col = "blue",
  xlab = "Date",
  ylab = "Conditional correlation",
  main = "Dynamic Conditional Correlation between Oil and Clean Energy Stocks",
  xaxs = "i",
  yaxs = "i",
  ylim = c(min(dcc_corr, na.rm = TRUE) - 0.05,
           max(dcc_corr, na.rm = TRUE) + 0.05)
)

# Horisontal linje ved 0
abline(h = 0, lty = 2)

# Box omkring plottet
box()

# Plot
plot(
  x = plot_dates,
  y = dcc_corr,
  type = "l",
  lwd = 2,
  col = "steelblue",
  xlab = "Date",
  ylab = "Conditional correlation",
  main = "Dynamic Conditional Correlation between Oil and Clean Energy Stocks",
  xaxs = "i",
  yaxs = "i",
  ylim = c(-0.4, 0.7),   # fast skala (mere professionelt)
  cex.lab = 1.2,
  cex.main = 1.3
)

# Horisontal linje ved 0
abline(h = 0, lty = 2, col = "darkgray")

# Bedre x-akse (år)
axis.Date(
  1,
  at = seq(min(plot_dates), max(plot_dates), by = "2 years"),
  format = "%Y"
)

# Box omkring plottet
box()




library(dplyr)
library(rugarch)
library(rmgarch)

# Rens data
data_merged <- data_merged %>%
  filter(!is.na(r_oil), !is.na(r_stock)) %>%
  filter(is.finite(r_oil), is.finite(r_stock))

# Sørg for numeriske returns
data_merged$r_oil <- as.numeric(data_merged$r_oil)
data_merged$r_stock <- as.numeric(data_merged$r_stock)

# Matrix til DCC
returns <- as.matrix(data_merged[, c("r_oil", "r_stock")])

# Tjek
print(class(returns))
print(dim(returns))
print(sum(is.na(returns)))
print(sum(is.infinite(returns)))

# Univariate GARCH spec
garch_spec <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "norm"
)

uspec <- multispec(replicate(2, garch_spec))

# DCC spec
dcc_spec <- dccspec(
  uspec = uspec,
  dccOrder = c(1, 1),
  model = "DCC",
  distribution = "mvnorm"
)

# Estimation
dcc_fit <- dccfit(
  spec = dcc_spec,
  data = returns
)

dcc_fit

data_merged$Date <- as.Date(data_merged$Date)


plot_data <- data_merged %>%
  select(Date, r_oil, r_stock) %>%
  rename(
    WTI = r_oil,
    ECO = r_stock
  ) %>%
  pivot_longer(
    cols = c(WTI, ECO),
    names_to = "Series",
    values_to = "Return"
  )

ggplot(plot_data, aes(x = Date, y = Return, color = Series)) +
  geom_line(linewidth = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  facet_wrap(~ Series, ncol = 1, scales = "free_y") +
  
  scale_color_manual(values = c("ECO" = "darkblue", "WTI" = "darkred")) +
  
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(
    title = "Log Returns of WTI and ECO",
    x = "Date",
    y = "Log returns (%)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "none",  # fjerner legend (du behøver den ikke nu)
    panel.grid.minor = element_blank()
  )




## Hedge ratio calculation 

# Extract conditional covariance matrices from the DCC model
H_array <- rcov(dcc_fit)

# Check variable names/order
dimnames(H_array)

# Hedge ratio:
# Long ECO/stock position hedged with short WTI/oil position
# HR_{ECO,WTI,t} = H_{ECO,WTI,t} / H_{WTI,WTI,t}

hedge_ratio <- H_array["r_stock", "r_oil", ] / H_array["r_oil", "r_oil", ]

# Summary statistics
summary(hedge_ratio)
sd(hedge_ratio, na.rm = TRUE)
min(hedge_ratio, na.rm = TRUE)
max(hedge_ratio, na.rm = TRUE)

# Put into a data frame with dates
hedge_df <- data.frame(
  Date = data_merged$date,
  hedge_ratio = as.numeric(hedge_ratio)
)



