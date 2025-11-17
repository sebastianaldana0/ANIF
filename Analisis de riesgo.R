

# --- Detecci?n del sistema operativo ----
sistema <- Sys.info()["sysname"]
cat("??????? Sistema operativo detectado:", sistema, "\n")
cat("???? Versi?n actual de R:", R.version.string, "\n\n")

# --- Proceso de actualizaci?n seg?n sistema ---
if (sistema == "Windows") {
  
  cat("???? Sistema Windows detectado. Preparando actualizaci?n...\n")
  
  # Instalar y cargar installr si es necesario
  if (!require(installr)) {
    cat("Instalando paquete 'installr'...\n")
    install.packages("installr")
    library(installr)
  }
  
  # Confirmar con el usuario
  respuesta <- readline(prompt = "?Desea actualizar R a la ?ltima versi?n disponible? (s/n): ")
  
  if (tolower(respuesta) == "s") {
    cat("???? Iniciando actualizaci?n... siga las instrucciones del instalador.\n")
    updateR()  # Actualiza R autom?ticamente
  } else {
    cat("???? Actualizaci?n cancelada por el usuario.\n")
  }
  
} else if (sistema == "Darwin") {  # macOS
  cat("???? Sistema macOS detectado.\n")
  cat("?????? En macOS, la actualizaci?n debe realizarse manualmente.\n\n")
  cat("1?????? Visite el sitio oficial de CRAN:\n")
  cat("   ???? https://cran.r-project.org/bin/macosx/\n")
  cat("2?????? Descargue la versi?n m?s reciente de R.\n")
  cat("3?????? Instale el paquete .pkg como cualquier otra aplicaci?n de macOS.\n\n")
  cat("???? Consejo: Reinicie RStudio despu?s de actualizar.\n")
  
} else {
  cat("?????? Este script est? dise?ado solo para Windows y macOS.\n")
}

# --- Confirmaci?n final ---
cat("\n??? Para verificar su versi?n actual de R, ejecute:\n")
cat("   R.version.string\n")
cat("???? Fecha de ejecuci?n:", Sys.Date(), "\n\n")




# --- Librerias ----
# ---- Funci?n de apoyo: instalar si faltan ----
install_and_load <- function(packages){
  new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
  if(length(new_packages)) install.packages(new_packages, dependencies = TRUE)
  invisible(lapply(packages, require, character.only = TRUE))
}

# ---- Lista de paquetes ----
# Se agrupan seg?n su funci?n principal para orientaci?n de los estudiantes

paquetes <- c(
  # --- Manipulaci?n y limpieza de datos ---
  "tidyverse",    # incluye dplyr, ggplot2, readr, tidyr, etc.
  "lubridate",    # manejo de fechas
  "readxl",       # lectura de archivos Excel (.xls, .xlsx)
  
  # --- Series de tiempo financieras ---
  "quantmod",     # descarga de datos financieros (Yahoo, FRED, etc.)
  "timetk",       # manejo de series temporales tidy
  "xts", "zoo",   # estructuras de datos para series de tiempo
  "PerformanceAnalytics", # m?tricas de rentabilidad y riesgo
  "tseries",      # tests estad?sticos de series financieras
  
  # --- Visualizaci?n interactiva ---
  "plotly", "highcharter",  # gr?ficos din?micos
  "scales",                 # formateo de escalas en gr?ficos
  
  # --- Optimizaci?n y portafolios ---
  "timeSeries", "fPortfolio",  # an?lisis de portafolios cl?sicos
  "caTools"                    # utilidades varias (rolling stats, etc.)
)

# ---- Instalaci?n y carga ----
install_and_load(paquetes)

# ---- Mensaje informativo ----
cat("\n??? Todas las librer?as han sido cargadas correctamente.\n")
cat("Versi?n de R:", R.Version()$version.string, "\n")
cat("Fecha de ejecuci?n:", Sys.Date(), "\n\n")



library(tidyverse)
library(lubridate)
library(readxl)
library(highcharter)
library(tidyquant)
library(timetk)
library(tibbletime)
library(quantmod)
library(PerformanceAnalytics)
library(scales)


# Tickets de acciones
symbols <- c("SPY","EFA", "IJS", "EEM","AGG")


# Precios diarios de acciones
prices <-
  getSymbols(symbols,
             src = 'yahoo',
             from = "2012-12-31",
             to = "2017-12-31",
             auto.assign = TRUE,
             warnings = FALSE) %>%
  map(~Ad(get(.))) %>%
  reduce(merge) %>%
  `colnames<-`(symbols)


head(prices)


#####################################################################
# FORMA: XTS
#####################################################################



# Precios mensuales de acciones
prices_monthly <- to.monthly(prices,
                             indexAt = "lastof",
                             OHLC = FALSE)
head(prices_monthly, 7)


# Calculo de retornos
asset_returns_xts <-
  Return.calculate(prices_monthly,
                   method = "log") %>%
  na.omit()

head(round(asset_returns_xts,3), 7)




#####################################################################
# FORMA: Tidyverse
#####################################################################


asset_returns_dplyr_byhand <- prices %>%
  to.monthly(indexAt = "lastof", OHLC = FALSE) %>%
  # convert the index to a date
  data.frame(date = index(.)) %>%
  # now remove the index because it got converted to row names
  remove_rownames() %>%
  gather(asset, prices, -date) %>%
  group_by(asset) %>%
  mutate(returns = (log(prices) - log(lag(prices)))) %>%
  select(-prices) %>%
  spread(asset, returns) %>%
  select(date, symbols)


head(asset_returns_dplyr_byhand)


# Omitir fila faltante
asset_returns_dplyr_byhand <-
  asset_returns_dplyr_byhand %>%
  na.omit()



#####################################################################
# FORMA: Tidyquant
#####################################################################



asset_returns_tq_1 <-
  prices %>%
  tk_tbl(preserve_index = TRUE,
         rename_index = "date") %>%
  gather(asset, prices, -date) %>%
  filter(asset == "SPY") %>% 
  tq_transmute(select = prices, mutate_fun = periodReturn,
               period = "monthly",
               type = "log",
               col_rename = "SPY")

asset_returns_tq_2 <-
  prices %>%
  tk_tbl(preserve_index = TRUE,
         rename_index = "date") %>%
  gather(asset, prices, -date) %>%
  filter(asset == "EFA") %>% 
  tq_transmute(select = prices, mutate_fun = periodReturn,
               period = "monthly",
               type = "log",
               col_rename = "EFA")  


asset_returns_tq_3 <-
  prices %>%
  tk_tbl(preserve_index = TRUE,
         rename_index = "date") %>%
  gather(asset, prices, -date) %>%
  filter(asset == "IJS") %>% 
  tq_transmute(select = prices, mutate_fun = periodReturn,
               period = "monthly",
               type = "log",
               col_rename = "IJS") 


asset_returns_tq_4 <-
  prices %>%
  tk_tbl(preserve_index = TRUE,
         rename_index = "date") %>%
  gather(asset, prices, -date) %>%
  filter(asset == "EEM") %>% 
  tq_transmute(select = prices, mutate_fun = periodReturn,
               period = "monthly",
               type = "log",
               col_rename = "EEM") 


asset_returns_tq_5 <-
  prices %>%
  tk_tbl(preserve_index = TRUE,
         rename_index = "date") %>%
  gather(asset, prices, -date) %>%
  filter(asset == "AGG") %>% 
  tq_transmute(select = prices, mutate_fun = periodReturn,
               period = "monthly",
               type = "log",
               col_rename = "AGG")


asset_returns_tq_builtin <-
  left_join(asset_returns_tq_1,asset_returns_tq_2, by = "date") %>% 
  left_join(. , asset_returns_tq_3, by = "date") %>% 
  left_join(. , asset_returns_tq_4, by = "date") %>%   
  left_join(. , asset_returns_tq_5, by = "date") %>% 
  slice(-1)


head(asset_returns_tq_builtin, 10)




#####################################################################
# Visualización: Highcharter
#####################################################################


highchart(type = "stock") %>%
  hc_title(text = "Monthly Log Returns") %>%
  hc_add_series(asset_returns_xts[, symbols[1]],
                name = symbols[1]) %>%
  hc_add_series(asset_returns_xts[, symbols[2]],
                name = symbols[2]) %>%
  hc_add_series(asset_returns_xts[, symbols[3]],
                name = symbols[3]) %>%
  hc_add_series(asset_returns_xts[, symbols[4]],
                name = symbols[4]) %>%
  hc_add_series(asset_returns_xts[, symbols[5]],
                name = symbols[5]) %>%
  hc_add_theme(hc_theme_flat()) %>%
  hc_navigator(enabled = FALSE) %>%
  hc_scrollbar(enabled = FALSE) %>%
  hc_exporting(enabled = TRUE) %>%
  hc_legend(enabled = TRUE)


hc_hist <- hist(asset_returns_xts[, symbols[1]],breaks = 50,plot = FALSE)
hchart(hc_hist, color = "cornflowerblue") %>%
  hc_title(text = paste(symbols[1], "Log Returns Distribution",
                        sep = " ")) %>%
  hc_add_theme(hc_theme_flat()) %>%
  hc_exporting(enabled = TRUE) %>%
  hc_legend(enabled = FALSE)


#####################################################################
# Visualización: Autoplot "ggplot"
#####################################################################

# xts
autoplot(asset_returns_xts) +
  ggtitle("Retornos mensuales de los activos") +
  xlab("Tiempo") +
  ylab("Retorno logar?tmico")


# Tidyverse
asset_returns_long <-
  asset_returns_dplyr_byhand %>%
  gather(asset, returns, -date) %>%
  group_by(asset)

head(asset_returns_long, 10)


asset_returns_long %>%
  ggplot(aes(x = returns, fill = asset)) +
  geom_histogram(alpha = 0.45, binwidth = .005) +
  ggtitle("Monthly Returns Since 2013")


# Plotly
library(plotly)

g1<-asset_returns_long %>%
  ggplot(aes(x = returns, fill = asset)) +
  geom_histogram(alpha = 0.45, binwidth = .005) +
  ggtitle("Monthly Returns Since 2013")

ggplotly(g1)


asset_returns_long %>%
  ggplot(aes(x = returns, fill = asset)) +
  geom_histogram(alpha = 0.45, binwidth = .01) +
  facet_wrap(~asset) +
  ggtitle("Monthly Returns Since 2013") +
  theme_update(plot.title = element_text(hjust = 0.5))



asset_returns_long %>%
  ggplot(aes(x = returns, colour = asset)) +
  geom_density(alpha = 1) +
  ggtitle("Monthly Returns Density Since 2013") +
  xlab("monthly returns") +
  ylab("distribution") +
  theme_update(plot.title = element_text(hjust = 0.5))


asset_returns_long %>%
  ggplot(aes(x = returns)) +
  geom_density(aes(color = asset), alpha = 1) +
  geom_histogram(aes(fill = asset), alpha = 0.45, binwidth = .01) +
  guides(fill = FALSE) +
  facet_wrap(~asset) +
  ggtitle("Monthly Returns Since 2013") +
  xlab("monthly returns") +
  ylab("distribution") +
  theme_update(plot.title = element_text(hjust = 0.5))


asset_returns_long %>%
  ggplot(aes(x = date, y = returns, color=asset)) +
  geom_line()+
  ggtitle("Monthly Returns Since 2013") +
  xlab("Date") +
  ylab("Returns") +
  theme_update(plot.title = element_text(hjust = 0.5))



#####################################################################
# Construcción de Portafolio
#####################################################################


w <- c(0.25, 0.25, 0.20, 0.20, 0.10)
tibble(w, symbols)


# Corroborar la suma de las proporciones
tibble(w, symbols) %>%
  summarise(total_weight = sum(w))

w_1 <- w[1]
w_2 <- w[2]
w_3 <- w[3]
w_4 <- w[4]
w_5 <- w[5]

asset1 <- asset_returns_xts[,1]
asset2 <- asset_returns_xts[,2]
asset3 <- asset_returns_xts[,3]
asset4 <- asset_returns_xts[,4]
asset5 <- asset_returns_xts[,5]


portfolio_returns_byhand <-
  (w_1 * asset1) +
  (w_2 * asset2) +
  (w_3 * asset3) +
  (w_4 * asset4) +
  (w_5 * asset5)

names(portfolio_returns_byhand) <- "returns"



# xts

portfolio_returns_xts_rebalanced_monthly <-
  Return.portfolio(asset_returns_xts,
                   weights = w,
                   rebalance_on = "months") %>%
  `colnames<-`("returns")
head(portfolio_returns_xts_rebalanced_monthly, 10)



highchart(type = "stock") %>%
  hc_title(text = "Portfolio Monthly Returns") %>%
  hc_add_series(portfolio_returns_xts_rebalanced_monthly$returns,
                name = "Rebalanced Monthly",
                color = "cornflowerblue") %>%
  hc_add_theme(hc_theme_flat()) %>%
  hc_navigator(enabled = FALSE) %>%
  hc_scrollbar(enabled = FALSE) %>%
  hc_legend(enabled = TRUE) %>%
  hc_exporting(enabled = TRUE)



hc_portfolio <-
  hist(portfolio_returns_xts_rebalanced_monthly$returns,
       breaks = 50,
       plot = FALSE)

hchart(hc_portfolio,
       color = "cornflowerblue",
       name = "Portfolio") %>%
  hc_title(text = "Portfolio Returns Distribution") %>%
  hc_add_theme(hc_theme_flat()) %>%
  hc_exporting(enabled = TRUE)


# Tidyverse


asset_returns_long %>%
  group_by(asset) %>%
  mutate(weights = case_when(asset == symbols[1] ~ w[1],
                             asset == symbols[2] ~ w[2],
                             asset == symbols[3] ~ w[3],
                             asset == symbols[4] ~ w[4],
                             asset == symbols[5] ~ w[5])) %>%
  head(20)



portfolio_returns_dplyr_byhand <-
  asset_returns_long %>%
  group_by(asset) %>%
  mutate(weights = case_when(asset == symbols[1] ~ w[1],
                             asset == symbols[2] ~ w[2],
                             asset == symbols[3] ~ w[3],
                             asset == symbols[4] ~ w[4],
                             asset == symbols[5] ~ w[5]),
         weighted_returns = returns * weights) %>%
  group_by(date) %>%
  summarise(returns = sum(weighted_returns))

head(portfolio_returns_dplyr_byhand, 10)



# Tidyquant


portfolio_returns_tq_rebalanced_monthly <-
  asset_returns_long %>%
  tq_portfolio(assets_col = asset,
               returns_col = returns,
               weights = w,
               col_rename = "returns",
               rebalance_on = "months")

head(portfolio_returns_tq_rebalanced_monthly, 10)


# Visualizaciones


portfolio_returns_tq_rebalanced_monthly %>%
  ggplot(aes(x = date, y = returns)) +
  geom_point(colour = "cornflowerblue")+
  xlab("date") +
  ylab("monthly return") +
  theme_update(plot.title = element_text(hjust = 0.5)) +
  ggtitle("Portfolio Returns Scatter") +
  scale_x_date(breaks = pretty_breaks(n=6))



portfolio_returns_tq_rebalanced_monthly %>%
  ggplot(aes(x = returns)) +
  geom_histogram(binwidth = .005,
                 fill = "cornflowerblue",
                 color = "cornflowerblue") +
  ggtitle("Portfolio Returns Distribution") +
  theme_update(plot.title = element_text(hjust = 0.5))


asset_returns_long %>%
  ggplot(aes(x = returns,
             fill = asset)) +
  geom_histogram(alpha = 0.15,
                 binwidth = .01) +
  geom_histogram(data = portfolio_returns_tq_rebalanced_monthly,
                 fill = "cornflowerblue",
                 binwidth = .01) +
  ggtitle("Portfolio and Asset Monthly Returns") +
  theme_update(plot.title = element_text(hjust = 0.5))



portfolio_returns_tq_rebalanced_monthly %>%
  ggplot(aes(x = returns)) +
  geom_histogram(binwidth = .01,
                 colour = "cornflowerblue",
                 fill = "cornflowerblue") +
  geom_density(alpha = 1, color = "red") +
  xlab("monthly returns") +
  ylab("distribution") +
  theme_update(plot.title = element_text(hjust = 0.5)) +
  ggtitle("Portfolio Histogram and Density")







#####################################################################
# Risk: Desviación estándar
#####################################################################


# xts

portfolio_sd_xts_builtin <-
  StdDev(asset_returns_xts, weights = w)

portfolio_sd_xts_builtin_percent <-
  round(portfolio_sd_xts_builtin * 100, 2)

portfolio_sd_xts_builtin_percent[1,1]



# Tidyverse

portfolio_sd_tidy_builtin_percent <-
  portfolio_returns_dplyr_byhand %>%
  summarise(
    sd = sd(returns),
    sd_byhand =
      sqrt(sum((returns - mean(returns))^2)/(nrow(.)-1))) %>%
  mutate(dplyr = round(sd, 4) * 100,
         dplyr_byhand = round(sd_byhand, 4) * 100)

portfolio_sd_tidy_builtin_percent %>%
  select(dplyr, dplyr_byhand)


# Tidyquant

portfolio_sd_tidyquant_builtin_percent <-
  portfolio_returns_tq_rebalanced_monthly %>%
  tq_performance(Ra = returns,
                 Rb = NULL,
                 performance_fun = table.Stats) %>%
  select(Stdev) %>%
  mutate(tq_sd = round(Stdev, 4) * 100)

portfolio_sd_tidyquant_builtin_percent


# Visualización

sd_plot <- sd(portfolio_returns_tq_rebalanced_monthly$returns)

mean_plot <- mean(portfolio_returns_tq_rebalanced_monthly$returns)

portfolio_returns_tq_rebalanced_monthly %>%
  mutate(hist_col_red =
           if_else(returns < (mean_plot - sd_plot),
                   returns, as.numeric(NA)),
         hist_col_green =
           if_else(returns > (mean_plot + sd_plot),
                   returns, as.numeric(NA)),
         hist_col_blue =
           if_else(returns > (mean_plot - sd_plot) &
                     returns < (mean_plot + sd_plot),
                   returns, as.numeric(NA))) %>%
  ggplot(aes(x = date)) +
  geom_point(aes(y = hist_col_red),
             color = "red") +
  geom_point(aes(y = hist_col_green),
             color = "green") +
  geom_point(aes(y = hist_col_blue),
             color = "blue") +
  labs(title = "Colored Scatter", y = "monthly returns") +
  scale_x_date(breaks = pretty_breaks(n = 8)) +
  theme(plot.title = element_text(hjust = 0.5))



portfolio_returns_tq_rebalanced_monthly %>%
  mutate(hist_col_red =
           if_else(returns < (mean_plot - sd_plot),
                   returns, as.numeric(NA)),
         hist_col_green =
           if_else(returns > (mean_plot + sd_plot),
                   returns, as.numeric(NA)),
         hist_col_blue =
           if_else(returns > (mean_plot - sd_plot) &
                     returns < (mean_plot + sd_plot),
                   returns, as.numeric(NA))) %>%
  ggplot(aes(x = date)) +
  geom_point(aes(y = hist_col_red),
             color = "red") +
  geom_point(aes(y = hist_col_green),
             color = "green") +
  geom_point(aes(y = hist_col_blue),
             color = "blue") +
  geom_hline(yintercept = (mean_plot + sd_plot),
             color = "purple",
             linetype = "dotted") +
  geom_hline(yintercept = (mean_plot-sd_plot),
             color = "purple",
             linetype = "dotted") +
  labs(title = "Colored Scatter with Line", y = "monthly returns") +
  scale_x_date(breaks = pretty_breaks(n = 8)) +
  theme(plot.title = element_text(hjust = 0.5))





asset_returns_long %>%
  group_by(asset) %>%
  summarise(expected_return = mean(returns),
            stand_dev = sd(returns)) %>%
  add_row(asset = "Portfolio",
          stand_dev =
            sd(portfolio_returns_tq_rebalanced_monthly$returns),
          expected_return =
            mean(portfolio_returns_tq_rebalanced_monthly$returns)) %>%
  ggplot(aes(x = stand_dev,
             y = expected_return,
             color = asset)) +
  geom_point(size = 2) +
  geom_text(
    aes(x =
          sd(portfolio_returns_tq_rebalanced_monthly$returns) * 1.11,
        y =
          mean(portfolio_returns_tq_rebalanced_monthly$returns),
        label = "Portfolio")) +
  ylab("expected return") +
  xlab("standard deviation") +
  ggtitle("Expected Monthly Returns versus Risk") +
  scale_y_continuous(labels = function(x){ paste0(x, "%")}) +
  theme_update(plot.title = element_text(hjust = 0.5))


#####################################################################
# Risk: Desviación estándar (movil)
#####################################################################

# xts

window <- 24
port_rolling_sd_xts <-
  rollapply(portfolio_returns_xts_rebalanced_monthly,
            FUN = sd,
            width = window) %>%
  na.omit() %>%
  `colnames<-`("rolling_sd")

tail(port_rolling_sd_xts, 6)


port_rolling_sd_xts_hc <-
  round(port_rolling_sd_xts, 4) * 100

highchart(type = "stock") %>%
  hc_title(text = "24-Month Rolling Volatility") %>%
  hc_add_series(port_rolling_sd_xts_hc,
                color = "cornflowerblue") %>%
  hc_add_theme(hc_theme_flat()) %>%
  hc_yAxis(
    labels = list(format = "{value}%"),
    opposite = FALSE) %>%
  hc_navigator(enabled = FALSE) %>%
  hc_scrollbar(enabled = FALSE) %>%
  hc_exporting(enabled= TRUE) %>%
  hc_legend(enabled = TRUE)



# Tidyverse


port_rolling_sd_tidy_does_not_work <-
  portfolio_returns_dplyr_byhand %>%
  mutate(rolling_sd = rollapply(returns,
                                FUN = sd,
                                width = window,
                                fill = NA)) %>%
  select(date, rolling_sd) %>%
  na.omit()

tail(port_rolling_sd_tidy_does_not_work, 6)


port_rolling_sd_tq <-
  portfolio_returns_tq_rebalanced_monthly %>%
  tq_mutate(mutate_fun = rollapply,
            width = window,
            FUN = sd,
            col_rename = "rolling_sd") %>%
  select(date, rolling_sd) %>%
  na.omit()  

port_rolling_sd_tq %>%
  ggplot(aes(x = date)) +
  geom_line(aes(y = rolling_sd), color = "cornflowerblue") +
  scale_y_continuous(labels = scales::percent) +
  scale_x_date(breaks = pretty_breaks(n = 8)) +
  labs(title = "Rolling Standard Deviation", y = "") +
  theme(plot.title = element_text(hjust = 0.5))



#####################################################################
# Skewness: Asimetría
#####################################################################

# xts

skew_xts <-
  skewness(portfolio_returns_xts_rebalanced_monthly$returns)
skew_xts

# Tidyverse

skew_tidy <-
  portfolio_returns_tq_rebalanced_monthly %>%
  summarise(skew_builtin = skewness(returns))
skew_tidy


# Visualización

portfolio_density_plot <-
  portfolio_returns_tq_rebalanced_monthly %>%
  ggplot(aes(x = returns)) +
  stat_density(geom = "line",
               alpha = 1,
               colour = "cornflowerblue")

shaded_area_data <-
  ggplot_build(portfolio_density_plot)$data[[1]] %>%
  filter(x <
           mean(portfolio_returns_tq_rebalanced_monthly$returns))

portfolio_density_plot_shaded <-
  portfolio_density_plot +
  geom_area(data = shaded_area_data,
            aes(x = x, y = y),
            fill="pink",
            alpha = 0.5)

portfolio_density_plot_shaded



portfolio_density_plot_shaded <-
  portfolio_density_plot +
  geom_area(data = shaded_area_data,
            aes(x = x, y = y),
            fill="pink",
            alpha = 0.5)
median <-
  median(portfolio_returns_tq_rebalanced_monthly$returns)

mean <-
  mean(portfolio_returns_tq_rebalanced_monthly$returns)

median_line_data <-
  ggplot_build(portfolio_density_plot)$data[[1]] %>%
  filter(x <= median)

portfolio_density_plot_shaded +
  geom_segment(data = shaded_area_data,
               aes(x = mean, y = 0, xend = mean, yend = density), 
               color = "red", linetype = "dotted") +
  annotate(geom = "text",
           x = mean, y = 5, label = "mean",  color = "red",
           fontface = "plain", angle = 90, alpha = .8, vjust = -1.75) +
  geom_segment(data = median_line_data,
               aes(x = median, y = 0, xend = median, yend = density),
               color = "black",  linetype = "dotted") +
  annotate(geom = "text",
           x = median, y = 5,   label = "median",
           fontface = "plain", angle = 90, alpha = .8,   vjust = 1.75) +
  ggtitle("Density Plot Illustrating Skewness")



#####################################################################
# Kurtosis: Curtosis
#####################################################################


# xts

kurt_xts <-
  kurtosis(portfolio_returns_xts_rebalanced_monthly$returns)
kurt_xts



# Tidyverse

kurt_tidy <-
  portfolio_returns_tq_rebalanced_monthly %>%
  summarise(
    kurt_builtin = kurtosis(returns))
kurt_tidy



#####################################################################
# VaR: Valor en Riesgo
#####################################################################


library(quantmod)
library(PerformanceAnalytics)

capital_invertido <- 100000  # Cambia este valor seg?n tu presupuesto

#########Fecha inicial de descarga de datos
maxDate = "2000-01-01"


#Serie a descargar
tick<-"AMZN"


#Obtener la serie de precios desde Yahoo Finance
prices <- Ad(getSymbols(tick, auto.assign = FALSE, from=maxDate))
plot(prices)
View(prices)



#Calcular retornos
rets <- dailyReturn(prices)
plot(rets)
hist(rets)


library(tseries)
jarque.bera.test(rets)


#Calcular VaR y CVaR
VaR(rets,p=0.95,method = "historical")
quantile(rets,0.05)

VaR(rets,p=0.99,method = "gaussian")
VaR(rets, p = 0.99, method = "historical")

ES(rets,p=0.99,method = "gaussian")
ES(rets, p = 0.99, method = "historical")


#Series que conforman el portafolio
tickers<- c("MSFT", "AAPL", "AMZN")

#Definir pesos del portafolio
weights<-c(0.5,0.1,0.4)


#Obtener series de precios del portafolio
getSymbols(tickers, from=maxDate)
View(AAPL)


#Crear el portafolio
Port.prices <- na.omit(merge(Ad(MSFT),Ad(AAPL), Ad(AMZN)))
colnames(Port.prices)<-tickers
View(Port.prices)
plot(Port.prices)

#Retornos del portafolio
Port.returns <- ROC(Port.prices,type="discrete")[-1]
colnames(Port.returns)<-tickers
View(Port.returns)
plot(Port.returns)

VaR(Port.returns,p=0.95, weights = weights, portfolio_method = "component", method = "historical")
ES(Port.returns,p=0.95, weights = weights, portfolio_method = "component", method = "historical")


#Calcular VaR Individual
VaR.Hist<- VaR(Port.returns,p=0.95, weights = NULL, portfolio_method = "single", method = "historical")
VaR.Gaus<- VaR(Port.returns,p=0.95, weights = NULL, portfolio_method = "single", method = "gaussian")
VaR.Mod<- VaR(Port.returns,p=0.95, weights = NULL, portfolio_method = "single", method = "modified")


#Guardar datos
All.VaR<-data.frame(rbind(VaR.Hist,VaR.Gaus,VaR.Mod))
rownames(All.VaR)<-c("Hist","Gaus","Mod")
All.VaR


#Calcular VaR Portfolio
Port.VaR.Hist<- VaR(Port.returns,p=0.95, weights = weights, portfolio_method = "component", method = "historical")$hVaR
Port.VaR.Gaus<- VaR(Port.returns,p=0.95, weights = weights, portfolio_method = "component", method = "gaussian")$VaR
Port.VaR.Mod<- VaR(Port.returns,p=0.95, weights = weights, portfolio_method = "component", method = "modified")$MVaR
All.VaR$Portafolio<-c(Port.VaR.Hist,Port.VaR.Gaus,Port.VaR.Mod)
All.VaR<-abs(All.VaR)
All.VaR$Type<-c("Hist","Gaus","Mod")
All.VaR


VaR.Hist <- VaR(Port.returns, p=0.95, weights = NULL, portfolio_method = "single", method = "historical")
VaR.Gaus <- VaR(Port.returns, p=0.95, weights = NULL, portfolio_method = "single", method = "gaussian")
VaR.Mod  <- VaR(Port.returns, p=0.95, weights = NULL, portfolio_method = "single", method = "modified")

# Consolidar los tres m?todos en una tabla
All.VaR <- data.frame(rbind(VaR.Hist, VaR.Gaus, VaR.Mod))
rownames(All.VaR) <- c("Hist", "Gaus", "Mod")

# Calcular VaR del portafolio
Port.VaR.Hist <- VaR(Port.returns, p=0.95, weights = weights, portfolio_method = "component", method = "historical")$hVaR
Port.VaR.Gaus <- VaR(Port.returns, p=0.95, weights = weights, portfolio_method = "component", method = "gaussian")$VaR
Port.VaR.Mod  <- VaR(Port.returns, p=0.95, weights = weights, portfolio_method = "component", method = "modified")$MVaR

# Agregar el VaR del portafolio a la tabla
All.VaR$Portafolio <- c(Port.VaR.Hist, Port.VaR.Gaus, Port.VaR.Mod)

# Valor absoluto para evitar n?meros negativos
All.VaR <- abs(All.VaR)

# Agregar columna de tipo de m?todo
All.VaR$Type <- c("Hist", "Gaus", "Mod")

# Calcular el CVaR (Expected Shortfall) del portafolio
Port.CVaR.Hist <- ES(Port.returns, p=0.95, weights = weights, portfolio_method = "component", method = "historical")$ES
Port.CVaR.Gaus <- ES(Port.returns, p=0.95, weights = weights, portfolio_method = "component", method = "gaussian")$ES
Port.CVaR.Mod  <- ES(Port.returns, p=0.95, weights = weights, portfolio_method = "component", method = "modified")$ES

# Agregar el CVaR del portafolio
All.VaR$Port_CVaR <- c(Port.CVaR.Hist, Port.CVaR.Gaus, Port.CVaR.Mod)

# Incorporar valores monetarios (en USD)
All.VaR$VaR_USD   <- All.VaR$Portafolio * capital_invertido
All.VaR$CVaR_USD  <- All.VaR$Port_CVaR * capital_invertido

# Reordenar columnas para mejor lectura
All.VaR <- All.VaR[, c("Type", "Portafolio", "Port_CVaR", "VaR_USD", "CVaR_USD")]

# Mostrar resultados
print(All.VaR)


#Base para gráfico
library(reshape2)
library(ggplot2)
plotVaR<-melt(All.VaR,variable.name = "Ticker", value.name = "VaR")
g1<-ggplot(plotVaR,aes(x=Type,y=VaR, fill=Ticker))+
  geom_bar(stat="identity", position = "dodge") 
g1


############################################################################
#Simulación Monte Carlo para el VaR de una acción
#Instalar librerias
library(quantmod)
#library(tidyquant)
library(xts)
#library(rvest)
library(tidyverse)
#library(stringr)
#library(forcats)
#library(lubridate)
#library(plotly)
library(dplyr)
#library(PerformanceAnalytics)
#Simulamos un año bursatil
periodos <- 252
periodos <- periodos - 1
#descargamos los stocks
getSymbols("TSLA", from = '2015-01-01', to = "2022-01-06", warnings = FALSE, auto.assign = TRUE)
TSLA_adj <- TSLA$TSLA.Adjusted
TSLA_log_returns <- dailyReturn(Ad(TSLA), type="log")
# Creamos la función
gbm_sim <- function(periodos, close_prices, vector_returns) {
  # estimadores de mu y sigma
  mu <- mean(vector_returns)
  sig <- sd(vector_returns)
  fin <- length(vector_returns)
  ini <- fin - periodos
  # simulacion
  sim_actual_values <- TSLA$TSLA.Close[ini]
  S <-  vector(mode="numeric", length=periodos) # aqui vamos guardando los valores
  S[1] <- sim_actual_values
  for (t in c(2:periodos) ) {
    new_S <- S[t-1] * exp( (mu-(0.5*sig^2)) + sig * rnorm(1)   )
    S[t] <- new_S
  } 
  return(S)
}
#Ahora simulamos 1000 realidades distintas
# AHora podemos simular varias veces y plotear:
n_sims = 1000
n_periods = 252
sims <- matrix(NA, ncol=n_sims+1, nrow=n_periods)
for (i in 1:n_sims) {
  values <-  gbm_sim(periodos = 252, close_prices =  TSLA$TSLA.Adjusted, vector_returns = TSLA_log_returns)
  sims[, i] <- values
}
sims[, n_sims+1] <- 1:n_periods
# Seteo del plot
plot(sims[, n_sims+1], sims[,1], type="l",
     xlab="tiempo", ylab="W(t)", ylim=c(0, 2000))
colors = rainbow(n_sims)
# add lines
for ( i in 1:n_sims) {
  lines(sims[, n_sims+1], sims[,i], type="l", col=colors[i])
}
# VALUE AT RISK 
# En sims, tenemos los PRECIOS simulados. Necesitamos las rentabilidades.
# Tenemos que convertir, cada columna de sims, en Rentabilidades.
returns_gbm <- apply( sims[,c(1:n_sims)], 2, Delt)
# Histograma de todas esas rentabilidades
hist(returns_gbm, 40)
# Porcentil 5 -- VAR al  99% y 95%
quantile(returns_gbm, c(0.05, 0.01), na.rm=TRUE) 
# Histograma de todas esas rentabilidades
hist(returns_gbm, 40)
abline(v=quantile(returns_gbm, c(0.05), na.rm=TRUE) )


#####################################################################
# Markowitz
#####################################################################


#Librerías
library("quantmod")
library("timeSeries")
library("fPortfolio")
library("caTools")
library("dplyr")
library("PerformanceAnalytics")
library("ggplot2")


###########################################################
###################### PASOS PREVIOS ######################
###########################################################


#Vector de TICKERS
tickers<-c("SPY","EFA", "IJS", "EEM","AGG")


#Extrayendo la data
PrecPort<- NULL
for (Ticker in tickers)
  PrecPort<-cbind(PrecPort, getSymbols(Ticker, from= '2019-01-01', auto.assign=FALSE)[,4])
PrecPort 


#Renombrando los encabezados de las columnas
colnames(PrecPort)<-tickers


#Calculando los retornos
RetPort <- na.omit(ROC(PrecPort, type="discrete"))
RetPort


#Convirtiendo los retornos en series de tiempo
RetPort <- as.timeSeries(RetPort)
RetPort




###############################################################################
###################### FRONTERA Y PORTAFOLIOS EFICIENTES ######################
###############################################################################


#Calculando la frontera eficiente
fronteraEff <- portfolioFrontier(RetPort, constraints= "LongOnly",)
#Graficando la frontera
#En el gráfico, se pueden incorporar los siguientes elementos:
# 1: Frontera Eficiente
# 2: El portafolio con la mínima varianza global
# 3: Línea tangente al portafolio
# 4: Riesgo y retorno de cada activo
# 5: Portafolio con activos del mismo peso
# 6: Fronteras de dos activos
# 7: Portafolios de Monte Carlo
# 8: Ratio de Sharpe


plot(fronteraEff,c(1,2,3))
plot(fronteraEff)

#Riesgos y Retornos de la frontera
Riesgo_Retorno <- frontierPoints(fronteraEff)

library(ggplot2)
library(reshape2)
#Matrices de correlación y covarianza
MatrizCorr<-cor(RetPort)
MatrizCov<-cov(RetPort)
MatrizCov
MatrizCorr

MatrizCorr_melt <- melt(MatrizCorr)

ggplot(data = MatrizCorr_melt, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                       midpoint = 0, limit = c(-1, 1), name = "Correlaci?n") +
  geom_text(aes(label = round(value, 2)), color = "black", size = 4) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(title = "Matriz de Correlaci?n entre Activos",
       x = "Activo", y = "Activo")


#Pesos en las fronteras eficientes
fronteraPesos<-getWeights(fronteraEff)
colnames(fronteraPesos)<-tickers
barplot(t(fronteraPesos), main="Pesos de los activos en la Frontera Eficiente",col=cm.colors(ncol(fronteraPesos)+2), legend=colnames(fronteraPesos))


#Puntos interesantes:
#Varianza mínima global
VMG<-minvariancePortfolio(RetPort, spec=portfolioSpec(), constraints="LongOnly")
VMG

#Reporte de los pesos asignados:
VMG_Pesos<-getWeights(VMG)
DF_VMG_Pesos<-data.frame(VMG_Pesos)
acciones<-colnames(fronteraPesos)
ggplot(data=DF_VMG_Pesos,aes(x=acciones,y=VMG_Pesos,fill=acciones))+
  geom_bar(stat="identity",position=position_dodge(),colour="black")+
  geom_text(aes(label=sprintf("%.02f %%",VMG_Pesos*100)),
            position=position_dodge(width=0.9),vjust=-0.25,check_overlap=TRUE)+
  ggtitle("Pesos de las acciones del portafolio de varianza minima global")+
  theme(plot.title = element_text(hjust=0.5))+
  labs(x="Acciones",y="Pesos (%)")

