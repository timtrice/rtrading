##----params--------------------------------------------------------------------
params <- list(
  "watchlist" = "ETFs", 
  "symbols" = NA_character_, 
  "market" = "SPY", 
  "frequency" = "D1",
  "start_datetime" = Sys.Date() - lubridate::years(1),
  "end_datetime" = Sys.Date(),
  "atr_n" = 10L, 
  "vsma_n" = 10L, 
  "ema_fast_n" = 9L, 
  "ema_slow_n" = 21L,
  "trs_fast_n" = 9L, 
  "trs_slow_n" = 21L,
  "trv_fast_n" = 9L, 
  "trv_slow_n" = 21L
)

##----libraries-----------------------------------------------------------------
library(dplyr)
library(ggplot2)
library(ggrepel)
library(glue)
library(highcharter)
library(reticulate)
library(purrr)
library(tibble)
library(tidyr)

##----functions-----------------------------------------------------------------
source(here::here("./R/functions.R"))

##----data----------------------------------------------------------------------
# Load all watchlists
source_python(here::here("./py/get_watchlists.py"))

# Extract symbols from watchlist in question
params$symbols <- 
  watchlists$instrument.symbol[watchlists$name == params$watchlist]

# Get instruments
py$args <- r_to_py(params)

source_python(here::here("./py/get_instruments.py"))

# Get OHLCV data
source_python(here::here("./py/get_ohlc.py"))

# Get last row of each symbol
last_row <- 
  ohlc %>% 
  group_by(symbol) %>% 
  slice_tail(n = 1L)

df_tpc <- build_matrix(last_row, "tpc")

df_tvc <- build_matrix(last_row, "tvc")

last_observation <- max(ohlc$datetime)

# Format a subttitle for all plots showing the date (if weekly or daily) and 
# time (if intraday) along with the frequency.
if (!(params$frequency %in% c("W1", "D1"))) {
  subtitle <- glue(
    "{format(last_observation, format = '%F %T %Z', tz = 'America/New_York')}", 
    " ", 
    "({params$frequency})"
  )
} else {
  subtitle <- glue(
    "{format(last_observation, format = '%F')} ({params$frequency})"
  )
}

##----trs-matrix----------------------------------------------------------------
df_tpc %>% 
  ggplot(aes(x = symbol, y = symbol2, fill = tpc)) + 
  geom_tile() + 
  geom_text(aes(label = round(tpc, digits = 2))) + 
  scale_fill_gradientn(
    colors = c("darkred", "white", "darkgreen"), 
    values = c(0, 0.5, 1)
  ) + 
  labs(
    title = glue("Relative Strength - {params$watchlist}"), 
    subtitle = subtitle,
    caption = "Tim Trice (https://stockhunter.substack.com/)",
    x = "", 
    y = ""
  ) + 
  theme_bw() + 
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
    legend.position = "none"
  )
