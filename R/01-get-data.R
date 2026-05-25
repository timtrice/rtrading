##----libraries-----------------------------------------------------------------
library(dplyr)
library(lubridate)
library(purrr)
library(reticulate)
library(tidyquant)
library(tidyr)

##----settings------------------------------------------------------------------
args <- list(
  symbols = NA_character_, 
  start_datetime = "1970-01-01",
  end_datetime = Sys.Date(),
  frequency = "D1"
)

##----sp500---------------------------------------------------------------------
sp500 <- tq_index("SP500")

##----get-data------------------------------------------------------------------
# We're limited by TDA API to 120 requests per minute. 

n <- length(sp500$symbol)

pb <- progress::progress_bar$new(
  format = "[:bar] :current/:total (:percent)", 
  total = n)

# Loop through all tickers and collapse into a single data frame
ohlc <- purrr::map2(
  .x = sp500$symbol, 
  .y = seq_along(sp500$symbol), 
  .f = function(x, y) {
    
    pb$tick()
    
    if (x == "BRK-B") x <- "BRK.B"
    if (x == "BF-B") x <- "BF.B"
    
    args$symbols <- x
    
    # Get instruments
    py$args <- r_to_py(args)
    
    results <- tryCatch({
      # Get OHLCV data
      expr = source_python(here::here("./py/get_ohlc.py"))
    }, 
    warning = function(w) {
      print(w)
    }, 
    error = function(e) {
      print(e)
    }, 
    finally = {
      
      if (y < n) Sys.sleep(0.5)
      
      return(ohlc)
    }
    )
  }
)

# Are all elements of ohlc a dataframe?
if (!all(map_lgl(.x = ohlc, .f = is.data.frame))) {
  sp500[which(!map_lgl(.x = ohlc, .f = is.data.frame)),]
  stop("List does not contain all dataframes")
}

if (!all(map_int(.x = ohlc, .f = length) == 7L)) {
  missing <- which(map_int(.x = ohlc, .f = length) != 7)
  sp500[missing,]
  stop("Not all dataframe lengths are the same.")
}

stop("You need to fix the time issues of the stocks below")

# Use quantmod as backup. Not a fan of this as it's only daily but it's the 
# best backup option. Problem is that this dataset gets updated very late so 
# could have mismatched end dates.
for (m in missing) {
  sym <- sp500$symbol[m]
  getSymbols(sym, from = args$start_datetime, to = args$end_datetime)
  df <- get(sym)
  df <- fortify.zoo(df, names = "datetime")
  names(df) <- c("datetime", "open", "high", "low", "close", "volume", "adjusted")
  df$datetime <- as.numeric(as.POSIXct(df$datetime)) * 1000
  df <- select(df, open:volume, datetime)
  df$symbol <- sym
  ohlc[[m]] <- df
}

# SPGI seems to have a lot of NA rows which align with holidays. Relucatant to 
# do this but it seems consistent so going to fix.
ohlc[[70]] <- filter(ohlc[[70]], open != "NaN")

ohlc <- bind_rows(ohlc)

##----save-data-----------------------------------------------------------------
readr::write_csv(ohlc, here::here("./data/ohlc.csv"))
