library(quantmod)


getSymbols("ES=F", src = "yahoo")

df <- `ES=F`
View(df)

df <- df[complete.cases(df),]

View(df)


library(dplyr)
library(glue)
library(highcharter)
library(purrr)
library(quantmod)
library(readr)
library(reticulate)
library(stringr)

input <- list(
  "symbols" = "AAPL", 
  "market" = "SPY", 
  "frequency" = "D1",
  "start_datetime" = "1970-01-01",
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

source(here::here("./R/functions.R"))

# How many bars to keep for charting. The higher the number, the longer the load
bars <- 1250L

options(highcharter.lang = list(thousandsSep = ","))
options(highcharter.global = list(useUTC = FALSE, timezoneOffset = 1))

# Extend chart to right by how much?
expand_right <- 20L

# Set parameters for python scripts
py$params <- r_to_py(input)

# Get instrument details
source_python(here::here("./py/get_instruments.py"))

# Get instrument description
description <- instruments$description[instruments$symbol == input$symbols]

exchange <- instruments$exchange[instruments$symbol == input$symbols]

# Get OHLC + calcs
source_python(here::here("./py/get_ohlc.py"))

ohlc <- xts::xts(
  x = ohlc[,-1],
  order.by = ohlc$datetime,
  tz = "America/New_York"
)

ohlc <- tail(ohlc, n = bars)

# Create null series to pad right side of chart
null_series <- xts(x = 1:expand_right, order.by = Sys.Date() + 1:expand_right)
null_series[,1] <- NA_integer_

annotations <- readr::read_csv(
  file = here::here("./data/annotations.csv"), 
  col_types = cols(
    symbol = col_character(),
    visibility = col_logical(),
    type = col_character(),
    labelOptions.accessibility.description = col_logical(),
    labelOptions.align = col_character(),
    labelOptions.allowOverlap = col_logical(),
    labelOptions.backgroundColor = col_character(),
    labelOptions.borderColor = col_character(),
    labelOptions.borderRadius = col_double(),
    labelOptions.borderWidth = col_double(),
    labelOptions.className = col_character(),
    labelOptions.crop = col_logical(),
    labelOptions.distance = col_logical(),
    labelOptions.format = col_logical(),
    labelOptions.formatter = col_logical(),
    labelOptions.includeInDataExport = col_logical(),
    labelOptions.overflow = col_character(),
    labelOptions.padding = col_double(),
    labelOptions.shadow = col_logical(),
    labelOptions.shape = col_character(),
    labelOptions.style = col_logical(),
    labelOptions.text = col_logical(),
    labelOptions.useHTML = col_logical(),
    labelOptions.verticalAlign = col_character(),
    labelOptions.x = col_double(),
    labelOptions.y = col_double(),
    shapeOptions.dashStyle = col_character(),
    shapeOptions.fill = col_character(),
    shapeOptions.height = col_logical(),
    shapeOptions.r = col_double(),
    shapeOptions.ry = col_logical(),
    shapeOptions.snap = col_double(),
    shapeOptions.src = col_logical(),
    shapeOptions.stroke = col_character(),
    shapeOptions.strokeWidth = col_double(),
    shapeOptions.type = col_character(),
    shapeOptions.width = col_logical(),
    shapeOptions.xAxis = col_logical(),
    shapeOptions.yAxis = col_logical(),
    typeOptions.type = col_character(),
    typeOptions.line.fill = col_character(),
    typeOptions.points.1.controlPoint = col_logical(),
    typeOptions.points.1.x = col_datetime(format = "%Y-%m-%d %H:%M"),
    typeOptions.points.1.y = col_double(),
    typeOptions.points.2.controlPoint = col_logical(),
    typeOptions.points.2.x = col_datetime(format = "%Y-%m-%d %H:%M"),
    typeOptions.points.2.y = col_double(),
    typeOptions.xAxis = col_double(),
    typeOptions.yAxis = col_double()
  )
)

annotations <- dplyr::filter(
  annotations, 
  symbol == input$symbols, 
  type == "infinityLine"
)

infinity_lines <- purrr::map(.x = 1:nrow(annotations), 
                             .f = ~ build_hc_infinityLine(annotations[.x,]))

label_options <- build_hc_label_options()

labels <- read_csv(
  file = here::here("./data/labels.csv"), 
  col_types = cols(
    symbol = col_character(),
    visibility = col_logical(),
    accessibility.description = col_character(),
    align = col_character(),
    allowOverlap = col_logical(),
    backgroundColor = col_character(),
    borderColor = col_character(),
    borderRadius = col_double(),
    borderWidth = col_double(),
    className = col_character(),
    crop = col_logical(),
    distance = col_double(),
    format = col_logical(),
    formatter = col_logical(),
    includeInDataExport = col_logical(),
    overflow = col_character(),
    padding = col_double(),
    point.x = col_datetime(format = "%Y-%m-%d %H:%M"),
    point.xAxis = col_double(),
    point.y = col_double(),
    point.yAxis = col_double(),
    shadow = col_logical(),
    shape = col_character(),
    text = col_character(),
    useHTML = col_logical(),
    verticalAlign = col_character(),
    x = col_double(),
    y = col_double()
  )
)

labels <- mutate(
  labels, 
  point.x = lubridate::force_tz(point.x, tzone = "America/Chicago"))

labels <- filter(
  labels, 
  symbol == input$symbols, 
  str_detect(visibility, input$frequency) | is.na(visibility)
)

labels <- map(.x = 1:nrow(labels), 
              .f = ~ build_hc_labels(labels[.x,]))

hc <- highchart(type = "stock", theme = hc_theme_elementary()) %>% 
  build_hc_title(text = instruments$symbol) %>% 
  build_hc_subtitle(
    text = glue(
      "{instruments$description} - {instruments$exchange} ({input$frequency})"
    )) %>% 
  build_hc_caption(
    text = glue(
      "Last Update: {format(last(index(ohlc)), format = '%F %T %Z')}"
    )) %>% 
  build_hc_credits(
    text = "@timtrice", 
    href = "https://timtrice.substack.com/") %>% 
  build_hc_rangeSelector() %>% 
  build_hc_exporting() %>% 
  build_hc_tooltip() %>% 
  hc_add_dependency(name = "modules/annotations-advanced.js") %>% 
  # OHLC (yAxis 0)
  hc_add_yAxis(title = list(text = instruments$symbol), 
               relative = 4,
               labels = list(
                 align = "left", 
                 format = "${value}"
               )) %>% 
  # Volume (yAxis 1)
  hc_add_yAxis(title = list(text = "Volume"), 
               relative = 1,
               labels = list(
                 align = "left"
               ), 
               # maxPadding = 0, 
               # offset = 0, 
               resize = list(enabled = TRUE), 
               title = list(text = "Volume")) %>% 
  # TRS (yAxis 2)
  hc_add_yAxis(labels = list(align = "left"), 
               margin = 0, 
               maxPadding = 0, 
               minPadding = 0, 
               offset = 0, 
               plotLines = list(
                 list(
                   value = 0.25, 
                   width = 1, 
                   color = "#00FF00"
                 ),
                 list(
                   value = 0, 
                   width = 2, 
                   color = "#000000"
                 ),
                 list(
                   value = -0.25, 
                   width = 1, 
                   color = "#FF0000"
                 )
               ), 
               softMax = 0.25, 
               softMin = -0.25, 
               relative = 1, 
               resize = list(enabled = TRUE), 
               title = list(text = "TRS")) %>% 
  # TRV (yAxis 2)
  hc_add_yAxis(labels = list(align = "left"), 
               margin = 0, 
               maxPadding = 0, 
               minPadding = 0, 
               offset = 0, 
               plotLines = list(
                 list(
                   value = 0.1, 
                   width = 1, 
                   color = "#00FF00"
                 ),
                 list(
                   value = 0, 
                   width = 2, 
                   color = "#000000"
                 ),
                 list(
                   value = -0.1, 
                   width = 1, 
                   color = "#FF0000"
                 )
               ), 
               relative = 1, 
               resize = list(enabled = TRUE), 
               softMax = 0.1, 
               softMin = -0.1, 
               title = list(text = "TRV"))

hc <- 
  hc %>% 
  # OHLC data
  hc_add_series(data = ohlc, 
                color = "#000000", 
                dataGrouping = list(enabled = FALSE), 
                id = "ohlc", 
                name = instruments$symbol, 
                tooltip = list(
                  valueDecimals = 2, 
                  valuePrefix = "$"
                ), 
                upColor = "#FFFFFF", 
                yAxis = 0) %>% 
  # Dummy series to pad chart to the right
  hc_add_series(data = null_series, 
                showInLegend = FALSE, 
                dataGrouping = list(enabled = FALSE)
  ) %>% 
  # EMA (9)
  hc_add_series(data = EMA(Cl(ohlc), n = input$ema_fast_n), 
                color = "#0000FF",
                dataGrouping = list(enabled = FALSE),
                id = "c_ema_f",
                lineWidth = 1,
                marker = list(
                  enabled = FALSE, 
                  radius = 0
                ),
                name = "EMA(9)", 
                states = list(hover = list(enabled = FALSE)), 
                tooltip = list(
                  valueDecimals = 2, 
                  valuePrefix = "$"
                ), 
                type = "line",
                yAxis = 0) %>%
  # EMA (21)
  hc_add_series(data = EMA(Cl(ohlc), n = input$ema_slow_n), 
                color = "#FF0000",
                dataGrouping = list(enabled = FALSE),
                id = "c_ema_s",
                lineWidth = 1,
                marker = list(
                  enabled = FALSE, 
                  radius = 0
                ),
                name = "EMA(21)", 
                states = list(hover = list(enabled = FALSE)), 
                tooltip = list(
                  valueDecimals = 2, 
                  valuePrefix = "$"
                ), 
                type = "line",
                yAxis = 0) %>%
  # Volume
  hc_add_series(data = ohlc$volume, 
                color = "#89CFF0", 
                dataGrouping = list(enabled = FALSE), 
                id = "volume", 
                marker = list(
                  enabled = FALSE, 
                  radius = 0
                ),
                name = "Volume", 
                states = list(hover = list(enabled = FALSE)), 
                type = "column", 
                yAxis = 1) %>% 
  # VSMA
  hc_add_series(data = ohlc$vsma, 
                color = "#FF0000", 
                dataGrouping = list(enabled = FALSE), 
                id = "vsma", 
                lineWidth = 1, 
                marker = list(
                  enabled = FALSE, 
                  radius = 0
                ),
                name = "VSMA", 
                states = list(hover = list(enabled = FALSE)), 
                type = "line", 
                yAxis = 1)

hc <- 
  hc %>% 
  hc_add_series(data = EMA(ohlc$trs, n = input$trs_fast_n), 
                color = "#FF0000",
                dataGrouping = list(enabled = FALSE),
                id = "trs_ema_f",
                lineWidth = 1,
                marker = list(
                  enabled = FALSE, 
                  radius = 0
                ),
                name = "TRS EMA(9)", 
                states = list(hover = list(enabled = FALSE)), 
                tooltip = list(
                  valueDecimals = 2
                ), 
                type = "line",
                yAxis = 2) %>% 
  hc_add_series(data = EMA(ohlc$trs, n = input$trs_slow_n), 
                color = "#0000FF",
                dataGrouping = list(enabled = FALSE),
                id = "trs_ema_s",
                lineWidth = 1,
                marker = list(
                  enabled = FALSE, 
                  radius = 0
                ),
                name = "TRS EMA(21)", 
                states = list(hover = list(enabled = FALSE)), 
                tooltip = list(
                  valueDecimals = 2
                ), 
                type = "line",
                yAxis = 2) %>% 
  hc_add_series(data = EMA(ohlc$trv, n = input$trv_fast_n), 
                color = "#FF0000",
                dataGrouping = list(enabled = FALSE),
                id = "trv_ema_f",
                lineWidth = 1,
                marker = list(
                  enabled = FALSE, 
                  radius = 0
                ),
                name = "TRV EMA(9)", 
                states = list(hover = list(enabled = FALSE)), 
                tooltip = list(
                  valueDecimals = 2
                ), 
                type = "line",
                yAxis = 3) %>% 
  hc_add_series(data = EMA(ohlc$trv, n = input$trv_slow_n), 
                color = "#0000FF",
                dataGrouping = list(enabled = FALSE),
                id = "trv_ema_s",
                lineWidth = 1,
                marker = list(
                  enabled = FALSE, 
                  radius = 0
                ),
                name = "TRV EMA(21)", 
                states = list(hover = list(enabled = FALSE)), 
                tooltip = list(
                  valueDecimals = 2
                ), 
                type = "line",
                yAxis = 3)

hc <- 
  hc %>% 
  hc_add_annotations(infinity_lines) %>% 
  hc_add_annotation(labels = labels)

hc
