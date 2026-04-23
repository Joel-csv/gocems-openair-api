library(plumber)
library(httr)
library(jsonlite)
library(data.table)
library(openair)
library(grDevices)
library(memoise)
library(cachem)

# =====================================================
# GLOBAL CACHE (10 minutes)
# =====================================================
cache <- cachem::cache_disk("api_cache", max_age = 600)

# =====================================================
# CORS FILTER
# =====================================================
#* @filter cors
function(req, res) {
  res$setHeader("Access-Control-Allow-Origin", "*")
  res$setHeader("Access-Control-Allow-Methods", "GET, POST, PUT, DELETE, OPTIONS")
  res$setHeader("Access-Control-Allow-Headers", "Content-Type, Authorization, Tocken")
  
  if (req$REQUEST_METHOD == "OPTIONS") {
    res$status <- 200
    return(list(status = "OK"))
  } else {
    plumber::forward()
  }
}

# =====================================================
# CACHE CONTROL HEADERS
# =====================================================
#* @filter cacheControl
function(req, res) {
  res$setHeader("Cache-Control", "public, max-age=3600")
  plumber::forward()
}

# =====================================================
# SHARED DATA FETCH FUNCTION
# =====================================================
fetch_sensor_data <- function(sensor_id, from_date, to_date) {
  url <- "https://echt.seelive.io/API/DataAI/API_GetSensorData"
  
  response <- POST(
    url,
    add_headers("APITocken" = Sys.getenv("API_TOCKEN"), "APPType" = "AIUSER"),
    body = list(
      SensorID = sensor_id,
      FromDate = from_date,
      ToDate = to_date,
      DataInteval = 1,
      Tocken = Sys.getenv("TOCKEN"),
      DataType = "P"
    ),
    encode = "json"
  )
  
  if (status_code(response) != 200) stop("API fetch failed")
  
  dt <- as.data.table(fromJSON(content(response, as = "text"), flatten = TRUE)$SearchDetail)
  
  setnames(dt, "DataDate", "date")
  dt[, date := as.POSIXct(date, format = "%Y-%m-%dT%H:%M:%S")]
  
  return(dt)
}

# =====================================================
# WIND DATA FETCH
# =====================================================
fetch_wind_data <- function(sensor_id, from_date, to_date) {
  url <- "https://echt.seelive.io/API/DataAI/API_GetSensorDataWithWindData"
  
  response <- POST(
    url,
    add_headers("APITocken" = Sys.getenv("API_TOCKEN"), "APPType" = "AIUSER"),
    body = list(
      SensorID = sensor_id,
      FromDate = from_date,
      ToDate = to_date,
      DataInteval = 60,
      Tocken = Sys.getenv("TOCKEN"),
      DataType = "P"
    ),
    encode = "json"
  )
  
  if (status_code(response) != 200) stop("Wind API fetch failed")
  
  dt <- as.data.table(fromJSON(content(response, as = "text"), flatten = TRUE)$SearchDetail)
  
  setnames(dt, "DataDate", "date")
  dt[, date := as.POSIXct(date, format = "%Y-%m-%dT%H:%M:%S")]
  
  return(dt)
}

# =====================================================
# MEMOISED FUNCTIONS
# =====================================================
memo_fetch_sensor_data <- memoise(fetch_sensor_data, cache = cache)
memo_fetch_wind_data   <- memoise(fetch_wind_data, cache = cache)

# =====================================================
# PNG HELPER
# =====================================================
openair_png <- function(file) {
  png(file,
      width = 2000, 
      height = 1200, 
      res = 120,
      units = "px",
      type = "cairo-png",
      antialias = "subpixel")
}

# -------------------------
#* @apiTitle OpenAir Charts API
#* @apiDescription API for generating air quality visualization charts
# -------------------------

#* @serializer contentType list(type = "image/png")
#* @get /timevariation
function(sensor_id = "ENE03953", from_date = "2026-03-01", to_date = "2026-03-15",
         pollutants = "PM2_5", statistics = "mean") {
  
  dt <- memo_fetch_sensor_data(sensor_id, from_date, to_date)
  
  vars <- trimws(strsplit(pollutants, ",")[[1]])
  
  plot_data <- as.data.frame(dt[, c("date", vars), with = FALSE])
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  tryCatch({
    
    timeVariation(plot_data, 
                  pollutant = vars, 
                  statistic = statistics,
                  lwd = 2,
                  ylab = "concentration", 
                  main = paste("A time variation chart for", sensor_id, "from", from_date, "to", to_date))
    
    dev.flush()
    
  }, error = function(e) {
    if (dev.cur() != 1) dev.off()
    unlink(tmp)
    stop(paste("Chart generation failed:", e$message))
  })
  
  if (dev.cur() != 1) dev.off()
  
  if (!file.exists(tmp) || file.info(tmp)$size == 0) {
    unlink(tmp)
    stop("No image generated")
  }
  
  img <- readBin(tmp, "raw", file.info(tmp)$size)
  unlink(tmp)
  
  return(img)
}


# =====================================================
# TIME PLOT
# =====================================================
#* @serializer contentType list(type = "image/png")
#* @get /timeplot
function(sensor_id = "ENE03953", from_date = "2025-05-01", to_date = "2025-06-30",
         pollutants = "PM2_5", avg.time = "day") {
  
  dt <- memo_fetch_sensor_data(sensor_id, from_date, to_date)
  
  vars <- trimws(strsplit(pollutants, ",")[[1]])
  plot_data <- as.data.frame(dt[, c("date", vars), with = FALSE])
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  timePlot(plot_data, pollutant = vars, avg.time = avg.time,
           lty = 1, lwd = 2, group = TRUE, cols = "hue",
           main = paste("A time-series plot for", sensor_id, "from", from_date, "to", to_date))
  
  dev.off()
  readBin(tmp, "raw", file.info(tmp)$size)
}

# =====================================================
# TIME PROPORTION
# =====================================================
#* @get /timeprop
#* @serializer contentType list(type = "image/png")
function(sensor_id, from_date, to_date, pollutants = "PM2_5", type = "weekday", proportion = "") {
  
  dt <- memo_fetch_wind_data(sensor_id, from_date, to_date)
  
  cols <- c("date", pollutants)
  if (proportion != "") cols <- c(cols, proportion)
  
  plot_data <- as.data.frame(dt[, ..cols])
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  timeProp(plot_data, 
           pollutant = pollutants, 
           type = type, cols = "plasma",
           key.position = "top",
           key.columns = 4,
           proportion = if (proportion != "") proportion else NULL,
           main = paste(sensor_id, "Time propportin plot for", pollutants, "by", proportion, "from", from_date, "to", to_date))
  
  dev.off()
  readBin(tmp, "raw", file.info(tmp)$size)
}

# =====================================================
# CALENDAR PLOT
# =====================================================
#* @get /calendarplot
#* @serializer contentType list(type = "image/png")
function(sensor_id, from_date, to_date, pollutants = "PM2_5", statistics = "mean", annotation = "date") {
  
  dt <- memo_fetch_sensor_data(sensor_id, from_date, to_date)
  
  plot_data <- as.data.frame(dt[, c("date", pollutants), with = FALSE])
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  calendarPlot(plot_data, 
               pollutant = pollutants,
               statistic = statistics,
               annotate = annotation,
               cols = "jet",
               main = paste("Calendar chart for", pollutants, "from", from_date, "to", to_date))
  
  dev.off()
  readBin(tmp, "raw", file.info(tmp)$size)
}


# =====================================================
# Trendlevel
# =====================================================

#* @get /trendlevel
#* @serializer contentType list(type = "image/png")
function(sensor_id, from_date, to_date, pollutants = "PM2_5", x = NULL, y = NULL, statistic = "mean") {
  
  dt <- memo_fetch_sensor_data(sensor_id, from_date, to_date)
  
  plot_data <- as.data.frame(dt[, c("date", pollutants), with = FALSE])
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  trendLevel(plot_data, pollutant = pollutants, x = x, y = y, 
             cols = "turbo",
             main = paste("A  trendlevel heatmap for", sensor_id, "from", from_date, "to", to_date), 
             statistic = statistic)
  
  dev.off()
  readBin(tmp, "raw", file.info(tmp)$size)
}



# =====================================================
# SCATTER PLOT
# =====================================================
#* @serializer contentType list(type = "image/png")
#* @get /scatterplot
function(sensor_id = "ENE03953",
         from_date = "2026-03-01",
         to_date = "2026-03-30",
         x = "PM2_5",
         y = "PM10",
         z = "",
         method = "scatter") {
  
  dt <- memo_fetch_sensor_data(sensor_id, from_date, to_date)
  
  # Validate inputs
  required_cols <- c(x, y)
  if (!all(required_cols %in% names(dt))) {
    stop("Invalid x or y variable")
  }
  
  use_z <- (z != "" && z %in% names(dt))
  
  cols <- c("date", x, y)
  if (use_z) cols <- c(cols, z)
  
  plot_data <- as.data.frame(dt[, ..cols])
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  tryCatch({
    
    if (use_z) {
      scatterPlot(plot_data, x = x, y = y, z = z, method = method, cols = "")
    } else {
      scatterPlot(plot_data, x = x, y = y, method = method)
    }
    
  }, error = function(e) {
    
    # Close device ONLY if open
    if (dev.cur() != 1) dev.off()
    
    stop(paste("Scatter plot failed:", e$message))
  })
  
  # Close device safely
  if (dev.cur() != 1) dev.off()
  
  img <- readBin(tmp, "raw", file.info(tmp)$size)
  unlink(tmp)
  
  return(img)
}

# =====================================================
# CORRELATION
# =====================================================
#* @serializer contentType list(type = "image/png")
#* @get /correlation
function(sensor_id = "ENE03953", from_date = "2026-03-01",to_date = "2026-03-30",
         method = "pearson", type = "default") {
  
  dt <- memo_fetch_wind_data(sensor_id, from_date, to_date)
  
  # Keep date + numeric columns only
  numeric_cols <- names(dt)[sapply(dt, is.numeric)]
  cols <- c("date", numeric_cols)
  
  plot_data <- as.data.frame(dt[, ..cols])
  
  # Optional: remove rows with too many NA
  plot_data <- na.omit(plot_data)
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  tryCatch({
    
    corPlot(plot_data, method = method, type =  type, cols = "brewer1",
            main = paste("Correlation matrix for", sensor_id,"from", from_date, "to", to_date))
    
  }, error = function(e) {
    if (dev.cur() != 1) dev.off()
    stop(paste("Correlation plot failed:", e$message))
  })
  
  if (dev.cur() != 1) dev.off()
  
  img <- readBin(tmp, "raw", file.info(tmp)$size)
  unlink(tmp)
  
  return(img)
}

# =====================================================
# POLAR PLOT (WIND)
# =====================================================
#* @serializer contentType list(type = "image/png")
#* @get /polarplot
function(sensor_id = "ENE03953", from_date = "2026-03-01", to_date = "2026-03-20",
         pollutants = "PM2_5", statistic = "mean", analysis_type = "default") {
  
  dt <- memo_fetch_wind_data(sensor_id, from_date, to_date)
  
  plot_data <- as.data.frame(dt[, c("date", pollutants, "wd", "ws"), with = FALSE])
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  polarPlot(plot_data, pollutant = pollutants, statistic = statistic, cols = "jet",
            type = analysis_type, main = paste("A polar plot for", sensor_id, "from", from_date, "to", to_date)
            )
  
  dev.off()
  readBin(tmp, "raw", file.info(tmp)$size)
}



# =====================================================
# Pollution Rose
# =====================================================

#* @get /pollutionrose
#* @serializer contentType list(type = "image/png")
function(sensor_id = "ENE03953", from_date = "2026-03-01", to_date = "2026-03-20", pollutants = "PM2_5", 
         statistic = "prop.count", analysis_type = "default") {
  
  dt <- memo_fetch_wind_data(sensor_id, from_date, to_date)
  
  plot_data <- as.data.frame(dt[, c("date", pollutants, "wd", "ws"), with = FALSE])
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  pollutionRose(plot_data, 
                pollutant = pollutants, type = analysis_type, statistic = statistic, cols = "jet",
                main = paste("A pollutionRose plot for", sensor_id, "from", from_date, "to", to_date))
  
  dev.off()
  readBin(tmp, "raw", file.info(tmp)$size)
}



# =====================================================
# Polar Freq
# =====================================================
#* @get /polarfreq
#* @serializer contentType list(type = "image/png")
function(sensor_id = "ENE03953", from_date = "2026-03-01", to_date = "2026-03-20", pollutants = "PM2_5", analysis_type = "default" ,statistics = "frequency") {
  
  dt <- memo_fetch_wind_data(sensor_id, from_date, to_date)
  
  plot_data <- as.data.frame(dt[, c("date", pollutants, "wd", "ws"), with = FALSE])
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  polarFreq(plot_data, pollutant = pollutants, statistic = statistics, type = analysis_type, cols = "jet",
            main = paste("A polarFreq plot for", sensor_id, "from", from_date, "to", to_date))
  
  dev.off()
  readBin(tmp, "raw", file.info(tmp)$size)
}



# ===================================================== 
# Percentile Rose
# =====================================================
#* @get /percentilerose
#* @serializer contentType list(type = "image/png")
function(sensor_id = "ENE03953", from_date = "2026-03-01", to_date = "2026-03-20", pollutants = "PM2_5", analysis_type = "default") {
  
  dt <- memo_fetch_wind_data(sensor_id, from_date, to_date)
  
  plot_data <- as.data.frame(dt[, c("date", pollutants, "wd", "ws"), with = FALSE])
  
  tmp <- tempfile(fileext = ".png")
  openair_png(tmp)
  
  percentileRose(plot_data, pollutant = pollutants, smooth = TRUE, type = analysis_type, cols = "jet",
                 main = paste("A percentilRose plot for", sensor_id, "from", from_date, "to", to_date))
  
  dev.off()
  readBin(tmp, "raw", file.info(tmp)$size)
}


# =====================================================
# CACHE CLEAR ENDPOINT (VERY USEFUL)
# =====================================================
#* @get /clear_cache
function() {
  cache$reset()
  list(message = "Cache cleared successfully")
}

#* @get /health
function() {
  list(status = "ok")
}