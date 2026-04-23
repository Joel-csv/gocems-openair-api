library(testthat)
library(data.table)
library(jsonlite)

resolve_api_script_path <- function() {
  candidates <- c(
    "gocems_advanced.R",
    "../gocems_advanced.R",
    "../../gocems_advanced.R"
  )
  existing <- candidates[file.exists(candidates)]
  if (length(existing) == 0) {
    stop("Could not locate gocems_advanced.R")
  }
  existing[[1]]
}

source(resolve_api_script_path())

make_search_detail_json <- function(rows) {
  toJSON(list(SearchDetail = rows), auto_unbox = TRUE)
}

test_that("fetch_sensor_data handles valid input and returns expected output", {
  json_payload <- make_search_detail_json(list(
    list(DataDate = "2026-03-01T00:00:00", PM2_5 = 10.5),
    list(DataDate = "2026-03-01T01:00:00", PM2_5 = 11.2)
  ))

  dt <- with_mocked_bindings(
    POST = function(...) list(mock = "response"),
    status_code = function(response) 200L,
    content = function(response, as = "text") json_payload,
    fetch_sensor_data("ENE03953", "2026-03-01", "2026-03-02")
  )

  expect_s3_class(dt, "data.table")
  expect_true("date" %in% names(dt))
  expect_true("PM2_5" %in% names(dt))
  expect_equal(nrow(dt), 2L)
  expect_s3_class(dt$date, "POSIXct")
  expect_equal(dt$PM2_5[[1]], 10.5)
})

test_that("fetch_sensor_data raises an error on invalid input/failed upstream response", {
  expect_error(
    with_mocked_bindings(
      POST = function(...) list(mock = "response"),
      status_code = function(response) 500L,
      content = function(response, as = "text") "{}",
      fetch_sensor_data("bad-sensor", "invalid-date", "invalid-date")
    ),
    "API fetch failed"
  )
})

test_that("fetch_sensor_data processes edge-case payloads without failure", {
  edge_json <- make_search_detail_json(list(
    list(DataDate = "2024-02-29T23:59:59", PM2_5 = NA_real_)
  ))

  dt <- with_mocked_bindings(
    POST = function(...) list(mock = "response"),
    status_code = function(response) 200L,
    content = function(response, as = "text") edge_json,
    fetch_sensor_data("EDGE001", "2024-02-29", "2024-02-29")
  )

  expect_equal(nrow(dt), 1L)
  expect_s3_class(dt$date, "POSIXct")
  expect_true(is.na(dt$PM2_5[[1]]))
})

test_that("fetch_sensor_data remains performant for large payloads", {
  n <- 25000L
  rows <- lapply(seq_len(n), function(i) {
    list(DataDate = "2026-03-01T00:00:00", PM2_5 = i)
  })
  large_json <- make_search_detail_json(rows)

  elapsed <- system.time({
    dt <- with_mocked_bindings(
      POST = function(...) list(mock = "response"),
      status_code = function(response) 200L,
      content = function(response, as = "text") large_json,
      fetch_sensor_data("ENE03953", "2026-03-01", "2026-03-31")
    )
  })[["elapsed"]]

  expect_equal(nrow(dt), n)
  expect_lt(elapsed, 5)
})

test_that("fetch_sensor_data integrates with dependent modules and request contract", {
  observed <- new.env(parent = emptyenv())
  observed$post_called <- FALSE
  observed$status_checked <- FALSE
  observed$content_requested <- FALSE
  observed$captured <- NULL

  json_payload <- make_search_detail_json(list(
    list(DataDate = "2026-03-01T00:00:00", PM2_5 = 9.5)
  ))

  dt <- with_mocked_bindings(
    POST = function(url, headers, body, encode) {
      observed$post_called <- TRUE
      observed$captured <- list(url = url, headers = headers, body = body, encode = encode)
      list(mock = "response")
    },
    status_code = function(response) {
      observed$status_checked <- TRUE
      200L
    },
    content = function(response, as = "text") {
      observed$content_requested <- TRUE
      json_payload
    },
    fetch_sensor_data("ENE03953", "2026-03-01", "2026-03-02")
  )

  expect_true(observed$post_called)
  expect_true(observed$status_checked)
  expect_true(observed$content_requested)
  expect_equal(observed$captured$url, "https://echt.seelive.io/API/DataAI/API_GetSensorData")
  expect_equal(observed$captured$body$SensorID, "ENE03953")
  expect_equal(observed$captured$body$FromDate, "2026-03-01")
  expect_equal(observed$captured$body$ToDate, "2026-03-02")
  expect_equal(observed$captured$encode, "json")
  expect_s3_class(dt, "data.table")
  expect_true("date" %in% names(dt))
})
