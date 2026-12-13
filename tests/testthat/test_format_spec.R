# test_format_spec.R
# Author: Emmanuel Blondel <emmanuel.blondel1@gmail.com>
#
# Description: Unit tests for format_spec.R
#=======================
require(vrule, quietly = TRUE)
require(testthat)
require(jsonlite)
require(yaml)
require(waldo)

context("format_spec")

test_that("decode format spec 1 - from files",{
  format_from_yaml = vrule::format_spec$new(
    file = system.file("extdata", "tests/specs/format_spec1.yaml", package = "vrule")
  )
  format_from_json = vrule::format_spec$new(
    file = system.file("extdata", "tests/specs/format_spec1.json", package = "vrule")
  )
  #waldo::compare(format_from_yaml, format_from_json)
})

test_that("decode format spec 1 - from YAML",{
  format = vrule::format_spec$new(
    obj = yaml::read_yaml(system.file("extdata", "tests/specs/format_spec1.yaml", package = "vrule"))
  )
  expect_is(format, "format_spec")
})

test_that("decode format spec 1 - from JSON",{
  format = vrule::format_spec$new(
    obj = jsonlite::read_json(system.file("extdata", "tests/specs/format_spec1.json", package = "vrule"))
  )
  expect_is(format, "format_spec")
})

test_that("validate 1 row with format spec1",{
  format = vrule::format_spec$new(
    json = jsonlite::read_json("https://raw.githubusercontent.com/fdiwg/vrule/main/inst/extdata/tests/specs/format_spec1.json")
  )
  dat = data.frame(
    source_authority = "IOTC",
    fishing_fleet = "COM",
    time_start = "2026-01-01",
    time_end = "2026-01-31",
    geographic_identifier = "IOTC_WEST",
    gear_type = "09.1",
    species = "ALB",
    fishing_mode = "FS",
    measurement = "catch",
    measurement_type = "NC",
    measurement_value = 1,
    measurement_unit = "t",
    measurement_processing_level = "original_eesample"
  )
  format$validate(dat)
})

test_that("format validation supports data frames, tibbles, and data tables",{
  format = vrule::format_spec$new(obj = list(
    type = "series",
    column_specs = list(
      list(
        name = "species",
        dimension = TRUE,
        rules = list(list(vrule = "raw_codelist", args = list(ref_values = c("ALB", "YFT", "BET"))))
      ),
      list(
        name = "area",
        dimension = TRUE,
        rules = list(list(vrule = "raw_codelist", args = list(ref_values = c("27", "21"))))
      ),
      list(
        name = "value",
        dimension = FALSE,
        rules = list()
      )
    )
  ))
  data = data.frame(
    species = c("ALB","ALB", "BET","TTH","YFT","COD"),
    area = c("27", "27", "21", "21", "27", "01"),
    value = c(200, 200, 14, 530, 42, 90),
    unused = rep("t", 6)
  )
  inputs = list(
    data.frame = data,
    data.table = data.table::as.data.table(data)
  )
  if(requireNamespace("tibble", quietly = TRUE)){
    inputs$tibble = tibble::as_tibble(data)
  }

  for(mode in c("column", "pair")){
    reports = lapply(inputs, function(input){
      format$validate(input, mode = mode)
    })
    expected_error_rows = as.integer(reports[[1]]$i[reports[[1]]$type == "ERROR"])
    expect_equal(expected_error_rows, c(4L, 6L, 6L, 2L, 2L, 2L))
    
    expect_equal(waldo::compare(reports[[1]], reports[[2]]) |> length(), 0L)
    expect_equal(waldo::compare(reports[[1]], reports[[3]]) |> length(), 0L)
  }
})

test_that("decode format spec - benchmarking",{
  # format = vrule::format_spec$new(
  #   json = jsonlite::read_json("https://raw.githubusercontent.com/fdiwg/fdi-formats/main/cwp_rh_generic_gta_taskII.json")
  # )
  # data = readr::read_csv("D:/Downloads/gta/IOTC/iotc_catch_all_1m_firms_level0_2025-04-22_FIXED_processing_level.csv", guess_max = 0)
  # #using 'pair' mode
  # system.time(test1 <- format$validate(data = data, mode = "pair", parallel = T, mc.cores = 12))
  # # user     system   ellapsed 
  # # 132.33   123.77   1305.78
  # 
  # #using 'column' mode
  # system.time(test2 <- format$validate(data = data, mode = "column", parallel = T, mc.cores = 12))
  # # user     system   ellapsed 
  # # 142.89   148.83   637.47
  # 
  # waldo::compare(test1, test2)
})
