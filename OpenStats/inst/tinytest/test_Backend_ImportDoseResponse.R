library(tinytest)
library(OpenStats)

env <- OpenStats:::env_import_export_dose_response_V1_2

make_well <- function(id, readouts, conc = 0.002,
                      label = "CU1-201-1-1", sample_id = 753) {
  list(
    id = id,
    readouts = readouts,
    sample = list(id = sample_id, short_label = label, conc = conc)
  )
}

test_read_well_units <- function() {
  well <- make_well(101, list(
    list(value = 1.391, unit = "a.u."),
    list(value = 1.2, unit = "a.u.")
  ))
  res <- env$read_well(well)
  checks <- c()
  checks[[1]] <- expect_equal(
    names(res),
    c("conc", "conc_unit", "name", "values", "value_unit",
      "readout_id", "well_id", "sample_id")
  )
  checks[[2]] <- expect_equal(res$conc_unit, c("M", "M"))
  checks[[3]] <- expect_equal(res$value_unit, c("a.u.", "a.u."))
  checks[[4]] <- expect_equal(res$values, c(1.391, 1.2))
  checks[[5]] <- expect_equal(res$conc, c(0.002, 0.002))
  checks[[6]] <- expect_equal(res$name, c("CU1-201", "CU1-201"))
  checks[[7]] <- expect_equal(res$readout_id, 1:2)
  expect_true(all(unlist(checks)))
}
test_read_well_units()

# The readout unit must never end up as concentration unit
test_read_well_conc_unit_ignores_readout_unit <- function() {
  well <- make_well(102, list(list(value = 0.8, unit = "M")))
  res <- env$read_well(well)
  checks <- c()
  checks[[1]] <- expect_equal(res$conc_unit, "M")
  checks[[2]] <- expect_equal(res$value_unit, "M")
  well <- make_well(103, list(list(value = 0.8, unit = "%")))
  res <- env$read_well(well)
  checks[[3]] <- expect_equal(res$conc_unit, "M")
  checks[[4]] <- expect_equal(res$value_unit, "%")
  expect_true(all(unlist(checks)))
}
test_read_well_conc_unit_ignores_readout_unit()

test_read_well_missing_readout_unit <- function() {
  well <- make_well(104, list(list(value = 0.5)))
  res <- env$read_well(well)
  checks <- c()
  checks[[1]] <- expect_equal(res$conc_unit, "M")
  checks[[2]] <- expect_true(is.na(res$value_unit))
  expect_true(all(unlist(checks)))
}
test_read_well_missing_readout_unit()

test_read_well_empty <- function() {
  res <- env$read_well(make_well(105, list()))
  checks <- c()
  checks[[1]] <- expect_equal(nrow(res), 0L)
  checks[[2]] <- expect_equal(
    names(res),
    c("conc", "conc_unit", "name", "values", "value_unit",
      "readout_id", "well_id", "sample_id")
  )
  expect_true(all(unlist(checks)))
}
test_read_well_empty()

test_read_well_without_sample <- function() {
  well <- list(id = 107, readouts = list(list(value = 1, unit = "a.u.")))
  checks <- c()
  checks[[1]] <- expect_error(
    env$read_well(well), "Well 107 has readouts but no sample"
  )
  empty <- list(id = 108, readouts = list())
  checks[[2]] <- expect_equal(nrow(env$read_well(empty)), 0L)
  expect_true(all(unlist(checks)))
}
test_read_well_without_sample()

test_read_plate_units <- function() {
  plate <- list(id = "11", wells = list(
    make_well(101, list(list(value = 1.391, unit = "a.u."))),
    make_well(102, list()),
    make_well(126, list(list(value = 1.445, unit = "a.u.")),
              label = "CU1-202-1", sample_id = 711)
  ))
  res <- env$read_plate(plate)
  checks <- c()
  checks[[1]] <- expect_equal(nrow(res), 2L)
  checks[[2]] <- expect_equal(res$conc_unit, c("M", "M"))
  checks[[3]] <- expect_equal(res$value_unit, c("a.u.", "a.u."))
  checks[[4]] <- expect_equal(res$name, c("CU1-201", "CU1-202"))
  checks[[5]] <- expect_equal(res$wellplate_id, c("11", "11"))
  expect_true(all(unlist(checks)))
}
test_read_plate_units()
