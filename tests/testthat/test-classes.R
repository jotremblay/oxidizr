# Tests for S7 classes

test_that("CalorimetryData can be created", {
  df <- data.frame(
    id = c(1, 1, 2, 2),
    time = c(30, 60, 30, 60),
    vo2 = c(2.5, 2.6, 2.4, 2.5),
    vco2 = c(2.3, 2.4, 2.2, 2.3)
  )

  calo <- CalorimetryData(data = df)

  expect_s3_class(calo, "oxidizr::CalorimetryData")
  expect_equal(nrow(calo@data), 4)
  expect_equal(calo@vo2_unit, "L/min")
})

test_that("CalorimetryData validates required columns", {
  df <- data.frame(
    id = c(1, 2),
    time = c(30, 60)
    # Missing vo2 and vco2
  )

  expect_error(CalorimetryData(data = df), "Missing required columns")
})

test_that("CalorimetryData validates non-negative values", {
  df <- data.frame(
    id = c(1, 2),
    time = c(30, 60),
    vo2 = c(2.5, -1.0),  # Negative value
    vco2 = c(2.3, 2.4)
  )

  expect_error(CalorimetryData(data = df), "non-negative")
})

test_that("IsotopeData can be created", {
  rexp_df <- data.frame(
    id = 1:3,
    time = c(30, 60, 90),
    rexp = c(-25, -20, -15)
  )
  rexo_df <- data.frame(
    protocol = c("A", "B"),
    rexo = c(75, 80)
  )
  rref_df <- data.frame(
    time = c(30, 60, 90),
    rref = c(-26, -26, -26)
  )

  iso <- IsotopeData(rexp = rexp_df, rexo = rexo_df, rref = rref_df)

  expect_s3_class(iso, "oxidizr::IsotopeData")
})

test_that("OxidationStudy can be created", {
  df <- data.frame(
    id = c(1, 1, 2, 2),
    time = c(30, 60, 30, 60),
    vo2 = c(2.5, 2.6, 2.4, 2.5),
    vco2 = c(2.3, 2.4, 2.2, 2.3)
  )

  calo <- CalorimetryData(data = df)
  study <- OxidationStudy(calorimetry = calo)

  expect_s3_class(study, "oxidizr::OxidationStudy")
})

test_that("omitted optional properties are NULL", {
  df <- data.frame(
    id = c(1, 1, 2, 2),
    time = c(30, 60, 30, 60),
    vo2 = c(2.5, 2.6, 2.4, 2.5),
    vco2 = c(2.3, 2.4, 2.2, 2.3)
  )
  calo <- CalorimetryData(data = df)
  expect_null(calo@protocol_col)
  expect_null(IsotopeData()@rpla)
  expect_null(IsotopeData()@protocol_col)
  expect_null(SubjectData()@protocol_col)

  study <- OxidationStudy(calorimetry = calo)
  for (part in c("isotopes", "urea", "environment", "subjects", "protocols")) {
    expect_null(S7::prop(study, !!part))
  }
  results <- OxidationResults(oxidation_rates = df)
  for (part in c("energy_contributions", "partition", "study", "uncertainty")) {
    expect_null(S7::prop(results, !!part))
  }
  expect_null(ValidationResult()@data_summary)
  expect_null(ValidationResult()@timestamp)

  # The constructor and the helper give the same study and the same analysis
  expect_equal(study, oxidation_study(calo))
  expect_equal(
    suppressMessages(analyze_oxidation(study, validate = FALSE)),
    suppressMessages(analyze_oxidation(oxidation_study(calo), validate = FALSE))
  )
  expect_no_error(capture.output(suppressMessages(print(calo))))
})

test_that("OxidationResults can be created", {
  rates_df <- data.frame(
    id = 1:4,
    time = c(30, 60, 30, 60),
    cho_total = c(2.0, 2.1, 1.9, 2.0),
    fat_total = c(0.5, 0.4, 0.6, 0.5)
  )

  results <- OxidationResults(oxidation_rates = rates_df)

  expect_s3_class(results, "oxidizr::OxidationResults")
})
