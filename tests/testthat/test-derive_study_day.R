ae <- data.frame(
  USUBJID = c("study123-123", "study123-124", "study123-125"),
  AESTDTC = c("2012-01-01", "2012-04-14", "2012-04-14"),
  stringsAsFactors = FALSE
)
dm <- data.frame(
  USUBJID = c("study123-123", "study123-124", "study123-125"),
  RFSTDTC = c("2012-02-01", "2012-04-14", NA_character_),
  stringsAsFactors = FALSE
)

test_that("`derive_study_day()` works as expected for invalid input", {
  expect_error(
    derive_study_day("a", "b", "C", "D", "E"),
    "sdtm_in is not a data frame"
  )
  expect_error(
    derive_study_day(iris, "b", "C", "D", "E"),
    "dm_domain is not a data frame"
  )
  expect_error(
    derive_study_day(iris, iris, "d", "e", "b"),
    "dm_domain needs to have the variable of refdt"
  )
  expect_error(
    derive_study_day(iris, iris, "d", "Species"),
    "sdtm_in needs to have the variable of tgdt"
  )
  expect_error(
    derive_study_day(iris, iris, "Petal.Length", "Species", "e"),
    "needs to have the variable of merge_key"
  )
  expect_error(
    derive_study_day(iris, iris, "Petal.Length", "Species", 123L, "Species"),
    "study_day_var is not a character vector"
  )
  expect_warning(
    derive_study_day(ae, dm, "AESTDTC", "RFSTDTC", "AENDY"),
    "Target date and the returned study day doesn't match."
  )

  dm1 <- data.frame(
    USUBJID = c("study123-123", "study123-123", "study123-125"),
    RFSTDTC = c("2012-02-01", "2012-04-14", "2012-04-14"),
    stringsAsFactors = FALSE
  )
  expect_warning(
    derive_study_day(ae, dm1, "AESTDTC", "RFSTDTC", "AESTDY"),
    "Reference date is not unique for each patient!"
  )

  dm2 <- data.frame(
    USUBJID = c("study123-123", "study123-124", "study123-125"),
    RFSTDTC = c(123L, 456L, 789L),
    stringsAsFactors = FALSE
  )
})

test_that("`calculate_study_day()` works as expected for valid input", {
  res <- derive_study_day(ae, dm, "AESTDTC", "RFSTDTC", "AESTDY")
  expected <- c(-31L, 1L, NA)
  expect_identical(res$AESTDY, expected)

  df <- data.frame(
    USUBJID = c("study123-123", "study123-124", "study123-125"),
    RFSTDTC = c("2012-02-01", "2012-04-14", NA_character_),
    AESTDTC = c("2012-01-01", "2012-04-14", "2012-04-14"),
    stringsAsFactors = FALSE
  )
  res1 <- derive_study_day(df, df, "AESTDTC", "RFSTDTC", "AESTDY")
  expect_identical(res1$AESTDY, expected)
})

test_that("`derive_study_day()` preserves tgdt and refdt types and datetime values", {
  ae_dt <- data.frame(
    USUBJID = c("study123-123", "study123-124", "study123-125"),
    AESTDTC = c("2024-06-12T12:19", "2024-06-01T00:00", NA_character_),
    stringsAsFactors = FALSE
  )
  dm_dt <- data.frame(
    USUBJID = c("study123-123", "study123-124", "study123-125"),
    RFSTDTC = c("2024-06-01T08:00", "2024-06-01T23:59", "2024-06-01"),
    stringsAsFactors = FALSE
  )

  res <- derive_study_day(ae_dt, dm_dt, "AESTDTC", "RFSTDTC", "AESTDY")
  expect_type(res$AESTDTC, "character")
  expect_identical(res$AESTDTC, ae_dt$AESTDTC)
  expect_identical(res$AESTDY, c(12L, 1L, NA_integer_))

  # Same data frame containing both tgdt and refdt
  df_dt <- data.frame(
    USUBJID = c("study123-123", "study123-124"),
    AESTDTC = c("2024-06-12T12:19", "2024-05-31T23:59"),
    RFSTDTC = c("2024-06-01T08:00", "2024-06-01T08:00"),
    stringsAsFactors = FALSE
  )
  res_same <- derive_study_day(df_dt, df_dt, "AESTDTC", "RFSTDTC", "AESTDY")
  expect_type(res_same$AESTDTC, "character")
  expect_type(res_same$RFSTDTC, "character")
  expect_identical(res_same$AESTDTC, df_dt$AESTDTC)
  expect_identical(res_same$RFSTDTC, df_dt$RFSTDTC)
  expect_identical(res_same$AESTDY, c(12L, -1L))

  # Distinct data frame that also contains refdt
  res_with_refdt <- derive_study_day(df_dt, dm_dt, "AESTDTC", "RFSTDTC", "AESTDY")
  expect_type(res_with_refdt$AESTDTC, "character")
  expect_type(res_with_refdt$RFSTDTC, "character")
  expect_identical(res_with_refdt$AESTDTC, df_dt$AESTDTC)
  expect_identical(res_with_refdt$RFSTDTC, df_dt$RFSTDTC)
  expect_identical(res_with_refdt$AESTDY, c(12L, -1L))

  # Date inputs keep Date class
  ae_date <- ae_dt
  ae_date$AESTDTC <- as.Date(ae_date$AESTDTC)
  dm_date <- dm_dt
  dm_date$RFSTDTC <- as.Date(dm_date$RFSTDTC)
  res_date <- derive_study_day(ae_date, dm_date, "AESTDTC", "RFSTDTC", "AESTDY")
  expect_s3_class(res_date$AESTDTC, "Date")
  expect_identical(res_date$AESTDTC, ae_date$AESTDTC)
  expect_identical(res_date$AESTDY, c(12L, 1L, NA_integer_))

  # Empty data frame preserves column types
  empty_ae <- ae_dt[0L, ]
  res_empty <- derive_study_day(empty_ae, dm_dt, "AESTDTC", "RFSTDTC", "AESTDY")
  expect_type(res_empty$AESTDTC, "character")
  expect_identical(res_empty$AESTDY, integer(0L))

  # Pipeline from assign_datetime()
  raw_ae <- tibble::tibble(
    oak_id = 1L:2L,
    raw_source = "AE",
    patient_number = c(1L, 2L),
    USUBJID = c("study123-123", "study123-124"),
    AESTDT = c("2024-06-12", "2024-06-01"),
    AESTTM = c("12:19", "08:00")
  )
  tgt_ae <- raw_ae[, c("oak_id", "raw_source", "patient_number", "USUBJID")]
  ae_assigned <- assign_datetime(
    tgt_dat = tgt_ae,
    tgt_var = "AESTDTC",
    raw_dat = raw_ae,
    raw_var = c("AESTDT", "AESTTM"),
    raw_fmt = c("y-m-d", "H:M")
  )
  res_pipe <- derive_study_day(ae_assigned, dm_dt, "AESTDTC", "RFSTDTC", "AESTDY")
  expect_type(res_pipe$AESTDTC, "character")
  expect_s3_class(res_pipe$AESTDTC, "iso8601")
  expect_identical(res_pipe$AESTDTC, ae_assigned$AESTDTC)
  expect_identical(as.character(res_pipe$AESTDTC), c("2024-06-12T12:19", "2024-06-01T08:00"))
  expect_identical(res_pipe$AESTDY, c(12L, 1L))
})
