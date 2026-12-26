load_qbms_test_env <- function() {
  if (isNamespaceLoaded("QBMS")) {
    return(asNamespace("QBMS"))
  }

  pkg_root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/")
  if (!file.exists(file.path(pkg_root, "R", "engine.R"))) {
    pkg_root <- normalizePath(".", winslash = "/")
  }

  env <- new.env(parent = globalenv())
  for (file_name in c("http.R", "brapi.R", "engine.R", "qbms.R")) {
    source(file.path(pkg_root, "R", file_name), local = env)
  }
  env
}

mock_breedbase_responses <- function(env, responses, studies_df) {
  old_plan <- future::plan(future::sequential)
  mock_fn <- function(full_url, nested) {
    matched <- Filter(function(pattern) grepl(pattern, full_url, fixed = TRUE), names(responses))
    testthat::expect_length(matched, 1L)
    parsed <- jsonlite::fromJSON(responses[[matched]], simplifyVector = TRUE, flatten = !nested)
    future::future(parsed)
  }

  if (isNamespaceLoaded("QBMS")) {
    testthat::local_mocked_bindings(
      get_async_page = mock_fn,
      .package = "QBMS",
      .env = parent.frame()
    )
  } else {
    env$get_async_page <- mock_fn
  }

  env$qbms_globals$state$trial_db_id <- "trial-1"
  env$qbms_globals$state$studies <- studies_df
  old_plan
}

testthat::test_that("breedbase with brapi_ver v2 preserves all rows in get_study_data and get_trial_data", {
  env <- load_qbms_test_env()
  env$set_qbms_config("https://example.org", no_auth = TRUE, engine = "breedbase", brapi_ver = "v2")

  studies_df <- data.frame(
    studyName = c("StudyA", "StudyB"),
    locationName = c("LocA", "LocB"),
    studyDbId = c("s1", "s2"),
    stringsAsFactors = FALSE
  )

  responses <- list(
    "studyDbId=s1" = paste0(
      '{"metadata":{"pagination":{"currentPage":0,"pageSize":1000,"totalCount":2,"totalPages":1}},',
      '"result":{"headerRow":["observationUnitDbId","germplasmName"],',
      '"observationVariables":[{"observationVariableDbId":"v1","observationVariableName":"Trait1"}],',
      '"data":[["ou1","G1","10.5"],["ou2","G2","12.0"]]}}'
    ),
    "studyDbId=s2" = paste0(
      '{"metadata":{"pagination":{"currentPage":0,"pageSize":1000,"totalCount":1,"totalPages":1}},',
      '"result":{"headerRow":["observationUnitDbId","germplasmName"],',
      '"observationVariables":[{"observationVariableDbId":"v2","observationVariableName":"Trait2"}],',
      '"data":[["ou3","G3","14.2"]]}}'
    )
  )

  old_plan <- mock_breedbase_responses(env, responses, studies_df)
  on.exit(future::plan(old_plan), add = TRUE)

  env$set_study("StudyA")
  study_a <- env$get_study_data()
  testthat::expect_equal(nrow(study_a), 2L)
  testthat::expect_equal(study_a$observationUnitDbId, c("ou1", "ou2"))
  testthat::expect_equal(colnames(study_a), c("observationUnitDbId", "germplasmName", "Trait1"))

  env$set_study("StudyB")
  study_b <- env$get_study_data()
  testthat::expect_equal(nrow(study_b), 1L)
  testthat::expect_equal(study_b$observationUnitDbId, "ou3")
  testthat::expect_equal(colnames(study_b), c("observationUnitDbId", "germplasmName", "Trait2"))

  trial_df <- env$get_trial_data()
  testthat::expect_equal(nrow(trial_df), 3L)
  testthat::expect_equal(trial_df$observationUnitDbId, c("ou1", "ou2", "ou3"))
  testthat::expect_equal(colnames(trial_df), c("observationUnitDbId", "germplasmName", "Trait1", "Trait2"))
})

testthat::test_that("breedbase with brapi_ver v2 handles responses without pagination totalPages", {
  env <- load_qbms_test_env()
  env$set_qbms_config("https://example.org", no_auth = TRUE, engine = "breedbase", brapi_ver = "v2")

  studies_df <- data.frame(
    studyName = "StudyNoPag",
    locationName = "LocA",
    studyDbId = "s3",
    stringsAsFactors = FALSE
  )

  responses <- list(
    "studyDbId=s3" = paste0(
      '{"metadata":{},',
      '"result":{"headerRow":["observationUnitDbId","germplasmName"],',
      '"observationVariables":[{"observationVariableDbId":"v1","observationVariableName":"Trait1"}],',
      '"data":[["ou1","G1","10.5"],["ou2","G2","12.0"]]}}'
    )
  )

  old_plan <- mock_breedbase_responses(env, responses, studies_df)
  on.exit(future::plan(old_plan), add = TRUE)

  env$set_study("StudyNoPag")
  study_df <- env$get_study_data()
  testthat::expect_equal(nrow(study_df), 2L)
  testthat::expect_equal(study_df$observationUnitDbId, c("ou1", "ou2"))
})

testthat::test_that("breedbase with brapi_ver v1 still removes the duplicate header row in data", {
  env <- load_qbms_test_env()
  env$set_qbms_config("https://example.org", no_auth = TRUE, engine = "breedbase", brapi_ver = "v1")

  studies_df <- data.frame(
    studyName = "StudyV1",
    locationName = "LocA",
    studyDbId = "s4",
    stringsAsFactors = FALSE
  )

  responses <- list(
    "studies/s4/table" = paste0(
      '{"metadata":{"pagination":{"currentPage":0,"pageSize":1000,"totalCount":2,"totalPages":1}},',
      '"result":{"headerRow":["observationUnitDbId","germplasmName"],',
      '"observationVariableDbIds":["v1"],',
      '"observationVariableNames":["Trait1"],',
      '"data":[["observationUnitDbId","germplasmName","Trait1"],["ou1","G1","10.5"]]}}'
    )
  )

  old_plan <- mock_breedbase_responses(env, responses, studies_df)
  on.exit(future::plan(old_plan), add = TRUE)

  env$set_study("StudyV1")
  study_v1 <- env$get_study_data()
  testthat::expect_equal(nrow(study_v1), 1L)
  testthat::expect_equal(study_v1$observationUnitDbId, "ou1")
  testthat::expect_equal(colnames(study_v1), c("observationUnitDbId", "germplasmName", "Trait1"))
})
