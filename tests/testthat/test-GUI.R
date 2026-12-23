test_that("GUI catches errors and warnings from test_mediation()", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("robmed")

  app_dir <- system.file("shiny", "GUI", package = "robmedExtra")
  skip_if(app_dir == "")

  data("BSG2014", package = "robmed")
  test_df_name <- ".robmedExtra_test_df"
  df <- BSG2014
  df$SameAsY <- df$TeamCommitment
  df$Const <- 1
  assign(test_df_name, df, envir = .GlobalEnv)
  on.exit(if (exists(test_df_name, envir = .GlobalEnv, inherits = FALSE)) {
    rm(list = test_df_name, envir = .GlobalEnv)
  }, add = TRUE)

  # 1. ROBMED with perfect fit (m == y and x == y): error and warnings caught,
  #    helpful message shown, and subsequent clean run succeeds
  shiny::testServer(app_dir, {
    session$setInputs(
      data_source = "R environment",
      df_name_global = test_df_name,
      y = "TeamCommitment",
      x = "ValueDiversity",
      m = "SameAsY",
      covariates = character(),
      level_ROBMED = 0.95,
      R_ROBMED = 100,
      show_advanced_options_ROBMED = FALSE
    )
    session$setInputs(run_ROBMED = 1)

    expect_null(commands$ROBMED)
    expect_type(messages$ROBMED$error, "character")
    expect_true(nzchar(messages$ROBMED$error))
    expect_true(any(grepl("exact fit", messages$ROBMED$warnings, fixed = TRUE)))

    msg_html <- as.character(output$message_ROBMED$html)
    expect_match(msg_html, "Error")
    expect_match(msg_html, "missing values")
    expect_match(msg_html, "bootstrap samples")

    # Switching to identical x == y also catches error instead of crashing
    session$setInputs(
      x = "SameAsY",
      m = "TaskConflict"
    )
    expect_null(messages$ROBMED)
    session$setInputs(run_ROBMED = 2)
    expect_null(commands$ROBMED)
    expect_type(messages$ROBMED$error, "character")

    # Subsequent valid model clears error message and succeeds
    session$setInputs(
      x = "ValueDiversity",
      m = "TaskConflict"
    )
    expect_null(messages$ROBMED)
    session$setInputs(run_ROBMED = 3)
    expect_false(is.null(commands$ROBMED))
    expect_null(messages$ROBMED)
  })

  # 2. ROBMED with small number of bootstrap replicates: warning shown alongside
  #    results
  shiny::testServer(app_dir, {
    session$setInputs(
      data_source = "R environment",
      df_name_global = test_df_name,
      y = "TeamCommitment",
      x = "ValueDiversity",
      m = "TaskConflict",
      covariates = character(),
      level_ROBMED = 0.99,
      R_ROBMED = 20,
      show_advanced_options_ROBMED = FALSE
    )
    session$setInputs(run_ROBMED = 1)

    expect_false(is.null(commands$ROBMED))
    expect_null(messages$ROBMED$error)
    expect_true(any(grepl("extreme order statistics",
                          messages$ROBMED$warnings, fixed = TRUE)))

    msg_html <- as.character(output$message_ROBMED$html)
    expect_match(msg_html, "Warning")
    expect_match(msg_html, "bootstrap samples")
  })

  # 3. OLS bootstrap catches both execution errors and summary warnings
  shiny::testServer(app_dir, {
    session$setInputs(
      data_source = "R environment",
      df_name_global = test_df_name,
      y = "TeamCommitment",
      x = "ValueDiversity",
      m = "Const",
      covariates = character(),
      level_OLS_boot = 0.95,
      R_OLS_boot = 100,
      show_advanced_options_OLS_boot = FALSE
    )
    session$setInputs(run_OLS_boot = 1)

    expect_null(commands$OLS_boot)
    expect_type(messages$OLS_boot$error, "character")
    expect_true(nzchar(messages$OLS_boot$error))

    msg_html <- as.character(output$message_OLS_boot$html)
    expect_match(msg_html, "Error")
    expect_match(msg_html, "missing values")

    # Perfect fit in OLS bootstrap emits a summary warning
    session$setInputs(m = "SameAsY")
    expect_null(messages$OLS_boot)
    session$setInputs(run_OLS_boot = 2)

    expect_false(is.null(commands$OLS_boot))
    expect_null(messages$OLS_boot$error)
    expect_true(any(grepl("essentially perfect fit",
                          messages$OLS_boot$warnings, fixed = TRUE)))
  })
})
