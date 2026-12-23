# Tests for v0.7.0 capabilities:
# 4 new AST rules (20 -> 24), use_statci_precommit(), statci_badge(), and Shiny workbench

# ==============================================================================
# 1. Four New Built-in AST Rules (20 -> 24 Total)
# ==============================================================================
test_that("list_stat_rules returns 24 built-in rules including v0.7.0 rules 21-24", {
  reset_stat_rules()
  rules <- list_stat_rules()
  expect_equal(nrow(rules), 24L)
  expect_true(all(c(
    "equality_with_na",
    "stepwise_selection_bias",
    "unscaled_regularization",
    "post_treatment_control"
  ) %in% rules$id))

  # Clean example script continues to pass all 24 built-in rules with 0 findings
  clean_path <- system.file("examples", "clean-analysis.R", package = "statci")
  if (nzchar(clean_path) && file.exists(clean_path)) {
    res_clean <- stat_lint(clean_path)
    expect_equal(nrow(res_clean$findings), 0L)
  }
})

test_that("Rule 21 (equality_with_na) catches NA equality/inequality with 0 false positives", {
  # True positives (plain and typed NA, either side)
  tp1 <- stat_lint_text("bad <- x == NA\n", rules = "equality_with_na")
  tp2 <- stat_lint_text("bad <- x != NA\n", rules = "equality_with_na")
  tp3 <- stat_lint_text("bad <- NA_real_ == val\n", rules = "equality_with_na")
  tp4 <- stat_lint_text("bad <- z != NA_character_\n", rules = "equality_with_na")
  tp5 <- stat_lint_text("bad <- NA_integer_ == idx\n", rules = "equality_with_na")

  expect_equal(nrow(tp1$findings), 1L)
  expect_identical(tp1$findings$severity, "error")
  expect_equal(nrow(tp2$findings), 1L)
  expect_equal(nrow(tp3$findings), 1L)
  expect_equal(nrow(tp4$findings), 1L)
  expect_equal(nrow(tp5$findings), 1L)

  # Negative non-trigger tests (0 FP)
  fp1 <- stat_lint_text("ok <- is.na(x)\n", rules = "equality_with_na")
  fp2 <- stat_lint_text("ok <- !is.na(x)\n", rules = "equality_with_na")
  fp3 <- stat_lint_text("ok <- status == 'NA'\n", rules = "equality_with_na")
  fp4 <- stat_lint_text("ok <- x == 1L\n", rules = "equality_with_na")
  expect_equal(nrow(fp1$findings), 0L)
  expect_equal(nrow(fp2$findings), 0L)
  expect_equal(nrow(fp3$findings), 0L)
  expect_equal(nrow(fp4$findings), 0L)
})

test_that("Rule 22 (stepwise_selection_bias) catches unvalidated stepwise selection with 0 FP", {
  # True positives
  tp1 <- stat_lint_text("m <- step(lm(y ~ ., data = df))\n", rules = "stepwise_selection_bias")
  tp2 <- stat_lint_text("m <- MASS::stepAIC(full_mod, trace = FALSE)\n", rules = "stepwise_selection_bias")
  tp3 <- stat_lint_text("fit_fold_change <- lm(y ~ ., data = df)\nm <- step(fit_fold_change)\n", rules = "stepwise_selection_bias")
  expect_equal(nrow(tp1$findings), 1L)
  expect_equal(nrow(tp2$findings), 1L)
  expect_equal(nrow(tp3$findings), 1L)

  # Negative non-trigger tests (explicit split / CV)
  ok1 <- stat_lint_text(
    "set.seed(1)\nsp <- initial_split(df)\nm <- step(lm(y ~ ., data = training(sp)))\n",
    rules = "stepwise_selection_bias"
  )
  ok2 <- stat_lint_text(
    "folds <- vfold_cv(df, v = 5)\nm <- MASS::stepAIC(full_mod)\n",
    rules = "stepwise_selection_bias"
  )
  ok3 <- stat_lint_text(
    "fit_train <- lm(y ~ ., data = train_df)\nm <- step(fit_train)\n",
    rules = "stepwise_selection_bias"
  )
  expect_equal(nrow(ok1$findings), 0L)
  expect_equal(nrow(ok2$findings), 0L)
  expect_equal(nrow(ok3$findings), 0L)
})

test_that("Rule 23 (unscaled_regularization) catches standardize = FALSE on unscaled predictors", {
  # True positives
  tp1 <- stat_lint_text("fit <- glmnet::glmnet(X, y, standardize = FALSE)\n", rules = "unscaled_regularization")
  tp2 <- stat_lint_text("fit <- cv.glmnet(X, y, alpha = 0.5, standardize = F)\n", rules = "unscaled_regularization")
  tp3 <- stat_lint_text("fit <- ncvreg::ncvreg(x = X, y = y, standardize = FALSE)\n", rules = "unscaled_regularization")
  expect_equal(nrow(tp1$findings), 1L)
  expect_equal(nrow(tp2$findings), 1L)
  expect_equal(nrow(tp3$findings), 1L)

  # Negative non-trigger tests
  ok1 <- stat_lint_text("fit <- glmnet::glmnet(X, y)\n", rules = "unscaled_regularization")
  ok2 <- stat_lint_text("fit <- glmnet::glmnet(X, y, standardize = TRUE)\n", rules = "unscaled_regularization")
  ok3 <- stat_lint_text("X_sc <- scale(X)\nfit <- glmnet::glmnet(X_sc, y, standardize = FALSE)\n", rules = "unscaled_regularization")
  ok4 <- stat_lint_text("fit <- glmnet::glmnet(scale(X), y, standardize = FALSE)\n", rules = "unscaled_regularization")
  expect_equal(nrow(ok1$findings), 0L)
  expect_equal(nrow(ok2$findings), 0L)
  expect_equal(nrow(ok3$findings), 0L)
  expect_equal(nrow(ok4$findings), 0L)
})

test_that("Rule 24 (post_treatment_control) flags post-treatment controls and exempts baselines/LHS", {
  # True positives
  tp1 <- stat_lint_text("fit <- lm(y ~ treatment + mediator_stress + age, data = df)\n", rules = "post_treatment_control")
  tp2 <- stat_lint_text("fit <- lmer(y ~ arm + post_attendance + (1 | school), data = df)\n", rules = "post_treatment_control")
  tp3 <- stat_lint_text("fit <- glm(y ~ treat + followup_bmi + outcome_proxy, data = df)\n", rules = "post_treatment_control")
  tp4 <- stat_lint_text("f <- y ~ treat + mediator_z\nfit <- lm(f, data = df)\n", rules = "post_treatment_control")

  expect_equal(nrow(tp1$findings), 1L)
  expect_match(tp1$findings$message, "mediator_stress")
  expect_equal(nrow(tp2$findings), 1L)
  expect_match(tp2$findings$message, "post_attendance")
  expect_equal(nrow(tp3$findings), 1L)
  expect_equal(nrow(tp4$findings), 1L)

  # Negative non-trigger tests (LHS outcome, baseline/pre covariates, no treatment, RE grouping bar)
  ok1 <- stat_lint_text("fit <- lm(outcome_y ~ treat + age, data = df)\n", rules = "post_treatment_control")
  ok2 <- stat_lint_text("fit <- lm(y ~ treatment + baseline_outcome + pre_mediator, data = df)\n", rules = "post_treatment_control")
  ok3 <- stat_lint_text("fit <- lm(y ~ post_score + age, data = df)\n", rules = "post_treatment_control")
  ok4 <- stat_lint_text("fit <- lmer(y ~ treat + age + (1 | followup_wave), data = df)\n", rules = "post_treatment_control")
  expect_equal(nrow(ok1$findings), 0L)
  expect_equal(nrow(ok2$findings), 0L)
  expect_equal(nrow(ok3$findings), 0L)
  expect_equal(nrow(ok4$findings), 0L)
})

# ==============================================================================
# 2. Git Pre-Commit Hook & CI Gate Badge Generators
# ==============================================================================
test_that("use_statci_precommit installs hardened hook, guards overwrite, and blocks escapes", {
  tmp <- tempfile("statci_precommit_test_")
  dir.create(tmp, recursive = TRUE)
  withr::defer(unlink(tmp, recursive = TRUE, force = TRUE))

  # Rejects non-Git directory
  expect_error(use_statci_precommit(path = tmp), "\\.git")

  # Create .git/hooks and install hook
  dir.create(file.path(tmp, ".git", "hooks"), recursive = TRUE)
  hook <- use_statci_precommit(path = tmp, fail_on = "error")
  expect_true(file.exists(hook))
  txt <- paste(readLines(hook, warn = FALSE), collapse = "\n")
  expect_match(txt, "^#!/bin/sh")
  expect_match(txt, "statci::stat_lint_diff\\(path = \"\\.\", staged = TRUE\\)")
  expect_match(txt, "STATCI_PRECOMMIT_FAIL_ON='error'", fixed = TRUE)

  # Overwrite guard + overwrite with warning threshold
  expect_error(use_statci_precommit(path = tmp), "already exists")
  hook2 <- use_statci_precommit(path = tmp, fail_on = "warn", overwrite = TRUE)
  txt2 <- paste(readLines(hook2, warn = FALSE), collapse = "\n")
  expect_match(txt2, "STATCI_PRECOMMIT_FAIL_ON='warning'", fixed = TRUE)

  # Symlinked .git/hooks escaping repo root is rejected
  outside <- tempfile("statci_precommit_out_")
  dir.create(outside, recursive = TRUE)
  withr::defer(unlink(outside, recursive = TRUE, force = TRUE))

  tmp_sym <- tempfile("statci_precommit_sym_")
  dir.create(file.path(tmp_sym, ".git"), recursive = TRUE)
  withr::defer(unlink(tmp_sym, recursive = TRUE, force = TRUE))

  if (isTRUE(suppressWarnings(file.symlink(outside, file.path(tmp_sym, ".git", "hooks"))))) {
    expect_error(use_statci_precommit(path = tmp_sym), "outside|symbolic link")
    expect_false(file.exists(file.path(outside, "pre-commit")))
  }
})

test_that("statci_badge generates safe markdown, SVG, and URL badges across statuses", {
  rep_pass <- statci_report(lint = stat_lint_text("set.seed(1)\nx <- rnorm(10)\n"))
  rep_warn <- statci_report(lint = stat_lint_text("set.seed(1)\nx <- mean(rnorm(5), na.rm = T)\n"))
  rep_fail <- statci_report(lint = stat_lint_text("x <- rnorm(10)\n"))

  # Markdown format
  md_p <- statci_badge(rep_pass, format = "markdown", label = "statci")
  md_w <- statci_badge(rep_warn, format = "markdown", label = "statci audit")
  md_f <- statci_badge(rep_fail, format = "markdown")
  expect_match(md_p, "^!\\[statci: passing\\]\\(https://img\\.shields\\.io/badge/statci-passing-16a34a\\.svg\\)$")
  expect_match(md_w, "statci%20audit-warning-d97706\\.svg")
  expect_match(md_f, "statci-failing-dc2626\\.svg")

  # URL format with dashes/underscores encoded cleanly
  url_esc <- statci_badge("pass", format = "url", label = "stat-ci_check")
  expect_identical(url_esc, "https://img.shields.io/badge/stat--ci__check-passing-16a34a.svg")

  # Standalone SVG format with strict XSS escaping
  svg_ok <- statci_badge(rep_pass, format = "svg", label = "statci")
  expect_match(svg_ok, "^<svg xmlns=\"http://www\\.w3\\.org/2000/svg\"")
  expect_match(svg_ok, "#16a34a", fixed = TRUE)
  expect_match(svg_ok, ">passing<", fixed = TRUE)

  svg_xss <- statci_badge("fail", format = "svg", label = "<script>alert(1)</script>")
  expect_false(grepl("<script>", svg_xss, fixed = TRUE))
  expect_true(grepl("&lt;script&gt;", svg_xss, fixed = TRUE))

  # Validation errors
  expect_error(statci_badge(list(foo = 1)), "status")
  expect_error(statci_badge("unknown"), "Unrecognized status")
})

# ==============================================================================
# 3. Interactive bslib / Shiny Workbench
# ==============================================================================
test_that("statci_app and run_statci_app construct shiny.appobj and execute all 4 tabs headlessly", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")

  app <- statci_app()
  expect_s3_class(app, "shiny.appobj")

  app2 <- run_statci_app(launch = FALSE)
  expect_s3_class(app2, "shiny.appobj")

  expect_error(run_statci_app(launch = NA), "launch")

  # Verify bundled inst/shiny/app/app.R entrypoint exists
  app_file <- system.file("shiny", "app", "app.R", package = "statci")
  expect_true(nzchar(app_file) && file.exists(app_file))

  # Verify Light and Dark adaptive multiverse plotting helper directly
  mv_demo <- audit_multiverse(
    data = mtcars,
    decisions = list(cov = c("bivariate", "adjusted")),
    fit_fn = function(d, spec) if (spec$cov == "bivariate") stats::lm(mpg ~ wt, data = d) else stats::lm(mpg ~ wt + hp, data = d),
    param = "wt"
  )
  p_light <- statci_app_multiverse_plot(mv_demo, dark = FALSE)
  p_dark <- statci_app_multiverse_plot(mv_demo, dark = TRUE)
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_s3_class(p_light, "ggplot")
    expect_s3_class(p_dark, "ggplot")
  }

  # Headless server verification across all 4 tabs
  shiny::testServer(app, {
    presets <- statci_app_code_presets()
    ms_presets <- statci_app_manuscript_presets(statci_app_demo_models())

    session$setInputs(
      lint_preset = "v07_rules",
      lint_format = "r",
      lint_code = presets$v07_rules,
      run_lint = 1L,
      ms_model_choice = "mtcars_wt",
      ms_preset = "stale_flip",
      ms_text = ms_presets$stale_flip,
      run_ms = 1L,
      mv_outliers = c("none", "winsor_5pct"),
      mv_covs = c("bivariate", "plus_hp"),
      mv_scale = "raw",
      run_mv = 1L,
      color_mode = "dark",
      rep_title = "Headless Test Audit",
      gha_sarif = TRUE,
      gha_fail_on = "fail"
    )

    # Tab 1: AST Linter & SARIF
    lres <- lint_result()
    expect_s3_class(lres, "statci_lint")
    expect_true("equality_with_na" %in% lres$findings$rule)
    expect_true("unscaled_regularization" %in% lres$findings$rule)
    expect_true("post_treatment_control" %in% lres$findings$rule)
    expect_match(as.character(output$lint_badge_ui$html), "<svg", fixed = TRUE)
    expect_true(nzchar(output$lint_table))

    # Tab 2: Manuscript Auditor
    mres <- ms_result()
    expect_s3_class(mres, "statci_manuscript_audit")
    expect_identical(mres$status, "fail")
    expect_match(as.character(output$ms_badge_ui$html), "<svg", fixed = TRUE)
    expect_true(nzchar(output$ms_checks_table))

    # Tab 3: Multiverse Robustness
    mvres <- mv_result()
    expect_s3_class(mvres, "statci_multiverse")
    expect_equal(mvres$summary$n_valid, 4L)
    expect_true(nzchar(output$mv_fork_table))

    # Tab 4: Unified Report & GHA Preview
    urep <- unified_report()
    expect_s3_class(urep, "statci_report")
    expect_equal(nrow(urep$sections), 3L)
    expect_match(output$gha_yaml_preview, "actions/checkout@v4")
    expect_match(output$gha_yaml_preview, "upload-sarif@v3")
  })
})
