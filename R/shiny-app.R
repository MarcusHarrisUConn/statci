# Vibrant Interactive bslib/Shiny Statistical Verification Workbench

#' Build the interactive `statci` Shiny workbench application
#'
#' Constructs a multi-tab `bslib` / `shiny` application for interactive AST
#' statistical linting (all 24 built-in rules + SARIF 2.1.0 export),
#' manuscript-to-code auditing, multiverse specification-curve robustness
#' analysis with adaptive Light/Dark visualization, and standalone HTML /
#' GitHub Actions CI report export.
#'
#' Requires the optional suggested packages `shiny` and `bslib`. Returns a
#' `shiny.appobj` without starting a blocking server, making it suitable for
#' testing, programmatic inspection, or deployment on Posit Connect / Shiny
#' Server.
#'
#' @return A `"shiny.appobj"` object created by [shiny::shinyApp()].
#' @export
#'
#' @examples
#' if (requireNamespace("shiny", quietly = TRUE) &&
#'     requireNamespace("bslib", quietly = TRUE)) {
#'   app <- statci_app()
#'   inherits(app, "shiny.appobj")
#' }
statci_app <- function() {
  rlang::check_installed(
    c("shiny", "bslib"),
    reason = "to construct the interactive statci workbench."
  )
  shiny::shinyApp(
    ui = statci_app_ui(),
    server = statci_app_server
  )
}

#' Launch the interactive `statci` Shiny workbench
#'
#' Builds [statci_app()] and, when `launch = TRUE`, launches it via
#' [shiny::runApp()]. Set `launch = FALSE` to return the `"shiny.appobj"`
#' without blocking.
#'
#' @param launch.browser Logical; open the application in a web browser?
#'   Defaults to `interactive()`.
#' @param port Optional integer TCP port passed to [shiny::runApp()].
#' @param launch Logical; if `TRUE` (default), starts the Shiny server via
#'   [shiny::runApp()]. If `FALSE`, returns the `"shiny.appobj"` without
#'   blocking.
#' @param ... Additional arguments forwarded to [shiny::runApp()] when
#'   `launch = TRUE`.
#'
#' @return When `launch = FALSE`, returns the `"shiny.appobj"` object.
#'   Otherwise returns the result of [shiny::runApp()].
#' @export
#'
#' @examples
#' if (requireNamespace("shiny", quietly = TRUE) &&
#'     requireNamespace("bslib", quietly = TRUE)) {
#'   app <- run_statci_app(launch = FALSE)
#'   inherits(app, "shiny.appobj")
#' }
run_statci_app <- function(launch.browser = interactive(),
                           port = NULL,
                           launch = TRUE,
                           ...) {
  rlang::check_installed(
    c("shiny", "bslib"),
    reason = "to launch the interactive statci workbench."
  )
  if (!is.logical(launch) || length(launch) != 1L || is.na(launch)) {
    rlang::abort("`launch` must be a single non-NA logical value (`TRUE` or `FALSE`).")
  }
  app <- statci_app()
  if (!isTRUE(launch)) {
    return(app)
  }
  shiny::runApp(app, launch.browser = launch.browser, port = port, ...)
}

# ===========================================================================
# Internal Presets, Demo Models, Theme & Plot Helpers
# ===========================================================================

statci_app_code_presets <- function() {
  list(
    flawed = paste(
      "# Flawed analysis script triggering multiple statci AST rules",
      "x <- rnorm(200)",
      "y <- mean(x, na.rm = T)",
      "if (any(x == NA)) message('missing')",
      "df <- data.frame(y = x + rnorm(200), treatment = rbinom(200, 1, 0.5), mediator_score = x * 0.5)",
      "fit_causal <- lm(y ~ treatment + mediator_score, data = df)",
      "fit_step <- step(lm(y ~ ., data = df), trace = 0)",
      "fit_pen <- glmnet::glmnet(as.matrix(df[, -1]), df$y, standardize = FALSE)",
      sep = "\n"
    ),
    clean = paste(
      "# Clean reproducible analysis script (0 findings across all 24 rules)",
      "set.seed(2026)",
      "n <- 200L",
      "df <- data.frame(",
      "  treatment = rbinom(n, 1L, 0.5),",
      "  baseline_score = rnorm(n),",
      "  age = rnorm(n, mean = 40, sd = 8)",
      ")",
      "df$y <- 1.0 + 0.65 * df$treatment + 0.40 * df$baseline_score + rnorm(n, sd = 0.8)",
      "stopifnot(!anyNA(df))",
      "fit <- lm(y ~ treatment + baseline_score + age, data = df)",
      "summary(fit)",
      sep = "\n"
    ),
    v07_rules = paste(
      "# Focused demo of the 4 new v0.7.0 rules",
      "set.seed(42)",
      "bad_filter <- x == NA",
      "m_step <- MASS::stepAIC(lm(mpg ~ ., data = mtcars), trace = FALSE)",
      "m_pen <- glmnet::glmnet(as.matrix(mtcars[, -1]), mtcars$mpg, standardize = FALSE)",
      "m_post <- lm(y ~ treatment + followup_outcome + baseline_age, data = trial_df)",
      sep = "\n"
    ),
    quarto = paste(
      "---",
      "title: \"Quarto Statistical Pipeline\"",
      "---",
      "",
      "```{r sim-chunk}",
      "draws <- rnorm(100)",
      "ok <- mean(draws) == 0.0",
      "flag <- draws != NA_real_",
      "```",
      sep = "\n"
    )
  )
}

statci_app_mtcars <- function() {
  env <- new.env(parent = emptyenv())
  utils::data("mtcars", package = "datasets", envir = env)
  env$mtcars
}

statci_app_demo_models <- function() {
  mt <- statci_app_mtcars()
  rct_df <- withr::with_seed(2026L, {
    n <- 120L
    trt <- stats::rbinom(n, 1L, 0.5)
    age <- stats::rnorm(n, mean = 45, sd = 10)
    y <- 2.0 + 0.85 * trt + 0.04 * age + stats::rnorm(n, sd = 0.9)
    data.frame(y = y, treatment = trt, age = age)
  })
  list(
    mtcars_wt = stats::lm(mpg ~ wt, data = mt),
    mtcars_wthp = stats::lm(mpg ~ wt + hp, data = mt),
    rct_trial = stats::lm(y ~ treatment + age, data = rct_df)
  )
}

statci_app_manuscript_presets <- function(models) {
  fit_wt <- models$mtcars_wt
  sm_wt <- summary(fit_wt)$coefficients
  ci_wt <- stats::confint(fit_wt)
  b_wt <- round(sm_wt["wt", 1L], 2L)
  se_wt <- round(sm_wt["wt", 2L], 2L)
  t_wt <- round(sm_wt["wt", 3L], 2L)
  cil_wt <- round(ci_wt["wt", 1L], 2L)
  ciu_wt <- round(ci_wt["wt", 2L], 2L)

  list(
    consistent = paste(
      "<!-- statci: model=primary term=wt -->",
      sprintf(
        "Vehicle weight strongly reduced fuel economy (b = %.2f, SE = %.2f, t(30) = %.2f, 95%% CI [%.2f, %.2f], p < .001, N = 32).",
        b_wt, se_wt, t_wt, cil_wt, ciu_wt
      ),
      sep = "\n"
    ),
    stale_flip = paste(
      "<!-- statci: model=primary term=wt -->",
      "Vehicle weight increased fuel economy (b = 5.34, SE = 0.95, t(30) = 5.62, 95% CI [3.40, 7.28], p = .042, N = 50).",
      sep = "\n"
    ),
    internal_err = paste(
      "In the unmodeled subgroup summary, the focal effect was b = 0.50, SE = 0.10, t(98) = 1.25, 95% CI [0.10, 0.90], p = 1.40.",
      sep = "\n"
    )
  )
}

statci_app_multiverse_plot <- function(mv, dark = FALSE) {
  bg_col <- if (isTRUE(dark)) "#0f172a" else "#ffffff"
  panel_col <- if (isTRUE(dark)) "#1e293b" else "#f8fafc"
  fg_col <- if (isTRUE(dark)) "#f1f5f9" else "#0f172a"
  sub_col <- if (isTRUE(dark)) "#94a3b8" else "#475569"
  grid_col <- if (isTRUE(dark)) "#334155" else "#e2e8f0"
  sig_col <- if (isTRUE(dark)) "#2dd4bf" else "#0d9488"
  ns_col <- if (isTRUE(dark)) "#fb7185" else "#e76f51"

  if (rlang::is_installed("ggplot2")) {
    plt <- plot(mv)
    return(
      suppressMessages(
        plt +
          ggplot2::scale_color_manual(
            values = c("Significant" = sig_col, "Non-significant" = ns_col),
            na.value = sub_col
          ) +
          ggplot2::theme(
            plot.background = ggplot2::element_rect(fill = bg_col, colour = NA),
            panel.background = ggplot2::element_rect(fill = panel_col, colour = NA),
            panel.grid.major = ggplot2::element_line(colour = grid_col),
            panel.grid.minor = ggplot2::element_blank(),
            text = ggplot2::element_text(colour = fg_col),
            axis.text = ggplot2::element_text(colour = sub_col),
            axis.title = ggplot2::element_text(colour = fg_col),
            strip.background = ggplot2::element_rect(fill = grid_col, colour = NA),
            strip.text = ggplot2::element_text(colour = fg_col, face = "bold"),
            legend.background = ggplot2::element_rect(fill = bg_col, colour = NA),
            legend.key = ggplot2::element_rect(fill = bg_col, colour = NA),
            plot.title = ggplot2::element_text(colour = fg_col, face = "bold"),
            plot.subtitle = ggplot2::element_text(colour = sub_col)
          )
      )
    )
  }

  old_par <- graphics::par(bg = bg_col, fg = fg_col, col.axis = sub_col, col.lab = fg_col, col.main = fg_col)
  on.exit(graphics::par(old_par), add = TRUE)
  plot(mv)
  invisible(mv)
}

statci_app_kpi_card <- function(label, value, tone = c("neutral", "pass", "warn", "fail")) {
  tone <- match.arg(tone)
  shiny::div(
    class = paste("statci-kpi", paste0("statci-kpi-", tone)),
    shiny::div(class = "statci-kpi-label", as.character(label)),
    shiny::div(class = "statci-kpi-value", as.character(value))
  )
}

statci_app_css <- function() {
  paste(
    "html, body { max-width: 100%; overflow-x: hidden; }",
    ".navbar-brand { font-weight: 700; letter-spacing: -0.01em; white-space: nowrap; }",
    ".navbar .nav-link { white-space: nowrap; }",
    ".statci-hero {",
    "  background: linear-gradient(120deg, #9f1239 0%, #e76f51 55%, #0d9488 100%);",
    "  color: #ffffff; border-radius: 14px; padding: 20px 24px; margin-bottom: 18px;",
    "  box-shadow: 0 10px 24px rgba(159, 18, 57, 0.16);",
    "}",
    ".statci-hero h2 { margin: 0 0 6px 0; font-size: 1.55rem; font-weight: 700; color: #ffffff; }",
    ".statci-hero p { margin: 0; opacity: 0.94; font-size: 0.96rem; color: #fff7ed; }",
    ".statci-hero-pill {",
    "  display: inline-block; background: rgba(255,255,255,0.18); color: #ffffff;",
    "  border: 1px solid rgba(255,255,255,0.32); border-radius: 999px;",
    "  padding: 3px 12px; font-size: 0.78rem; font-weight: 600; margin-bottom: 8px;",
    "}",
    ".statci-kpi-grid {",
    "  display: grid; grid-template-columns: repeat(auto-fit, minmax(125px, 1fr));",
    "  gap: 10px; margin-bottom: 16px;",
    "}",
    ".statci-kpi {",
    "  border-radius: 10px; padding: 12px 14px; border: 1px solid #e2e8f0;",
    "  background: #ffffff; border-left: 4px solid #64748b;",
    "}",
    ".statci-kpi-pass { border-left-color: #0d9488; }",
    ".statci-kpi-warn { border-left-color: #d97706; }",
    ".statci-kpi-fail { border-left-color: #be123c; }",
    ".statci-kpi-label {",
    "  font-size: 0.74rem; text-transform: uppercase; letter-spacing: 0.05em;",
    "  color: #64748b; font-weight: 600; margin-bottom: 4px;",
    "}",
    ".statci-kpi-value { font-size: 1.3rem; font-weight: 700; color: #0f172a; }",
    ".statci-code-box {",
    "  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;",
    "  font-size: 0.84rem; background: #f8fafc; color: #0f172a;",
    "  border: 1px solid #cbd5e1; border-radius: 8px; padding: 12px;",
    "  max-height: 400px; overflow-y: auto; white-space: pre-wrap;",
    "}",
    "[data-bs-theme='dark'] .statci-kpi {",
    "  background: #1e293b; border-color: #334155;",
    "}",
    "[data-bs-theme='dark'] .statci-kpi-label { color: #94a3b8; }",
    "[data-bs-theme='dark'] .statci-kpi-value { color: #f8fafc; }",
    "[data-bs-theme='dark'] .statci-code-box {",
    "  background: #0f172a; color: #e2e8f0; border-color: #334155;",
    "}",
    "[data-bs-theme='dark'] .card { background-color: #111827; border-color: #334155; }",
    "[data-bs-theme='dark'] textarea.form-control { background-color: #0f172a; color: #f1f5f9; border-color: #334155; }",
    "[data-bs-theme='dark'] .btn-outline-secondary, [data-bs-theme='dark'] .btn-outline-dark { color: #e2e8f0; border-color: #94a3b8; }",
    "[data-bs-theme='dark'] .btn-outline-secondary:hover, [data-bs-theme='dark'] .btn-outline-dark:hover { background-color: #334155; color: #ffffff; border-color: #cbd5e1; }",
    "[data-bs-theme='dark'] .btn-outline-primary { color: #fda4af; border-color: #fb7185; }",
    "[data-bs-theme='dark'] .btn-outline-primary:hover { background-color: #e76f51; color: #ffffff; border-color: #e76f51; }",
    sep = "\n"
  )
}

statci_app_ui <- function() {
  presets <- statci_app_code_presets()
  demo_models <- statci_app_demo_models()
  ms_presets <- statci_app_manuscript_presets(demo_models)

  theme <- bslib::bs_theme(
    version = 5,
    preset = "zephyr",
    primary = "#e76f51",
    secondary = "#0d9488",
    success = "#0d9488",
    warning = "#d97706",
    danger = "#be123c"
  )

  hero <- shiny::div(
    class = "statci-hero",
    shiny::div(class = "statci-hero-pill", "statci v0.7.0 | 24 Built-in AST Rules | Offline Ready"),
    shiny::h2("Statistical CI/CD Verification Workbench"),
    shiny::p("Audit R and Quarto code, verify manuscript claims against fitted models, inspect multiverse robustness, and export standalone HTML dashboards or GitHub Actions CI pipelines.")
  )

  bslib::page_navbar(
    title = "statci Workbench",
    theme = theme,
    fillable = FALSE,
    header = shiny::tags$head(shiny::tags$style(shiny::HTML(statci_app_css()))),
    bslib::nav_panel(
      title = "24-Rule AST Linter",
      hero,
      bslib::layout_columns(
        col_widths = c(5, 7),
        fill = FALSE,
        bslib::card(
          fill = FALSE,
          bslib::card_header("Source Code & Preset Loader"),
          bslib::card_body(
            fill = FALSE,
            shiny::selectInput(
              "lint_preset",
              "Load Example Preset",
              choices = c(
                "Flawed Analysis (Multiple Rules)" = "flawed",
                "Clean Reproducible Script (0 Findings)" = "clean",
                "New v0.7.0 Rules (NA ==, Stepwise, Regularization, Post-Treatment)" = "v07_rules",
                "Quarto Document (.qmd)" = "quarto"
              ),
              selected = "flawed"
            ),
            shiny::radioButtons(
              "lint_format",
              "Document Format",
              choices = c("R script (.R)" = "r", "Quarto (.qmd)" = "qmd"),
              selected = "r",
              inline = TRUE
            ),
            shiny::textAreaInput(
              "lint_code",
              "R / Quarto Code to Audit",
              value = presets$flawed,
              rows = 12,
              width = "100%"
            ),
            shiny::div(
              class = "d-flex flex-wrap gap-2 mt-2",
              shiny::actionButton("run_lint", "Run 24-Rule AST Lint", class = "btn-primary"),
              shiny::downloadButton("download_sarif", "Download SARIF 2.1.0", class = "btn-outline-secondary")
            )
          )
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header(
            shiny::div(
              class = "d-flex justify-content-between align-items-center",
              shiny::span("AST Verification Results"),
              shiny::uiOutput("lint_badge_ui")
            )
          ),
          bslib::card_body(
            fill = FALSE,
            shiny::uiOutput("lint_kpis"),
            shiny::tableOutput("lint_table")
          )
        )
      )
    ),
    bslib::nav_panel(
      title = "Manuscript Auditor",
      bslib::layout_columns(
        col_widths = c(5, 7),
        fill = FALSE,
        bslib::card(
          fill = FALSE,
          bslib::card_header("Manuscript Claims & Reference Model"),
          bslib::card_body(
            fill = FALSE,
            shiny::selectInput(
              "ms_model_choice",
              shiny::tagList("Reference Fitted Model (", shiny::tags$code("primary"), ")"),
              choices = c(
                "mtcars: lm(mpg ~ wt)" = "mtcars_wt",
                "mtcars: lm(mpg ~ wt + hp)" = "mtcars_wthp",
                "Simulated RCT: lm(y ~ treatment + age)" = "rct_trial"
              ),
              selected = "mtcars_wt"
            ),
            shiny::selectInput(
              "ms_preset",
              "Manuscript Prose Preset",
              choices = c(
                "Stale Numbers & Sign Flip (Fails Audit)" = "stale_flip",
                "Consistent Manuscript (Passes Audit)" = "consistent",
                "Internal Arithmetic & Bounds Error (No Model Needed)" = "internal_err"
              ),
              selected = "stale_flip"
            ),
            shiny::textAreaInput(
              "ms_text",
              "Manuscript Prose / Markdown Table",
              value = ms_presets$stale_flip,
              rows = 8,
              width = "100%"
            ),
            shiny::actionButton("run_ms", "Audit Manuscript Claims", class = "btn-primary")
          )
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header(
            shiny::div(
              class = "d-flex justify-content-between align-items-center",
              shiny::span("Claim Verification & Sign-Flip Detection"),
              shiny::uiOutput("ms_badge_ui")
            )
          ),
          bslib::card_body(
            fill = FALSE,
            shiny::uiOutput("ms_kpis"),
            shiny::h6("Model Cross-Checks"),
            shiny::tableOutput("ms_checks_table"),
            shiny::h6("Internal Arithmetic & Bounds Checks"),
            shiny::tableOutput("ms_internal_table")
          )
        )
      )
    ),
    bslib::nav_panel(
      title = "Multiverse Robustness",
      bslib::layout_columns(
        col_widths = c(4, 8),
        fill = FALSE,
        bslib::card(
          fill = FALSE,
          bslib::card_header(shiny::tagList("Analytical Decision Forks (", shiny::tags$code("mtcars"), ")")),
          bslib::card_body(
            fill = FALSE,
            shiny::checkboxGroupInput(
              "mv_outliers",
              "Outlier Handling",
              choices = c(
                "None (full sample)" = "none",
                "Winsorize 5% tails" = "winsor_5pct",
                "Trim extreme 5% mpg" = "trim_5pct"
              ),
              selected = c("none", "winsor_5pct", "trim_5pct")
            ),
            shiny::checkboxGroupInput(
              "mv_covs",
              "Covariate Adjustment",
              choices = c(
                "Bivariate (wt only)" = "bivariate",
                "Adjusted (+ hp)" = "plus_hp",
                "Full (+ hp + cyl)" = "plus_hp_cyl"
              ),
              selected = c("bivariate", "plus_hp", "plus_hp_cyl")
            ),
            shiny::checkboxGroupInput(
              "mv_scale",
              "Outcome Scale",
              choices = c("Raw mpg" = "raw", "Scaled mpg (z-score)" = "zscore"),
              selected = c("raw", "zscore")
            ),
            shiny::actionButton("run_mv", "Run Multiverse Specification Curve", class = "btn-primary")
          )
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header(
            shiny::div(
              class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
              shiny::span("Specification Curve & Fork Variance Decomposition"),
              shiny::uiOutput("mv_badge_ui")
            )
          ),
          bslib::card_body(
            fill = FALSE,
            shiny::uiOutput("mv_kpis"),
            shiny::plotOutput("mv_plot", height = "460px"),
            shiny::h6("Per-Fork Variance Decomposition"),
            shiny::tableOutput("mv_fork_table")
          )
        )
      )
    ),
    bslib::nav_panel(
      title = "HTML Report & CI Export",
      bslib::layout_columns(
        col_widths = c(6, 6),
        fill = FALSE,
        bslib::card(
          fill = FALSE,
          bslib::card_header(
            shiny::div(
              class = "d-flex justify-content-between align-items-center",
              shiny::span("Unified Statistical CI/CD Report"),
              shiny::uiOutput("rep_badge_ui")
            )
          ),
          bslib::card_body(
            fill = FALSE,
            shiny::textInput(
              "rep_title",
              "Audit Report Title",
              value = "statci Interactive Verification Audit",
              width = "100%"
            ),
            shiny::tableOutput("rep_sections_table"),
            shiny::div(
              class = "d-flex flex-wrap gap-2 mt-2",
              shiny::downloadButton("download_html_report", "Download Standalone HTML Report", class = "btn-primary"),
              shiny::downloadButton("download_badge_svg", "Download Status Badge (.svg)", class = "btn-outline-secondary")
            )
          )
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header("GitHub Actions Workflow Generator Preview"),
          bslib::card_body(
            fill = FALSE,
            shiny::checkboxInput("gha_sarif", "Include SARIF 2.1.0 GitHub Code Scanning upload", value = TRUE),
            shiny::selectInput(
              "gha_fail_on",
              "CI Gate Failure Threshold",
              choices = c("Fail on errors only (fail)" = "fail", "Fail on warnings or errors (warn)" = "warn"),
              selected = "fail"
            ),
            shiny::downloadButton("download_gha_yaml", "Download statci.yaml", class = "btn-outline-primary mb-2"),
            shiny::tags$pre(class = "statci-code-box", shiny::textOutput("gha_yaml_preview"))
          )
        )
      )
    ),
    bslib::nav_spacer(),
    bslib::nav_item(
      bslib::input_dark_mode(id = "color_mode", mode = "light")
    )
  )
}

statci_app_server <- function(input, output, session) {
  presets <- statci_app_code_presets()
  demo_models <- statci_app_demo_models()
  ms_presets <- statci_app_manuscript_presets(demo_models)

  # --- Tab 1: 24-Rule AST Linter ---
  shiny::observeEvent(input$lint_preset, {
    sel <- input$lint_preset %||% "flawed"
    code_txt <- presets[[sel]] %||% presets$flawed
    fmt <- if (identical(sel, "quarto")) "qmd" else "r"
    shiny::updateTextAreaInput(session, "lint_code", value = code_txt)
    shiny::updateRadioButtons(session, "lint_format", selected = fmt)
  }, ignoreInit = TRUE)

  lint_result <- shiny::eventReactive(input$run_lint, {
    code_txt <- input$lint_code %||% ""
    fmt <- tolower(input$lint_format %||% "r")
    stat_lint_text(code_txt, format = fmt)
  }, ignoreNULL = FALSE)

  output$lint_badge_ui <- shiny::renderUI({
    shiny::HTML(statci_badge(lint_result(), format = "svg", label = "AST lint"))
  })

  output$lint_kpis <- shiny::renderUI({
    res <- lint_result()
    st <- res$status
    shiny::div(
      class = "statci-kpi-grid",
      statci_app_kpi_card("Status", toupper(st), tone = st),
      statci_app_kpi_card("Errors", res$summary$n_error, tone = if (res$summary$n_error > 0L) "fail" else "pass"),
      statci_app_kpi_card("Warnings", res$summary$n_warning, tone = if (res$summary$n_warning > 0L) "warn" else "pass"),
      statci_app_kpi_card("Total Findings", res$summary$n_findings, tone = "neutral")
    )
  })

  output$lint_table <- shiny::renderTable({
    f <- lint_result()$findings
    if (nrow(f) == 0L) {
      return(data.frame(Message = "All 24 built-in AST rules passed with zero findings."))
    }
    rules_tbl <- list_stat_rules()
    rec_map <- stats::setNames(rules_tbl$recommendation, rules_tbl$id)
    data.frame(
      Line = f$line,
      Col = f$col,
      Severity = toupper(f$severity),
      Rule = f$rule,
      Message = f$message,
      Recommendation = unname(rec_map[f$rule]),
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE, width = "100%")

  output$download_sarif <- shiny::downloadHandler(
    filename = function() "statci-lint.sarif",
    content = function(file) {
      export_statci_sarif(lint_result(), output_file = file)
    }
  )

  # --- Tab 2: Manuscript Auditor ---
  shiny::observeEvent(input$ms_preset, {
    sel <- input$ms_preset %||% "stale_flip"
    shiny::updateTextAreaInput(session, "ms_text", value = ms_presets[[sel]] %||% ms_presets$stale_flip)
  }, ignoreInit = TRUE)

  ms_result <- shiny::eventReactive(input$run_ms, {
    m_key <- input$ms_model_choice %||% "mtcars_wt"
    fit <- demo_models[[m_key]] %||% demo_models$mtcars_wt
    txt <- input$ms_text %||% ""
    audit_manuscript_text(txt, models = list(primary = fit))
  }, ignoreNULL = FALSE)

  output$ms_badge_ui <- shiny::renderUI({
    shiny::HTML(statci_badge(ms_result(), format = "svg", label = "manuscript"))
  })

  output$ms_kpis <- shiny::renderUI({
    res <- ms_result()
    st <- res$status
    n_claims <- nrow(res$checks)
    n_fail <- sum(res$checks$status == "fail") + sum(res$internal_checks$status == "fail")
    n_flips <- sum(res$checks$issue_type == "sign_flip", na.rm = TRUE)
    shiny::div(
      class = "statci-kpi-grid",
      statci_app_kpi_card("Status", toupper(st), tone = st),
      statci_app_kpi_card("Model Claims", n_claims, tone = "neutral"),
      statci_app_kpi_card("Failures", n_fail, tone = if (n_fail > 0L) "fail" else "pass"),
      statci_app_kpi_card("Sign Flips", n_flips, tone = if (n_flips > 0L) "fail" else "pass")
    )
  })

  output$ms_checks_table <- shiny::renderTable({
    chk <- ms_result()$checks
    if (nrow(chk) == 0L) {
      return(data.frame(Message = "No model-linked claims extracted (internal checks shown below)."))
    }
    data.frame(
      Line = chk$line,
      Metric = chk$metric,
      Reported = chk$reported_raw,
      Actual = fmt_num(chk$actual, 4L),
      Issue = chk$issue_type,
      Status = toupper(chk$status),
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE, width = "100%")

  output$ms_internal_table <- shiny::renderTable({
    ic <- ms_result()$internal_checks
    if (nrow(ic) == 0L) {
      return(data.frame(Message = "No internal arithmetic discrepancies detected."))
    }
    data.frame(
      Line = ic$line,
      Check = ic$check_type,
      Reported = ic$reported_expr,
      Expected = ic$expected_range,
      Status = toupper(ic$status),
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE, width = "100%")

  # --- Tab 3: Multiverse Robustness ---
  mv_result <- shiny::eventReactive(input$run_mv, {
    out_ch <- input$mv_outliers
    cov_ch <- input$mv_covs
    scl_ch <- input$mv_scale
    if (length(out_ch) == 0L) out_ch <- "none"
    if (length(cov_ch) == 0L) cov_ch <- "bivariate"
    if (length(scl_ch) == 0L) scl_ch <- "raw"

    audit_multiverse(
      data = statci_app_mtcars(),
      decisions = list(
        outliers = out_ch,
        covariates = cov_ch,
        scale = scl_ch
      ),
      fit_fn = function(d, spec) {
        if (spec$outliers == "winsor_5pct") {
          qs <- stats::quantile(d$mpg, c(0.05, 0.95))
          d$mpg <- pmin(pmax(d$mpg, qs[1L]), qs[2L])
        } else if (spec$outliers == "trim_5pct") {
          qs <- stats::quantile(d$mpg, c(0.05, 0.95))
          d <- d[d$mpg >= qs[1L] & d$mpg <= qs[2L], , drop = FALSE]
        }
        if (spec$scale == "zscore") {
          d$mpg <- as.numeric(scale(d$mpg))
        }
        form <- switch(
          spec$covariates,
          bivariate = mpg ~ wt,
          plus_hp = mpg ~ wt + hp,
          plus_hp_cyl = mpg ~ wt + hp + cyl
        )
        stats::lm(form, data = d)
      },
      param = "wt"
    )
  }, ignoreNULL = FALSE)

  output$mv_badge_ui <- shiny::renderUI({
    shiny::HTML(statci_badge(mv_result(), format = "svg", label = "multiverse"))
  })

  output$mv_kpis <- shiny::renderUI({
    mv <- mv_result()
    sm <- mv$summary
    st <- mv$status
    shiny::div(
      class = "statci-kpi-grid",
      statci_app_kpi_card("Status", toupper(st), tone = st),
      statci_app_kpi_card("Valid Specs", paste0(sm$n_valid, "/", sm$n_specs), tone = "neutral"),
      statci_app_kpi_card("Median b(wt)", fmt_num(sm$median_est, 3L), tone = "neutral"),
      statci_app_kpi_card("Sign Consistency", paste0(round(100 * sm$sign_consistency, 1L), "%"), tone = if (sm$sign_consistency >= 0.9) "pass" else "warn"),
      statci_app_kpi_card("Top Driver", sm$most_influential_fork %||% "None", tone = "neutral")
    )
  })

  output$mv_plot <- shiny::renderPlot({
    is_dark <- identical(input$color_mode, "dark")
    statci_app_multiverse_plot(mv_result(), dark = is_dark)
  })

  output$mv_fork_table <- shiny::renderTable({
    fs <- mv_result()$fork_sensitivity
    if (nrow(fs) == 0L) return(data.frame(Message = "Select at least two levels in one fork to decompose variance."))
    data.frame(
      Decision = fs$decision,
      Levels = fs$n_levels,
      Median_Range = fmt_num(fs$median_range, 4L),
      Eta_Squared = paste0(round(100 * fs$eta_squared, 1L), "%"),
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE, width = "100%")

  # --- Tab 4: Unified Report & CI Export ---
  unified_report <- shiny::reactive({
    ttl <- input$rep_title %||% "statci Interactive Verification Audit"
    if (!nzchar(trimws(ttl))) ttl <- "statci Interactive Verification Audit"
    statci_report(
      lint = lint_result(),
      manuscript = ms_result(),
      multiverse = mv_result(),
      title = ttl
    )
  })

  output$rep_badge_ui <- shiny::renderUI({
    shiny::HTML(statci_badge(unified_report(), format = "svg", label = "statci"))
  })

  output$rep_sections_table <- shiny::renderTable({
    sec <- unified_report()$sections
    data.frame(
      Pillar = sec$section,
      Status = toupper(sec$status),
      Summary = sec$detail,
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE, width = "100%")

  output$download_html_report <- shiny::downloadHandler(
    filename = function() "statci-audit-report.html",
    content = function(file) {
      render_statci_report(unified_report(), output_file = file, format = "html")
    }
  )

  output$download_badge_svg <- shiny::downloadHandler(
    filename = function() "statci-badge.svg",
    content = function(file) {
      writeLines(statci_badge(unified_report(), format = "svg", label = "statci"), con = file, useBytes = TRUE)
    }
  )

  gha_yaml_text <- shiny::reactive({
    tmp <- tempfile("statci_app_gha_")
    dir.create(tmp, recursive = TRUE)
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
    wf <- use_statci_github_action(
      path = tmp,
      fail_on = input$gha_fail_on %||% "fail",
      upload_sarif = isTRUE(input$gha_sarif),
      overwrite = TRUE
    )
    paste(readLines(wf, warn = FALSE), collapse = "\n")
  })

  output$gha_yaml_preview <- shiny::renderText({
    gha_yaml_text()
  })

  output$download_gha_yaml <- shiny::downloadHandler(
    filename = function() "statci.yaml",
    content = function(file) {
      writeLines(gha_yaml_text(), con = file, useBytes = TRUE)
    }
  )
}
