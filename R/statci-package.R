#' statci: Statistical Verification, Calibration, and Manuscript Auditing
#'
#' Automated continuous integration and verification workflows for statistical R
#' pipelines, methods packages, and Quarto/R Markdown/LaTeX manuscripts.
#'
#' @section Verification Pillars:
#' - **AST Statistical Linter & PR Diff Linting**: [stat_lint()],
#'   [stat_lint_text()], [stat_lint_dir()], [stat_lint_diff()],
#'   [list_stat_rules()], [new_stat_rule()], [register_stat_rule()],
#'   [export_statci_sarif()].
#' - **Estimator Calibration, SBC, Power & Parallel RNG**: [audit_estimator()],
#'   [audit_sbc()], [audit_power_curve()], [check_parallel_rng()],
#'   [statci_parallel_apply()].
#' - **Manuscript-to-Code Consistency Auditor**: [audit_manuscript()],
#'   [audit_manuscript_text()].
#' - **Adversarial Sensitivity & Multiverse Robustness**: [audit_sensitivity()],
#'   [audit_multiverse()].
#' - **Orchestration, Reports, Badges, Pre-Commit & Shiny Workbench**: [read_statci_config()],
#'   [statci_audit_project()], [statci_report()], [render_statci_report()],
#'   [statci_check_gate()], [use_statci_github_action()],
#'   [use_statci_precommit()], [statci_badge()], [statci_app()],
#'   [run_statci_app()].
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom rlang %||% .data
#' @importFrom tibble as_tibble tibble
## usethis namespace: end
NULL

#' @export
tibble::as_tibble
