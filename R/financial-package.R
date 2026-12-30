#' Counterfactual Analysis of Mergers, Default Risk, and Liquidity Pooling
#'
#' Compare merger counterfactuals using one of two models. In the debt model,
#' vary debt payments to study prices and default risk under limited liability.
#' In the bank model, compare separate and pooled treasuries under the same
#' ownership to isolate the effect of liquidity pooling on loan and deposit rates.
#'
#' Use financial::model_spec() with antitrust::calibrate_model() for debt
#' or antitrust::specify_model() for banks. Inspect a simulated fit with
#' financial_results() and checkEquilibrium().
#'
#' Choose a task guide with `vignette("debt-default-merger", package = "financial")`
#' or `vignette("bank-liquidity-merger", package = "financial")` in a source
#' bundle built with vignettes. The repository README links readable source guides
#' when an installation omits rendered vignettes.
#'
#' Debt inputs are product-row payment contributions summed by owner. Bank inputs
#' use supplied point estimates or draws; no Stan toolchain is needed for numeric
#' vector/matrix/data.frame inputs. Both families support single-step `simulate()`;
#' debt fits also support sequential scenarios and conversion through
#' `respecify()`. See [model_transition()].
#'
#' @seealso [debt_fit()], [bank_fit()], [logit.debt()]
#' @keywords internal
"_PACKAGE"

## Quiet R CMD check NOTEs for dplyr non-standard-evaluation column names used
## in summary(LogitDebt).
utils::globalVariables(c(
  "ownerPre", "ownerPost", "marketID", "outputPre", "outputPost",
  "markupPre", "markupPost", "qPre", "qPost", "leverage",
  "Pre-Merger HHI", "Post-Merger HHI", "HHI Change", "HHI Debt Change",
  "Pre-Merger Debt HHI", "Post-Merger Debt HHI"
))

## usethis namespace: start
## usethis namespace: end
NULL
