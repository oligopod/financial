# Economic assumptions and the type of fit determine which steps can run.
#' @importFrom antitrust model_capabilities
#' @exportMethod model_capabilities
setMethod("model_capabilities", "DebtFit", function(object) {
    conduct <- object@spec$conduct
    conditions <- c(
        entry = "Use a fresh product and owner ID. Entry follows incumbent changes in every market.",
        exit = "Remove the product in every market. Named logical masks must cover every active row.",
        debt = "Use debt_change() with fixed payments by row, before exit.",
        costs = if (conduct == "auction2nd" && object@spec$demand == "logit")
            "Supply additive bid cost changes." else "Supply proportional changes in production costs.")
    blocked <- character()
    if (conduct == "bargaining")
        conditions["bargaining"] <- "Supply buyer powers in [0, 1)."
    else blocked["bargaining"] <- "Requires bargaining conduct."
    if (conduct == "auction2nd")
        conditions["financing"] <- "Use debt_change() with nonnegative per-win charges."
    else blocked["financing"] <- "Only second-score auctions have per-win charges."
    antitrust::capability_table(c("ownership", "quality", "path", "welfare"),
                               conditions, blocked)
})

#' @exportMethod model_capabilities
setMethod("model_capabilities", "BankFit", function(object) {
    antitrust::capability_table(
        conditional = c(ownership = "Merge exactly two banks in one step with a complete ownership vector."),
        unavailable = c(path = "BankFit compares separate and pooled treasuries for one merger.",
                        entry = "A different bank footprint requires a new fit.",
                        exit = "A different bank footprint requires a new fit.",
                        quality = "Demand changes require a new bank fit."))
})
