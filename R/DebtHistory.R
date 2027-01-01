# Each step result compares two potentially different product rosters.
# Rebase only the realized roster, with no previous comparison or new solve.
setMethod("restore_market", "DebtFit", function(object, result = NULL) {
    if (is.null(result)) return(object)
    fit <- .market_fit(.debt_snapshot(result, FALSE), "market_at")
    # Preserve the public demand coefficients. The internal Logit model
    # also carries solver controls that respecify() cannot accept.
    fit@parameters <- result@parameters
    fit
})
