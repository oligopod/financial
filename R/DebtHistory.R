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

.debt_audit_rows <- function(m, pre) {
    data.frame(label = m@labels, product = m@productID, market = m@marketID,
        firm = if (pre) m@ownerPre else m@ownerPost,
        fixed_debt = if (pre) m@debtPre else m@debtPost,
        financing = if (pre) m@financingPre else m@financingPost,
        physical_cost = if (pre) m@mcPre else m@mcPost,
        buyer_power = m@power, mean_utility = m@slopes$meanval,
        row.names = NULL)
}

# Build the expected ledger from the previous market and the proposal.
# Share the parser for row keys but do not run the step or the solver.
.debt_expected_rows <- function(m, x) {
    rows <- .debt_audit_rows(m, FALSE)
    n <- nrow(rows)
    replace_rows <- function(base, values) {
        if (is.null(values)) return(base)
        if (is.null(names(values))) {
            if (length(values) != n) stop("Expected one value per active row.")
            return(values)
        }
        index <- .debt_rows(m, names(values))
        base[unlist(index)] <- rep(values, lengths(index))
        base
    }
    if (!is.null(x$ownership)) {
        owners <- stats::setNames(as.character(x$ownership), names(x$ownership))
        rows$firm <- replace_rows(rows$firm, owners)
    }
    rows$fixed_debt <- replace_rows(rows$fixed_debt, x$debt)
    rows$financing <- replace_rows(rows$financing, x$financing)
    rows$buyer_power <- replace_rows(rows$buyer_power, x$bargaining)
    delta <- replace_rows(numeric(n), x$costs)
    additive <- m@conduct == "auction2nd" && m@demand == "logit"
    rows$physical_cost <- if (additive) rows$physical_cost + delta else
        rows$physical_cost * (1 + delta)
    q <- replace_rows(numeric(n), x$quality)
    rows$mean_utility <- if (m@demand == "ces") rows$mean_utility * (1 + q) else
        rows$mean_utility + log1p(q)

    keep <- rep(TRUE, n)
    if (is.logical(x$exit)) keep <- replace_rows(keep, x$exit)
    else if (is.character(x$exit)) keep[unlist(.debt_rows(m, x$exit))] <- FALSE
    else if (is.numeric(x$exit)) keep[x$exit] <- FALSE
    # Route each departing contribution to the first surviving row of
    # its new owner. Omit obligations when that owner leaves entirely.
    departing <- rows[!keep, ]
    rows <- rows[keep, ]
    targets <- match(departing$firm, rows$firm)
    for (k in which(!is.na(targets))) {
        j <- targets[k]
        rows$fixed_debt[j] <- rows$fixed_debt[j] + departing$fixed_debt[k]
    }

    markets <- unique(m@marketID)
    term <- function(value, default) {
        if (!length(value)) return(default)
        if (is.null(names(value))) value else value[markets]
    }
    allowed <- c("debt", if (m@conduct == "auction2nd") "financing",
                 if (m@conduct == "bargaining") "bargpower")
    for (e in x$entry) {
        if (length(e@extras) && (is.null(names(e@extras)) ||
            anyDuplicated(names(e@extras)) || !all(names(e@extras) %in% allowed)))
            stop("Unsupported entrant fields")
        id <- e@label
        labels <- if (length(markets) == 1L) id else paste(id, markets, sep = ":")
        debt <- numeric(length(markets))
        if (length(e@extras$debt)) debt[1] <- e@extras$debt
        rows <- rbind(rows, data.frame(label = labels, product = id, market = markets,
            firm = id, fixed_debt = debt,
            financing = term(e@extras$financing, 0), physical_cost = e@cost,
            buyer_power = term(e@extras$bargpower, if (m@conduct == "bargaining") .5 else 0),
            mean_utility = e@meanval, row.names = NULL))
    }
    rows
}

.audit_transition.DebtFit <- function(object, path, i, add) {
    fields <- c("ownership", "costs", "entry", "exit", "quality", "bargaining", "debt", "financing")
    for (field in setdiff(names(path@steps[[i]]@changes), fields))
        add(field, NULL, NULL)
    previous <- if (i == 1L) .debt_snapshot(path@initial) else path@results[[i - 1L]]@model
    before <- object@diagnostics$before
    after <- object@model
    compare_rows <- function(actual, expected, prefix = "") {
        for (key in names(expected))
            add(paste0(prefix, key), actual[[key]], expected[[key]], expected$label,
                monetary = key == "fixed_debt")
    }
    compare_rows(.debt_audit_rows(before, TRUE), .debt_audit_rows(previous, FALSE), "before_")
    add("before_price", before@pricePre, previous@pricePost, previous@labels)
    expected <- .debt_expected_rows(previous, path@steps[[i]]@changes)
    compare_rows(.debt_audit_rows(after, FALSE), expected)
    add("reported_mean_utility", object@parameters$meanval, expected$mean_utility, expected$label)
    add("effective_cost", after@mcPost + after@financingPost,
        expected$physical_cost + expected$financing, expected$label)
    slope <- if (previous@demand == "ces") "gamma" else "alpha"
    for (prefix in c("before_", "")) {
        m <- if (nzchar(prefix)) before else after
        add(paste0(prefix, "demand"), m@demand, previous@demand)
        add(paste0(prefix, "conduct"), m@conduct, previous@conduct)
        add(paste0(prefix, "market_size"), m@mktSize, previous@mktSize)
        add(paste0(prefix, "outside_law"), m@shareOutParm, previous@shareOutParm)
        add(paste0(prefix, "outside_weight"), m@slopes$logOutside, previous@slopes$logOutside)
        add(paste0(prefix, "demand_slope"), m@slopes[[slope]], previous@slopes[[slope]])
    }
}
