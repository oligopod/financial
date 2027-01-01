# The two states of a proposal may have different product sets. Store only
# active rows in each. Baseline ownership, prices and the log outside weight
# are copied before changing any product or the demand index.
coef.DebtFit <- function(object, ...) object@parameters

.debt_snapshot <- function(object, pre = TRUE) {
    if (pre && !is.null(object@diagnostics$before)) return(object@diagnostics$before)
    m <- object@model
    if (is(m, "LogitDebt")) {
        old <- m
        m <- new("DebtMarket", demand = "logit", conduct = "bertrand",
                 power = numeric(length(old@pricePre)),
                 financingPre = numeric(length(old@pricePre)),
                 financingPost = numeric(length(old@pricePre)))
        for (key in setdiff(slotNames(m), c("demand","conduct","power",
                                             "financingPre","financingPost")))
            slot(m, key) <- slot(old, key)
        m@slopes$priceOutside <- old@priceOutside
        m@slopes$controls <- list(focal = old@focal, control = old@control.cub)
    }
    if (is.null(m@slopes$logOutside)) {
        p <- m@slopes$referencePrices
        if (is.null(p)) p <- if (m@conduct == "auction2nd" && m@demand == "logit")
            calcMC(m) else m@pricePre
        m@slopes$logOutside <- .market_index(m, p)$logB
    }
    m@slopes$referencePrices <- NULL
    for (field in c("owner","price","debt","mc","financing")) {
        value <- slot(m, paste0(field, if (pre) "Pre" else "Post"))
        slot(m, paste0(field, "Pre")) <- slot(m, paste0(field, "Post")) <- value
    }
    names(m@pricePre) <- names(m@pricePost) <- m@labels
    m
}

# Labels identify individual rows. A product ID also addresses every
# market of that product. Refuse ambiguous matches.
.debt_rows <- function(m, keys) {
    if (anyNA(keys) || any(!nzchar(trimws(keys))) || anyDuplicated(keys))
        stop("Supply distinct nonblank names.")
    ids <- lapply(keys, function(key) {
        i <- which(m@labels == key)
        j <- which(m@productID == key)
        if (length(i) > 1L || (length(i) && length(j) && !identical(i,j)))
            stop("Ambiguous product label or ID: ", key)
        if (!length(i)) i <- j
        if (!length(i)) stop("Unknown product label or ID: ", key)
        i
    })
    if (anyDuplicated(unlist(ids))) stop("Overlapping product names.")
    ids
}

.debt_replace <- function(m, x, base, field) {
    if (is.null(x)) return(base)
    if (!is.atomic(x) || !is.null(dim(x)) || anyNA(x) ||
        (field != "ownership" && (!is.numeric(x) || any(!is.finite(x)))))
        stop("Invalid ", field, " vector.")
    if (field == "ownership") {
        if (is.numeric(x) && any(!is.finite(x))) stop("Invalid owner.")
        x <- stats::setNames(as.character(x), names(x))
        if (any(!nzchar(trimws(x)))) stop("Use nonblank owners.")
    }
    if (is.null(names(x))) {
        if (length(x) != length(base)) stop("Supply one ", field, " per active row.")
        return(unname(x))
    }
    rows <- .debt_rows(m, names(x))
    base[unlist(rows)] <- rep(unname(x), lengths(rows))
    unname(base)
}

.debt_keep <- function(m, exit) {
    n <- length(m@pricePre)
    keep <- rep(TRUE,n)
    if (is.null(exit)) return(keep)
    if (!is.null(dim(exit))) stop("Supply an exit vector.")
    if (is.logical(exit)) {
        if (length(exit) != n || anyNA(exit)) stop("Supply an active mask per row.")
        if (is.null(names(exit))) {
            keep <- exit
        } else {
            # Reuse the same row keys as ownership, quality and debt.
            # A logical mask must identify every individual fitted row.
            rows <- .debt_rows(m, names(exit))
            if (any(lengths(rows) != 1L)) stop("Use unique row labels for an exit mask.")
            keep[unlist(rows)] <- unname(exit)
        }
    } else {
        if (is.character(exit)) exit <- unlist(.debt_rows(m, exit))
        if (!is.numeric(exit) || any(!is.finite(exit)) || any(!exit %in% seq_len(n)))
            stop("Invalid exit indices.")
        keep[exit] <- FALSE
    }
    if (any(keep != keep[match(m@productID,m@productID)]))
        stop("Exit a product in every market.")
    keep
}

.debt_fields <- c("productID", "marketID", "labels", "ownerPre", "mcPre",
                  "pricePre", "debtPre", "financingPre", "power")

.debt_add <- function(m, e, markets, fallback) {
    validObject(e)
    id <- e@label
    if (id %in% c(m@labels,m@productID,m@ownerPre)) stop("Entrant needs a new product and firm ID.")
    x <- e@extras
    allowed <- c("debt", if (m@conduct == "auction2nd") "financing",
                 if (m@conduct == "bargaining") "bargpower")
    if (length(x) && (is.null(names(x)) || anyDuplicated(names(x)) ||
                     !all(names(x) %in% allowed))) stop("Unsupported entrant fields.")
    k <- length(m@mktSize)
    expand <- function(value, default, field) {
        if (!length(value)) value <- default
        if (!is.null(names(value)))
            value <- antitrust::align_market_vector(value, markets, field)
        if (length(value) == 1L) value <- rep(value,k)
        .market_vector(value,k,field)
    }
    face <- x[["debt"]]
    if (is.null(face)) face <- 0
    face <- .market_vector(face,1,"entrant debt")
    labels <- if (k == 1L) id else paste(id,markets,sep = ":")
    if (any(labels %in% c(m@labels,m@productID))) stop("Entrant labels overlap incumbents.")
    power <- expand(x[["bargpower"]], if (m@conduct == "bargaining") .5 else 0, "bargpower")
    new <- list(productID = rep(id,k), marketID = markets, labels = labels,
                ownerPre = rep(id,k), mcPre = rep(e@cost,k),
                pricePre = expand(e@priceStart, max(1.25*e@cost,fallback), "priceStart"),
                debtPre = c(face,numeric(k-1L)), power = power,
                financingPre = expand(x[["financing"]],0,"financing"))
    for (key in .debt_fields) slot(m,key) <- c(slot(m,key),new[[key]])
    m@slopes$meanval <- c(m@slopes$meanval,rep(e@meanval,k))
    m
}

# Keep simultaneous changes in the standard one-step proposal.
debt_change <- function(debt = NULL, financing = NULL, ..., label = NULL) {
    proposal <- antitrust::counterfactual(..., label = label)
    for (field in c("debt", "financing")) {
        value <- if (field == "debt") debt else financing
        if (is.null(value)) next
        .market_vector(value, length(value), field)
        if (!length(value)) stop("Supply a nonempty ", field, " vector.")
        proposal@steps[[1L]]@changes[[field]] <- value
    }
    validObject(proposal)
    proposal
}

.debt_payment <- function(m, value, base, field) {
    if (is.null(value)) return(base)
    .market_vector(value, length(value), field)
    if (!length(value)) stop("Supply a nonempty ", field, " vector.")
    if (field == "debt" && !is.null(names(value)) &&
        any(lengths(.debt_rows(m, names(value))) > 1L))
        stop("A fixed debt contribution requires a unique row label or fitted row order.")
    .debt_replace(m, value, base, field)
}

.debt_change <- function(m, x, solve = TRUE) {
    n <- length(m@pricePre)
    for (e in x$entry) {
        if (e@label %in% c(m@productID,m@labels,m@ownerPre))
            stop("Entrant needs a new product and firm ID.")
    }
    m@ownerPre <- .debt_replace(m, x$ownership, m@ownerPre, "ownership")
    .debt_check_grid(m@productID,m@marketID,m@ownerPre)
    m@debtPre <- .debt_payment(m, x[["debt"]], m@debtPre, "debt")
    m@financingPre <- .debt_payment(m, x[["financing"]], m@financingPre, "financing")
    if (!is.null(x$bargaining) && m@conduct != "bargaining") stop("Requires bargaining.")
    m@power <- .debt_replace(m, x$bargaining, m@power, "bargaining")
    cost <- .debt_replace(m, x$costs, numeric(n), "costs")
    m@mcPre <- if (m@conduct == "auction2nd" && m@demand == "logit")
        m@mcPre + cost else m@mcPre * (1 + cost)
    quality <- .debt_replace(m, x$quality, numeric(n), "quality")
    if (any(quality <= -1)) stop("Quality changes must exceed -1.")
    keep <- .debt_keep(m, x$exit)
    if (any(quality[!keep] != 0)) stop("Cannot change quality on an exiting product.")
    ces <- m@demand == "ces"
    v <- m@slopes$meanval
    m@slopes$meanval <- if (ces) v*(1+quality) else v+log1p(quality)
    # A product's exit does not extinguish debt owed by a continuing firm.
    for (firm in unique(m@ownerPre[!keep])) {
        rows <- m@ownerPre == firm
        j <- which(rows & keep)
        if (length(j)) m@debtPre[j[1]] <- m@debtPre[j[1]] + sum(m@debtPre[rows & !keep])
    }
    markets <- unique(m@marketID)
    fallback <- mean(m@pricePre)
    if (any(!keep)) {
        if (!any(keep) && !length(x$entry)) stop("At least one product must remain.")
        for (key in .debt_fields) slot(m,key) <- slot(m,key)[keep]
        m@slopes$meanval <- m@slopes$meanval[keep]
    }
    for (e in x$entry) m <- .debt_add(m,e,markets,fallback)
    n <- length(m@productID)
    .market_vector(m@mcPre,n,"production costs")
    .market_vector(m@slopes$meanval,n,"meanval",if (ces) 0 else -Inf,ces)
    if (any(m@power < 0 | m@power >= 1)) stop("Buyer powers must be in [0,1).")
    if (ces && any(m@mcPre + m@financingPre <= 0)) stop("CES requires positive effective costs.")
    effective <- m@mcPre + m@financingPre
    if (!ces && m@conduct %in% c("bertrand","bargaining")) {
        start <- effective - 1/m@slopes$alpha
        low <- m@pricePre <= effective
        m@pricePre[low] <- start[low]
    } else m@pricePre <- pmax(m@pricePre,effective)
    m@ownerPost <- m@ownerPre
    m@mcPost <- m@mcPre
    m@financingPost <- m@financingPre
    m@debtPost <- m@debtPre
    if (solve) m@pricePre <- m@pricePost <- .market_solve(m,TRUE)
    m
}

.debt_pair <- function(before, after) {
    fit <- .market_fit(after, "simulate")
    fit@diagnostics$before <- before
    fit@diagnostics$uncertainty_delta <- .debt_risk_pair(
        .market_state(before,TRUE,before@pricePre)$risk,
        .market_state(after,FALSE,after@pricePost)$risk)
    fit@parameters$priceOutside <- NULL
    fit@parameters$controls <- NULL
    fit@parameters$specified <- NULL
    fit
}

# Use the actual state transition for preflight. Prices here are starting
# values only. All product keys, obligations and demand indexes advance.
.debt_validate_steps <- function(current, counterfactual) {
    if (!is(counterfactual,"Counterfactual")) stop("Supply an antitrust counterfactual.")
    validObject(counterfactual)
    for (step in counterfactual@steps) {
        unknown <- setdiff(names(step@changes), c("ownership","costs","exit","entry","quality","bargaining",
                                                    "debt","financing"))
        if (!is.null(step@changes[["financing"]]) && current@conduct != "auction2nd")
            stop("Per-win financing requires auction2nd.")
        if (length(unknown)) stop("Unsupported debt change: ",paste(unknown,collapse=", "))
        current <- .debt_change(current, step@changes, solve = FALSE)
    }
    invisible(TRUE)
}

setMethod("validate_counterfactual","DebtFit",function(object,counterfactual) {
    .debt_validate_steps(.debt_snapshot(object), counterfactual)
})

setMethod("simulate_steps","DebtFit",function(object,last_result,steps,...) {
    if (missing(steps) || !length(steps) || length(list(...))) stop("Supply DebtFit steps.")
    current <- if (missing(last_result) || is.null(last_result)) .debt_snapshot(object) else
        .debt_snapshot(last_result,FALSE)
    .debt_validate_steps(current, new("Counterfactual", steps = steps))
    results <- vector("list",length(steps))
    for (i in seq_along(steps)) {
        next_state <- .debt_change(current,steps[[i]]@changes)
        results[[i]] <- .debt_pair(current,next_state)
        current <- next_state
    }
    list(results=results)
})

.debt_path <- function(object, cf, return_path) {
    solved <- simulate_steps(object, NULL, cf@steps)
    if (!return_path && length(cf@steps) == 1L) return(solved$results[[1L]])
    antitrust::record_history(new("CounterfactualPath", initial = object,
        steps = cf@steps, results = solved$results, diagnostics = list(fit = object)))
}

# Construct a new baseline. The default keeps production costs. Matching
# observed outcomes instead requires inversion of the target equations.
setMethod("respecify","DebtFit",function(object, demand=NULL, conduct=NULL, ...,
        parameters=NULL, meanval=NULL, alpha=NULL, gamma=NULL, mcPre=NULL,
        debtPre=NULL, ownerPre=NULL, bargpowerPre=NULL, financingPre=NULL,
        mktSize=NULL, shareOutParm=NULL, preserve=c("costs","baseline"),
        at=NULL) {
    if (length(list(...))) stop("Unsupported DebtFit respecification.")
    m <- .debt_snapshot(object)
    n <- length(m@productID)
    k <- length(m@mktSize)
    if (is.null(demand)) demand <- m@demand
    if (is.null(conduct)) conduct <- m@conduct
    source <- m
    spec <- model_spec("debt", demand, conduct)
    preserve <- match.arg(preserve)
    transition <- model_transition(model_spec("debt",m@demand,m@conduct), spec, preserve)
    baseline <- preserve == "baseline"
    change <- demand != m@demand
    if (k > 1L && transition$single_market) stop("This debt game requires a single market.")
    if (baseline && !all(vapply(list(parameters,meanval,mcPre,debtPre,ownerPre,mktSize,
                                     shareOutParm,at), is.null, logical(1))))
        stop("Baseline conversion accepts only the target slope, bargaining power and financing.")
    if (baseline && !change && (!is.null(alpha) || !is.null(gamma)))
        stop("Baseline conversion within demand retains the source slope.")
    require_power <- "bargpowerPre" %in% transition$required_arguments
    if (require_power && is.null(bargpowerPre))
        stop("Supply bargpowerPre to convert the baseline to bargaining.")
    if (!is.null(bargpowerPre) && conduct != "bargaining") stop("bargpowerPre requires bargaining.")
    if (!is.null(parameters)) {
        keys <- c("meanval","alpha","gamma","shareOutParm","referencePrices","logOutside")
        if (!is.list(parameters) || !length(parameters) || is.null(names(parameters)) ||
            anyDuplicated(names(parameters)) || !all(names(parameters) %in% keys) ||
            !is.null(meanval) || !is.null(alpha) || !is.null(gamma) || !is.null(shareOutParm))
            stop("Supply a parameters list or individual demand parameters.")
        meanval <- parameters$meanval
        alpha <- parameters$alpha
        gamma <- parameters$gamma
        shareOutParm <- parameters$shareOutParm
    }
    translate <- change && is.null(meanval) && is.null(mktSize) && !baseline
    if (!is.null(at) && !translate) stop("Use at only for a fixed-cost demand conversion.")
    if (change) {
        key <- if (demand == "ces") "gamma" else "alpha"
        if (is.null(switch(key, gamma = gamma, alpha = alpha)))
            stop("Changing demand requires the target slope ", key, ".")
        if (xor(is.null(meanval),is.null(mktSize))) stop("Supply both meanval and mktSize or neither.")
        if (translate && (!is.null(parameters$referencePrices) || !is.null(parameters$logOutside) ||
                          !is.null(shareOutParm)))
            stop("Automatic demand conversion retains the outside law. Use at for reference prices.")
        m@slopes <- list(meanval=rep(NA_real_, n))
    }
    if (conduct != m@conduct) {
        power <- if (require_power) NA_real_ else if (conduct == "bargaining") .5 else 0
        m@power <- rep(power,n)
        m@financingPre <- numeric(n)
    }
    m@conduct <- spec$conduct
    m@demand <- spec$demand
    if ((demand == "ces" && !is.null(alpha)) || (demand == "logit" && !is.null(gamma)))
        stop("Use alpha for Logit and gamma for CES.")
    sorted <- function(x) {
        if (is.null(names(x))) return(x)
        if (length(x) != k || !setequal(names(x),unique(m@marketID)))
            stop("Name each slope by market ID.")
        x[unique(m@marketID)]
    }
    if (!is.null(alpha)) {
        m@slopes$alpha <- .market_vector(sorted(alpha),k,"alpha",-Inf)
        if (any(alpha >= 0)) stop("Each alpha must be negative.")
    }
    if (!is.null(gamma)) m@slopes$gamma <- .market_vector(sorted(gamma),k,"gamma",1,TRUE)
    if (!is.null(mktSize)) m@mktSize <- .debt_market_size(mktSize,unique(m@marketID))
    if (!is.null(shareOutParm)) m@shareOutParm <- .market_vector(shareOutParm,2,"shareOutParm",0,TRUE)
    replace <- function(x,base,key) .debt_replace(m,x,base,key)
    m@slopes$meanval <- replace(meanval,m@slopes$meanval,"meanval")
    m@mcPre <- replace(mcPre,m@mcPre,"mcPre")
    m@ownerPre <- replace(ownerPre,m@ownerPre,"ownership")
    m@debtPre <- .market_vector(replace(debtPre,m@debtPre,"debtPre"),n,"debtPre")
    if (!is.null(financingPre) && conduct != "auction2nd") stop("financingPre requires auction2nd.")
    m@financingPre <- .market_vector(replace(financingPre,m@financingPre,"financingPre"),n,"financingPre")
    if (!is.null(parameters$logOutside) && !is.null(parameters$referencePrices))
        stop("Supply one outside benchmark.")
    if (!is.null(parameters$logOutside))
        m@slopes$logOutside <- .market_vector(sorted(parameters$logOutside),k,"logOutside",-Inf)
    if (!is.null(parameters$referencePrices)) m@slopes$logOutside <- .market_index(m,
        .market_vector(parameters$referencePrices,n,"referencePrices",0,TRUE))$logB
    if (baseline) {
        m@power <- .market_vector(replace(bargpowerPre,m@power,"bargaining"),n,"bargpowerPre")
        if (any(m@power >= 1)) stop("Buyer powers must be in [0,1).")
        m <- .debt_translate_baseline(source,m)
    } else {
        if (translate) {
            p <- if (is.null(at)) source@pricePre else
                .market_vector(.debt_replace(source,at,rep(NA_real_,n),"at"),n,"at",0,TRUE)
            m <- .debt_translate_costs(source,m,p)
            transition$at <- p
        }
        m <- .debt_change(m,list(bargaining=bargpowerPre))
    }
    out <- .market_fit(m,"respecify")
    if (change || source@conduct != conduct || baseline) {
        # Overrides are explicit respecifications, not retained primitives.
        supplied <- list(meanval=meanval, alpha=alpha, gamma=gamma, mktSize=mktSize,
            mcPre=mcPre, debtPre=debtPre, ownerPre=ownerPre, shareOutParm=shareOutParm,
            bargpowerPre=bargpowerPre, financingPre=financingPre,
            logOutside=parameters$logOutside, referencePrices=parameters$referencePrices)
        transition$supplied <- names(supplied)[!vapply(supplied,is.null,logical(1))]
        transition$retain <- setdiff(transition$retain,transition$supplied)
        if (change && !translate && !baseline) {
            transition$kind <- "explicit"
            transition$derived <- character()
        }
        out@diagnostics$transition <- transition
    }
    out@parameters$priceOutside <- NULL
    out@parameters$controls <- out@parameters$specified <- NULL
    out
})

update.DebtFit <- function(object, ..., evaluate=TRUE) {
    args <- object@diagnostics$calibration_args
    replacements <- list(...)
    if (length(replacements) && (is.null(names(replacements)) ||
        any(!nzchar(names(replacements))) || anyDuplicated(names(replacements))))
        stop("Use distinct named updates.")
    if (any(names(replacements) %in% c("spec","demand","conduct","variant")))
        stop("Use respecify() to change the model.")
    if (is.null(args)) {
        call <- as.call(c(list(quote(antitrust::respecify),object),replacements))
    } else {
        args[names(replacements)] <- replacements
        call <- as.call(c(list(quote(antitrust::calibrate_model)),args))
    }
    if (isTRUE(evaluate)) eval(call) else call
}
