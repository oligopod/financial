#' Prices, shares, costs and margins under limited liability
#'
#' `calcShares`, `calcSlopes`, `calcPrices`, `calcMC`, `calcMargins` methods
#' for the `LogitDebt` class. See [debt-games] for other models.
#' Limited liability enters the demand
#' layer via the `s0Focal` default-threshold (profit = debt boundary),
#' reshaping conditional logit shares through partial-Beta integrals.
#' Zero-survival regimes
#' have no defined conditional shares and produce a structured error.
#'
#' @name LogitDebt-methods
#' @param object A `LogitDebt` model or the `DebtFit` returned by [debt_fit()]
#'   or [antitrust::simulate()]. Both contain the pre- and post-merger states.
#'   Demand calibration with `calcSlopes()` takes a `LogitDebt` model.
#' @param pre when `TRUE`, computes equilibrium prices/shares/margins
#'   under the pre-merger regime. When `FALSE`, calculates the post-merger
#'   equivalent. Default is `TRUE`.
#' @param revenue when `TRUE`, computes revenue shares. When `FALSE`,
#'   calculates quantity shares. Default is `FALSE`.
#' @param insideOnly when `TRUE`, returns the conditional (inside-good) share
#'   only, without reshaping by the outside-share default threshold.
#' @param outSideOnly when `TRUE`, returns each firm's sales-weighted
#'   outside share by market. For default probabilities use
#'   `financial_results()` on a simulated debt fit.
#' @param level when `TRUE`, computes margins in dollars. When `FALSE`,
#'   calculates margins as a proportion of prices. Default is `FALSE`.
#' @param isMax if `TRUE`, runs a numerical check (via `numDeriv::genD`) of
#'   whether the computed equilibrium price vector is a local profit
#'   maximum. Default is `FALSE`.
#' @param ... additional arguments passed through to [BB::BBsolve()].
#' @return `calcSlopes` returns a `LogitDebt` object containing estimated
#'   slopes. `calcShares`/`calcPrices`/`calcMC`/`calcMargins` return the
#'   corresponding named numeric vector (or, for `calcShares(outSideOnly =
#'   TRUE)`, a market-by-firm matrix).
#' @include DebtClasses.R
NULL

# Debt conditioning is defined only when there is positive solvent mass.
# Keep these conditions distinguishable for callers without changing the
# banking module's shared numerical primitives or inventing default outcomes.
.debt_stop <- function(kind, message) {
    stop(structure(list(message = message, call = NULL),
        class = c(paste0("financial_", kind), "error", "condition")))
}

# U is the outside share at fitted premerger prices. Holding outside utility
# fixed gives current share V with logit(V) = logit(U) - log(B/B_pre),
# where B is the market sum of exponentiated inside utilities.
.debt_shift <- function(x, shift) {
    if (all(shift == 0)) return(x)
    stats::plogis(stats::qlogis(pmin(1, pmax(0, x))) + shift)
}

# Partial moments up to a premerger cutoff in U; see .debt_focal_table().
# For G the integrand is 1-V, for H it is V(1-V).
.debt_partial_moment <- function(shape, shift, h) {
    table <- .debt_focal_table(shape, shift, few = TRUE)
    column <- if (h) "h" else "g"
    function(x) unname(table(x)[, column])
}

# Integration tolerances. The class prototype stored in every model
# (pcubature, relTol 1e-5, absTol 2e-5) predates these rules and is read as
# "unset", so existing fits keep the default accuracy. Explicit values are
# honored. The quadrature is deterministic, so cubature settings no longer apply.
.debt_integration_tolerance <- function(control, n) {
    legacy <- list(method = "pcubature", nVec = 1024L, relTol = 1e-5, absTol = 2e-5, maxEval = 10^6)
    # Only the complete historical prototype denotes an unset control.
    # A caller can request either of its tolerances explicitly.
    if (identical(control, legacy)) control <- list()
    explicit <- function(field) !is.null(control[[field]])
    if (any(vapply(c("method", "nVec", "maxEval"), explicit, logical(1))) && !isTRUE(.debt_rule$warned)) {
        .debt_rule$warned <- TRUE
        warning("control.cub method, nVec and maxEval are ignored: debt moments use fixed ",
                "Gauss-Kronrod panels (one or two markets) or FFT convolution (three or more). ",
                "Use relTol and absTol to set accuracy.", call. = FALSE)
    }
    rel <- if (explicit("relTol")) control$relTol else if (n >= 3L) 1e-7 else 1e-9
    abs <- if (explicit("absTol")) control$absTol else 1e-14
    if (!is.numeric(rel) || !is.numeric(abs) || length(rel) != 1L || length(abs) != 1L || !is.finite(rel) || rel <= 0 ||
        !is.finite(abs) || abs < 0) {
        .debt_stop("integration_failure", "invalid integration tolerances")
    }
    c(rel = unname(rel), abs = unname(abs))
}

# Integrate E[(1-V_m) 1{profit >= debt}] and its V_m-weighted counterpart.
# All solvent boundaries use current shares, all probabilities use the
# calibrated premerger distribution. Every market retains its own moments.
# One market is closed form; two markets use fixed Gauss-Kronrod panels
# (.debt_two_market_moments); three or more use an FFT leave-one-out
# convolution (.debt_convolution_moments).
.debt_survival_moments <- function(profit, debt, shape, focal = 1L, control = list(),
                                   risk = FALSE, log_ratio = numeric(length(profit))) {
    n <- length(profit)
    if (any(!is.finite(profit)) || !is.finite(debt) || debt < 0 ||
        length(shape) != 2L || any(!is.finite(shape)) || any(shape <= 0)) {
        .debt_stop("equilibrium_failure", "invalid profit, debt or Beta parameters")
    }
    if (length(focal) != 1L || !is.finite(focal) || focal != as.integer(focal) ||
        focal < 1 || focal > n) {
        .debt_stop("equilibrium_failure", "focal must identify a market")
    }
    if (length(log_ratio) != n || any(!is.finite(log_ratio)))
        .debt_stop("equilibrium_failure", "invalid market utility change")
    tolerance <- .debt_integration_tolerance(control, n)
    # No default occurs with zero debt and nonnegative conditional profits,
    # but the unconditional pricing moments still move with prices.
    if (debt == 0 && all(profit >= 0)) {
        if (risk) return(c(threshold = if (n == 1L) 1 else NA_real_, default = 0))
        full <- function(h) vapply(log_ratio, function(r)
            .debt_partial_moment(shape, r, h)(1), numeric(1))
        return(list(g = full(FALSE), h = full(TRUE)))
    }
    if (sum(pmax(profit, 0)) <= debt) {
        .debt_stop("zero_survival", "default conditioning has zero solvent probability")
    }
    # A zero-profit coordinate is independent of the solvent event. Integrate
    # only the active dimensions and scale the other moments by survival
    # directly, since 1 - default can round away a small positive mass.
    if (any(profit == 0)) {
        active <- which(profit != 0)
        a <- profit[active]
        lr <- log_ratio[active]
        axis <- match(focal, active, nomatch = which.max(a))
        if (a[axis] <= 0) axis <- which.max(a)
        if (risk) {
            ans <- .debt_survival_moments(a, debt, shape, axis, control, TRUE, lr)
            ans["threshold"] <- NA_real_
            return(ans)
        }
        z <- .debt_survival_moments(a, debt, shape, axis, control, FALSE, lr)
        survival <- if (length(a) == 1L) {
            .debt_logit_cdf(log(a - debt) - log(debt) + lr, shape)
        } else if (length(a) == 2L) {
            .debt_two_market_moments(a, debt, shape, lr, axis, TRUE,
                tolerance[["rel"]], tolerance[["abs"]])
        } else {
            .debt_many_market_moments(a, debt, shape, lr, TRUE,
                tolerance[["rel"]], 0)
        }
        if (!is.finite(survival) || survival <= 0 || survival > 1 + 1e-12)
            .debt_stop("integration_failure", "unresolved active-market survival")
        full <- .debt_survival_moments(profit[-active], 0, shape, log_ratio = log_ratio[-active])
        g <- h <- numeric(n)
        g[active] <- z$g
        h[active] <- z$h
        g[-active] <- full$g * survival
        h[-active] <- full$h * survival
        if (any(g <= 0)) .debt_stop("integration_failure", "unresolved inactive-market moments")
        return(list(g = g, h = h))
    }
    if (!risk && n == 2L && all(log_ratio == 0) && all(shape == 1) && all(profit >= 0)) {
        # Integrate over the solvent part of the uniform unit square. At
        # outside share u in the first market, the second ranges from 0 to
        # v. Between cutoff crossings each integrand is at most cubic, so
        # two-point Gauss integration on each interval is exact.
        axis <- order(profit)
        a <- profit[axis[1]]
        b <- profit[axis[2]]
        surplus <- sum(profit) - debt
        edges <- c(0, 1)
        if (a > 0) edges <- sort(unique(pmax(0, pmin(1, c(edges, (surplus - b) / a, surplus / a)))))
        half <- diff(edges) / 2
        mid <- edges[-length(edges)] + half
        u <- c(mid - half / sqrt(3), mid + half / sqrt(3))
        weight <- rep(half, 2)
        v <- pmin(1, pmax(0, (surplus - a * u) / b))
        g <- c(sum(weight * (1-u) * v), sum(weight * v * (1-v/2)))
        h <- c(sum(weight * u * (1-u) * v), sum(weight * v^2 * (.5-v/3)))
        if (any(g <= 0)) .debt_stop("integration_failure", "positive solvent mass could not be resolved numerically")
        return(list(g = g[order(axis)], h = h[order(axis)]))
    }
    # A single market has a scalar default boundary. Integrate the upper
    # tail directly so small risks are not lost to cancellation.
    if (risk && n == 1L) {
        cutoff <- (profit[1] - debt) / profit[1]
        # Work with the smaller tail to avoid rounding a boundary to one.
        log_odds <- log(debt) - log(profit[1] - debt) - log_ratio
        default <- .debt_logit_cdf(-log_odds, shape, lower.tail = FALSE)
        return(c(threshold = unname(cutoff), default = unname(default)))
    }
    axis <- if (profit[focal] > 0) focal else which.max(profit)
    if (n == 1L) {
        y <- log(profit - debt) - log(debt) + log_ratio
        value <- .debt_focal_table(shape, log_ratio, few = TRUE)(stats::plogis(y), y)
        g <- value[, "g"]
        h <- value[, "h"]
    } else {
        value <- if (n == 2L) {
            .debt_two_market_moments(profit, debt, shape, log_ratio, axis, risk,
                tolerance[["rel"]], tolerance[["abs"]])
        } else {
            .debt_many_market_moments(profit, debt, shape, log_ratio, risk,
                tolerance[["rel"]], tolerance[["abs"]])
        }
        if (risk) {
            if (!is.finite(value) || value < -tolerance[["abs"]] - 1e-12 ||
                value > 1 + tolerance[["abs"]] + 1e-12)
                .debt_stop("integration_failure", "invalid joint survival probability")
            return(c(threshold = NA_real_, default = max(0, min(1, 1 - value))))
        }
        g <- value$g
        h <- value$h
    }
    if (any(!is.finite(c(g, h))) || any(g <= 0) || any(h < 0) || any(h > g)) {
        .debt_stop("integration_failure", "positive solvent mass could not be resolved numerically")
    }
    list(g = unname(g), h = unname(h))
}

# Refine the joint fit on comparable scales. A small change in the raw
# objective can stop L-BFGS-B before it resolves the Beta concentration.
.debt_refine_beta <- function(first, criterion, lower, upper, nMarkets) {
    slopes <- seq_len(nMarkets)
    shape <- first$par[-slopes]
    start <- c(log(-first$par[slopes]), log(shape[1] / shape[2]), log(sum(shape)))
    unpack <- function(z) {
        # Avoid a log/exp round trip at the original parameter bounds.
        if (identical(z, start)) return(first$par)
        odds <- z[nMarkets + 1L]
        concentration <- exp(z[nMarkets + 2L])
        c(-exp(z[slopes]), concentration * stats::plogis(c(odds, -odds)))
    }
    objective <- function(z) {
        theta <- unpack(z)
        if (any(!is.finite(theta)) || any(theta < lower) || any(theta > upper)) return(Inf)
        # A trial may have unresolved solvent mass even when the first fit is
        # valid. Reject that trial without relaxing the model's error checks.
        tryCatch(criterion(theta),
                 financial_zero_survival = function(e) Inf,
                 financial_integration_failure = function(e) Inf,
                 financial_equilibrium_failure = function(e) Inf)
    }
    refined <- stats::optim(start, objective, method = "Nelder-Mead",
                            control = list(maxit = 5000, reltol = 1e-12))
    if (refined$convergence == 0L && is.finite(refined$value) &&
        refined$value <= first$value) {
        refined$par <- unpack(refined$par)
        return(refined)
    }
    first
}

# With a fixed outside-share law in one market, every product of an owner
# earns the same dollar markup d. Its FOC identifies k = -1 / alpha as
# d * (1 - S_f * (1 - h/g)). Solvent support and h/g both grow with d,
# so each firm has a unique markup at each feasible k.
.debt_partial_one_market <- function(object, inverse_slope = NULL) {
    price <- object@prices
    share <- object@shares / sum(object@shares)
    size <- object@mktSize
    if (length(unique(object@marketID)) != 1L || any(!is.finite(object@shareOutParm)) ||
        all(is.na(object@margins)) || any(is.infinite(object@margins) | is.nan(object@margins))) {
        .debt_stop("equilibrium_failure", "partial margins require one market, a fixed outside-share law and finite observed margins")
    }
    if (any(!is.finite(price) | price <= 0 | !is.finite(share) | share <= 0) ||
        !is.finite(size) || size <= 0) {
        .debt_stop("equilibrium_failure", "partial margins require positive prices, shares and market size")
    }
    owner <- factor(object@ownerPre)
    firm_share <- as.numeric(tapply(share, owner, sum))
    debt <- as.numeric(tapply(object@debtPre, owner, sum, na.rm = TRUE))
    max_markup <- as.numeric(tapply(price, owner, min))
    min_markup <- debt / (size * firm_share)
    if (any(min_markup >= max_markup)) {
        .debt_stop("equilibrium_failure", "no solvent markup is compatible with nonnegative costs")
    }
    implied_k <- function(d, f) {
        # Far from the root, both unnormalized moments may underflow for
        # a concentrated Beta law. Their log ratio stays well defined.
        cutoff <- if (debt[f] == 0) 1 else 1 - min_markup[f] / d
        outside <- 0
        if (cutoff > 0) {
            a <- object@shareOutParm[1]
            b <- object@shareOutParm[2]
            outside <- a / (a + b + 1) * exp(
                stats::pbeta(cutoff, a + 1, b + 1, log.p = TRUE) -
                stats::pbeta(cutoff, a, b + 1, log.p = TRUE))
        }
        d * (1 - firm_share[f] * (1 - outside))
    }
    firms <- seq_along(debt)
    # At the open solvency boundary h/g tends to zero. Use that limit
    # only to bracket a root, never to condition on zero survival.
    k_min <- min_markup * (1 - firm_share)
    k_max <- vapply(firms, function(f) implied_k(max_markup[f], f), numeric(1))
    lower <- max(0, k_min)
    upper <- min(k_max)
    if (lower > upper || upper <= max(k_min)) {
        .debt_stop("equilibrium_failure", "firm solvency and cost bounds admit no common demand slope")
    }
    fitted_markup <- function(k) {
        firm_markup <- vapply(firms, function(f) {
            if (k == k_min[f]) return(min_markup[f])
            if (k == k_max[f]) return(max_markup[f])
            stats::uniroot(function(d) implied_k(d, f) - k,
                c(min_markup[f], max_markup[f]), f.lower = k_min[f] - k,
                f.upper = k_max[f] - k, tol = max_markup[f] * 1e-12)$root
        }, numeric(1))
        firm_markup[as.integer(owner)]
    }
    if (is.null(inverse_slope) && lower == upper) inverse_slope <- upper
    if (!is.null(inverse_slope)) {
        # calcMC() reconstructs k from the stored alpha. Allow a round-trip
        # of one floating-point division at a binding upper bound.
        if (abs(inverse_slope / upper - 1) <= 4 * .Machine$double.eps) {
            inverse_slope <- upper
        }
    } else {
        observed <- !is.na(object@margins)
        loss <- function(k) {
            residual <- fitted_markup(k)[observed] / price[observed] - object@margins[observed]
            sum(residual^2)
        }
        # Include both endpoints. Report a zero-survival optimum below.
        interior <- stats::optimize(function(t) loss(lower + t * (upper - lower)),
            c(0, 1), tol = 1e-12)$minimum
        candidates <- c(lower, lower + interior * (upper - lower), upper)
        inverse_slope <- candidates[which.min(vapply(candidates, loss, numeric(1)))]
    }
    if (inverse_slope < lower || inverse_slope > upper || any(inverse_slope <= k_min)) {
        .debt_stop("equilibrium_failure", "partial-margin fit has no feasible positive-survival equilibrium")
    }
    markup <- fitted_markup(inverse_slope)
    alpha <- -1 / inverse_slope
    meanval <- log(share / share[object@normIndex]) - alpha * (price - price[object@normIndex])
    names(meanval) <- object@labels
    object@slopes <- list(alpha = alpha, meanval = meanval)
    object@pricePre <- price
    object@mcPre <- price - markup
    residual <- (markup - calcMargins(object, TRUE, level = TRUE)) / price
    if (any(!is.finite(residual)) || max(abs(residual)) > 1e-6 ||
        any(object@mcPre < 0 | object@mcPre > price)) {
        .debt_stop("equilibrium_failure", "partial-margin calibration failed its cost bounds or pricing conditions")
    }
    object
}

#' @rdname LogitDebt-methods
#' @export
setMethod(
    f = "calcSlopes",
    signature = "LogitDebt",
    definition = function(object) {
        if (.debt_specified(object)) return(object)
        if (anyNA(object@margins)) {
            if (length(unique(object@marketID)) == 2L) return(.debt_partial_two_market(object))
            return(.debt_partial_one_market(object))
        }
        nMarkets <- length(unique(object@marketID))

        ownerPre <- object@ownerPre
        ownerPreMat <- matrix(ownerPre, nrow = nMarkets)
        ownerPreMat <- ownerPreMat[1, ]

        shares <- matrix(object@shares, nrow = nMarkets)
        margins <- matrix(object@margins, nrow = nMarkets)
        prices <- matrix(object@prices, nrow = nMarkets)
        idx <- object@normIndex
        focal <- object@focal
        M <- object@mktSize

        debt <- tapply(object@debtPre, ownerPre, sum, na.rm = TRUE)
        debt <- stats::setNames(as.numeric(debt), names(debt))

        shareOutParm <- object@shareOutParm
        parmsStart <- object@parmsStart

        margins <- margins * prices

        profitsCond <- M * margins * shares

        ## aggregate profits to the firm level
        profitsCond <- t(rowsum(t(profitsCond), group = ownerPreMat, na.rm = TRUE))

        s0Focal <- function(i, sOut) {
            if (nMarkets == 1) {
                res <- 1 - debt[i] / profitsCond[, i]
                return(res)
            }

            res <- (sum(profitsCond[, i, drop = FALSE]) - debt[i]) / profitsCond[focal, i, drop = TRUE] -
                sum(as.vector(sOut) * profitsCond[-focal, i, drop = FALSE]) / profitsCond[focal, i, drop = TRUE]

            return(res)
        }

        thisobj <- object

        thisobj@pricePre <- as.numeric(prices)
        thisobj@mcPre <- -1 * as.numeric(margins - prices)

        minD <- function(theta) {
            alpha <- theta[1:nMarkets]
            if (all(is.na(shareOutParm))) {
                outParm <- theta[-(1:nMarkets)]
            } else {
                outParm <- shareOutParm
            }

            thisobj@slopes <- list(
                alpha = alpha,
                meanval = as.numeric(log(shares) - log(shares[, idx]) - alpha * (prices - prices[, idx]))
            )

            thisobj@shareOutParm <- outParm

            marginsCand <- calcMargins(thisobj, pre = TRUE, level = TRUE)

            sOutMean <- sapply(ownerPreMat, s0Focal, sOut = outParm[1] / sum(outParm))
            sOutMean[sOutMean < 0] <- 0
            sOutMean[sOutMean > 1] <- 1

            m2 <- m3 <- NA
            m1 <- (as.numeric(margins) - marginsCand) / prices
            if (all(is.na(shareOutParm))) {
                m2 <- mean(sOutMean, na.rm = TRUE) - outParm[1] / sum(outParm) # mean of Beta
                m3 <- stats::var(sOutMean, na.rm = TRUE) - prod(outParm) / (sum(outParm)^2 * (sum(outParm) + 1)) # variance of Beta
            }

            residual <- if (all(is.na(shareOutParm))) c(m1, m2, m3) else m1
            residual <- residual[c(!is.na(as.numeric(margins)), rep(TRUE, length(residual) - length(margins)))]
            if (any(!is.finite(residual))) {
                .debt_stop("equilibrium_failure", "non-finite demand calibration residual")
            }
            measure <- sum((residual * 100)^2)

            return(measure)
        }

        ## Constrain optimizer to look alpha < 0, 1e5 >= Beta Parameters >= 1e-5
        lowerB <- c(rep(-1e3, nMarkets), 1e-5, 1e-5)
        upperB <- c(rep(-1e-10, nMarkets), 1e5, 1e5)

        if (all(!is.na(shareOutParm))) {
            lowerB <- lowerB[1:nMarkets]
            upperB <- upperB[1:nMarkets]
            parmsStart <- parmsStart[1:nMarkets]
        }

        minTheta <- stats::optim(parmsStart, minD,
            method = "L-BFGS-B",
            lower = lowerB, upper = upperB,
            control = object@control.slopes
        )

        if (all(is.na(shareOutParm)) && all(is.finite(minTheta$par)) &&
            is.finite(minTheta$value)) {
            minTheta <- .debt_refine_beta(minTheta, minD, lowerB, upperB, nMarkets)
        } else if (minTheta$convergence != 0 && all(is.finite(minTheta$par))) {
            # Support boundaries can make finite-difference L-BFGS line
            # searches fail. Re-optimize the same criterion without gradients
            # in positive magnitudes; retain exactly the same parameter bounds.
            sign <- c(rep(-1, nMarkets), rep(1, length(minTheta$par) - nMarkets))
            objective <- function(log_parameter) {
                theta <- sign * exp(log_parameter)
                if (any(!is.finite(theta)) || any(theta < lowerB | theta > upperB)) return(1e30)
                minD(theta)
            }
            refined <- stats::optim(log(abs(minTheta$par)), objective,
                method = "Nelder-Mead", control = list(maxit = 5000, reltol = 1e-10))
            minTheta <- list(par = sign * exp(refined$par), value = refined$value,
                convergence = refined$convergence)
        }
        if (minTheta$convergence != 0 || any(!is.finite(minTheta$par)) ||
            !is.finite(minTheta$value)) {
            .debt_stop("equilibrium_failure", "demand calibration did not converge to finite parameters")
        }
        minAlpha <- minTheta$par[1:nMarkets]
        minOutParm <- minTheta$par[-(1:nMarkets)]
        meanval <- log(shares) - log(shares[, idx]) - minAlpha * (prices - prices[, idx])
        meanval <- as.numeric(meanval)
        names(meanval) <- object@labels

        object@slopes <- list(alpha = minAlpha, meanval = meanval)
        if (all(is.na(shareOutParm))) {
            object@shareOutParm <- minOutParm

            if (any(minOutParm == upperB[-(1:nMarkets)] | minOutParm == lowerB[-(1:nMarkets)])) {
                warning("'shareOutParm' estimates are at either upper or lower bound")
            }
            if (any(minOutParm == parmsStart[-(1:nMarkets)])) {
                warning("'shareOutParm' estimates are equal to starting values")
            }
        }

        return(object)
    }
)

#' @rdname LogitDebt-methods
#' @export
setMethod(
    f = "calcShares",
    signature = "LogitDebt",
    definition = function(object, pre = TRUE, revenue = FALSE, insideOnly = FALSE, outSideOnly = FALSE) {
        .debt_shares(object, pre, revenue, insideOnly, outSideOnly)
    }
)

.debt_shares <- function(object, pre, revenue = FALSE, insideOnly = FALSE,
                         outSideOnly = FALSE, risk = FALSE, expected_units = FALSE) {
    if (pre) {
        debt <- object@debtPre
        prices <- object@pricePre
        owner <- factor(object@ownerPre, levels = unique(object@ownerPre))
        mc <- object@mcPre
    } else {
        debt <- object@debtPost
        prices <- object@pricePost
        owner <- factor(object@ownerPost, levels = unique(object@ownerPost))
        mc <- object@mcPost
    }

    firmVec <- levels(owner)
    nMarkets <- length(unique(object@marketID))
    slopes <- object@slopes$alpha
    mval <- object@slopes$meanval
    M <- object@mktSize
    shareOutParm <- object@shareOutParm
    focal <- object@focal
    control.cub <- object@control.cub
    debt <- tapply(debt, owner, sum, na.rm = TRUE)
    debt <- stats::setNames(as.numeric(debt), names(debt))

    if (nMarkets > 1) {
        prices <- matrix(prices, nrow = nMarkets)
        mc <- matrix(mc, nrow = nMarkets)
        mval <- matrix(mval, nrow = nMarkets)
        owner <- matrix(as.character(owner), nrow = nMarkets)[1, ]
    }

    margin <- prices - mc
    eta <- matrix(mval + slopes * prices, nrow = nMarkets)
    if (any(!is.finite(eta))) .debt_stop("equilibrium_failure", "non-finite conditional utility")
    peak <- apply(eta, 1, max)
    eta <- eta - peak
    sCond <- exp(eta)
    inside_sum <- rowSums(sCond)
    sCond <- sCond / inside_sum
    # Conditional demand has no default conditioning or integration.
    if (insideOnly && !outSideOnly) {
        sharesCand <- as.numeric(sCond)
        names(sharesCand) <- object@labels
        return(sharesCand)
    }
    log_ratio <- numeric(nMarkets)
    benchmark <- object@slopes$referencePrices
    if (!is.null(object@slopes$logOutside)) {
        log_ratio <- unname(peak + log(inside_sum) - object@slopes$logOutside)
    } else if (!pre || !is.null(benchmark)) {
        if (is.null(benchmark)) benchmark <- object@pricePre
        reference <- matrix(mval + slopes * benchmark, nrow = nMarkets)
        ref_peak <- apply(reference, 1, max)
        log_ratio <- unname((peak - ref_peak) +
            log(inside_sum / rowSums(exp(reference - ref_peak))))
    }
    if (expected_units) {
        # Expected demand integrates all states, including insolvency.
        participation <- .debt_survival_moments(rep(1, nMarkets), 0, shareOutParm,
            log_ratio = log_ratio)$g
        return(c(M * participation * sCond))
    }
    profitsCond <- M * matrix(margin, nrow = nMarkets) * sCond
    profitsCond <- t(rowsum(t(profitsCond), group = owner, reorder = TRUE))
    if (risk) {
        return(vapply(firmVec, function(firm) {
            .debt_survival_moments(profitsCond[, firm], debt[firm],
                shareOutParm, focal, control.cub, risk = TRUE, log_ratio = log_ratio)
        }, c(threshold = 0, default = 0)))
    }
    SharesOutInt <- vapply(firmVec, function(firm) {
        moments <- .debt_survival_moments(profitsCond[, firm], debt[firm],
            shareOutParm, focal, control.cub, log_ratio = log_ratio)
        moments$h / moments$g
    }, numeric(nMarkets))
    SharesOutInt <- matrix(SharesOutInt, nrow = nMarkets,
        dimnames = list(seq_len(nMarkets), firmVec))

    sharesCand <- sCond
    if (outSideOnly) {
        return(SharesOutInt)
    }
    if (!insideOnly) sharesCand <- sharesCand * (1 - SharesOutInt[, owner])

    if (revenue) {
        sharesCand <- prices * sharesCand / sum(prices * sharesCand, object@priceOutside * (1 - sum(sharesCand, na.rm = TRUE)), na.rm = TRUE)
    }

    sharesCand <- as.numeric(sharesCand)
    names(sharesCand) <- object@labels

    sharesCand
}

#' @rdname LogitDebt-methods
#' @export
setMethod(
    f = "calcPrices",
    signature = "LogitDebt",
    definition = function(object, pre = TRUE, isMax = FALSE, ...) {
        # Scale partial and supplied models so the solver tolerance is unit-free.
        unit <- if (anyNA(object@margins) || .debt_specified(object)) min(object@prices) else 1
        priceStart <- object@priceStart / unit

        if (pre) {
            owner <- object@ownerPre
            mc <- object@mcPre
        } else {
            owner <- object@ownerPost
            mc <- object@mcPost
        }

        thisObj <- object

        ## Define system of FOC as a function of prices
        FOC <- function(priceCand) {
            priceCand <- priceCand * unit
            if (pre) {
                thisObj@pricePre <- priceCand
            } else {
                thisObj@pricePost <- priceCand
            }

            thisMargin <- calcMargins(thisObj, pre = pre, level = TRUE)

            thisFOC <- priceCand - mc - thisMargin

            return(thisFOC / unit)
        }

        # Each solve starts from the coarsest quadrature; moments may refine it.
        .debt_rule$level <- 0L

        # Validate the initial economic state before invoking a solver, which
        # otherwise can interpret missing firm shares as a zero residual.
        initial <- FOC(priceStart)
        if (any(!is.finite(initial))) {
            .debt_stop("equilibrium_failure", "non-finite initial price residual")
        }
        # A trial price can leave a firm without solvent states, where its
        # conditional shares are undefined. BB::dfsane aborts the whole run on
        # an error or NaN, so it receives a large finite residual and its line
        # search backtracks. nleqslv treats non-finite values in its line search
        # as a failed step. The returned equilibrium is verified below with the
        # undecorated residual.
        trial <- function(infeasible) function(priceCand) {
            tryCatch(FOC(priceCand),
                financial_zero_survival = function(e) rep(infeasible, length(priceCand)),
                financial_integration_failure = function(e) rep(infeasible, length(priceCand)))
        }
        tol <- object@control.equ$tol
        if (is.null(tol)) tol <- 1e-7
        tol <- min(tol, 1e-7)
        control <- object@control.equ
        # Nelder-Mead pre-search costs ~100 residual evaluations per solve and is
        # off unless requested explicitly; the antitrust default c(TRUE, FALSE)
        # is read as unset. dfsane stops on the root-mean-square residual, so
        # scale its tolerance to imply the maximum-norm check below.
        if (is.null(control$NM) || identical(control$NM, c(TRUE, FALSE))) control$NM <- FALSE
        control$tol <- tol / sqrt(length(priceStart))
        ## Find price changes that set FOCs equal to 0
        minResult <- BB::BBsolve(priceStart, trial(1e10), quiet = TRUE, control = control, ...)

        residual <- FOC(minResult$par)
        polish <- ""
        if (all(is.finite(residual)) && max(abs(residual)) > tol) {
            refined <- tryCatch(nleqslv::nleqslv(minResult$par, trial(NaN),
                method = "Newton", control = list(ftol = tol * .1, maxit = 500)),
                error = function(e) e)
            if (inherits(refined, "error")) {
                polish <- paste0("; Newton polish failed: ", conditionMessage(refined))
            } else if (all(is.finite(refined$fvec)) &&
                       max(abs(refined$fvec)) < max(abs(residual))) {
                minResult$par <- refined$x
                residual <- FOC(refined$x)
                minResult$convergence <- if (refined$termcd == 1L) 0L else 1L
            } else {
                polish <- paste0("; Newton polish did not improve: ", refined$message)
            }
        }
        if (minResult$convergence != 0 || any(!is.finite(minResult$par)) ||
            any(!is.finite(residual)) || max(abs(residual)) > tol) {
            .debt_stop("equilibrium_failure", paste0(
                "price solver did not verify a finite equilibrium: ", minResult$message,
                "; residual = ", max(abs(residual)), polish))
        }

        if (isMax) {
            ## Legacy defect fixed: the legacy code called an unqualified
            ## `genD()`, relying on `numDeriv` being attached rather than
            ## imported -- this broke the isMax path under NAMESPACE-strict
            ## loading. Qualify explicitly per design/ARCHITECTURE.md's
            ## "Known legacy defects to fix during migration".
            hess <- numDeriv::genD(FOC, minResult$par) # compute the numerical approximation of the FOC hessian at optimum
            hess <- hess$D[, 1:hess$p]
            hess <- hess * (owner > 0) # 0 terms not under the control of a common owner

            state <- ifelse(pre, "Pre-merger", "Post-merger")

            if (any(eigen(hess)$values > 0)) {
                warning("Hessian of first-order conditions is not positive definite. ", state, " price vector may not maximize profits. Consider rerunning 'calcPrices' using different starting values")
            }
        }

        priceEst <- minResult$par * unit
        names(priceEst) <- object@labels

        return(priceEst)
    }
)

#' @rdname LogitDebt-methods
#' @export
setMethod(
    f = "calcMC",
    signature = "LogitDebt",
    definition = function(object, pre = TRUE) {
        if (pre && .debt_specified(object))
            return(stats::setNames(object@mcPre, object@labels))
        if (pre && anyNA(object@margins)) {
            partial_fit <- if (length(unique(object@marketID)) == 2L) .debt_partial_two_market else .debt_partial_one_market
            fitted <- partial_fit(object, -1 / object@slopes$alpha)
            return(stats::setNames(fitted@mcPre, object@labels))
        }
        if (pre) {
            object@pricePre <- object@prices

            startMC <- object@prices * (1 - object@margins)
            startMC[is.na(startMC)] <- max(startMC, na.rm = TRUE)

            minD <- function(c) {
                object@mcPre <- c
                thisMargin <- tryCatch(calcMargins(object, pre = TRUE, level = TRUE),
                    financial_zero_survival = function(e) NULL)
                # A trial cost outside solvent support is an infeasible
                # optimizer candidate. The accepted result is re-evaluated
                # below without this penalty or any missing-value removal.
                if (is.null(thisMargin)) return(1e12 + sum((c - startMC)^2))
                measure <- object@pricePre - c - thisMargin
                measure <- (measure / object@pricePre)^2
                return(sum(measure))
            }

            lowerB <- rep(0, length(startMC))
            upperB <- object@prices

            minMC <- stats::optim(startMC, minD, method = "L-BFGS-B", lower = lowerB, upper = upperB,
                control = list(factr = 1e3, pgtol = 1e-10, maxit = 1000))

            mc <- minMC$par
            if (any(!is.finite(mc)) || any(mc < lowerB | mc > upperB)) {
                .debt_stop("equilibrium_failure", "marginal-cost calibration returned non-finite or out-of-bounds costs")
            }
            object@mcPre <- mc
            # L-BFGS-B can report a line-search failure at a boundary root.
            # Verify each pricing equation at the returned costs.
            residual <- (object@pricePre - mc - calcMargins(object, TRUE, level = TRUE)) / object@pricePre
            if (any(!is.finite(residual)) || max(abs(residual)) > 1e-6) {
                .debt_stop("equilibrium_failure", paste0("marginal-cost calibration did not verify a finite equilibrium; residual = ",
                    max(abs(residual)), "; optimizer status = ", minMC$convergence))
            }
        }

        if (!pre) {
            mc <- object@mcPre
            mc <- mc * (1 + object@mcDelta)
        }

        names(mc) <- object@labels

        return(mc)
    }
)

#' @rdname LogitDebt-methods
#' @export
setMethod(
    f = "calcMargins",
    signature = "LogitDebt",
    definition = function(object, pre = TRUE, level = FALSE) {
        nMarkets <- length(unique(object@marketID))
        alpha <- object@slopes$alpha

        if (pre) {
            prices <- object@pricePre
            owner <- object@ownerPre
        } else {
            prices <- object@pricePost
            owner <- object@ownerPost
        }

        shares <- calcShares(object, pre = pre, revenue = FALSE)

        if (nMarkets > 1) {
            shares <- matrix(shares, nMarkets)
            prices <- matrix(prices, nMarkets)
            owner <- matrix(owner, nMarkets)[1, ]

            shares <- t(rowsum(t(shares), group = owner))
            shares <- shares[, owner]
        } else {
            shares <- tapply(shares, owner, sum)
            shares <- shares[owner]
        }

        margins <- -1 / (alpha * (1 - shares))

        if (!level) {
            margins <- margins / prices
        }

        margins <- as.numeric(margins)

        names(margins) <- object@labels

        return(margins)
    }
)

#' @rdname LogitDebt-methods
#' @export
setMethod("calcPrices", "DebtFit", function(object, pre = TRUE, isMax = FALSE, ...) {
    calcPrices(.debt_endpoint(object,pre), pre = pre, isMax = isMax, ...)
})

#' @rdname LogitDebt-methods
#' @export
setMethod("calcShares", "DebtFit", function(object, pre = TRUE, revenue = FALSE,
                                            insideOnly = FALSE, outSideOnly = FALSE) {
    calcShares(.debt_endpoint(object,pre), pre = pre, revenue = revenue,
               insideOnly = insideOnly, outSideOnly = outSideOnly)
})

#' @rdname LogitDebt-methods
#' @export
setMethod("calcMC", "DebtFit", function(object, pre = TRUE) {
    calcMC(.debt_endpoint(object,pre), pre = pre)
})

#' @rdname LogitDebt-methods
#' @export
setMethod("calcMargins", "DebtFit", function(object, pre = TRUE, level = FALSE) {
    calcMargins(.debt_endpoint(object,pre), pre = pre, level = level)
})
