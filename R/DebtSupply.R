# Integrate under the *premerger* law of logit(U). Include solvent
# boundaries as panel endpoints so a moving cutoff never jumps past a node.
.market_integral <- function(shape, fun, cuts = numeric(), shift = 0) {
    edges <- .debt_logit_breaks(shape, shift)
    edges <- sort(unique(c(edges, cuts[cuts > min(edges) & cuts < max(edges)])))
    for (level in 0:4) {
        ans <- .gk_panels(function(y) fun(y) * exp(.debt_logit_log_density(y, shape)), edges)
        value <- colSums(ans$value)
        if (all(is.finite(value)) &&
            all(colSums(ans$error) <= 1e-12 + 1e-9 * abs(value))) return(unname(value))
        edges <- .debt_refine(edges, 1L)
    }
    .debt_stop("integration_failure", "Could not resolve the outside-option integral.")
}

.market_index <- function(m, p) {
    k <- length(m@mktSize)
    eta <- if (m@demand == "ces") log(m@slopes$meanval) + (1 - m@slopes$gamma) * log(p) else
        m@slopes$meanval + m@slopes$alpha * p
    eta <- matrix(eta, k)
    peak <- apply(eta, 1L, max)
    w <- exp(eta - peak)
    if (any(!is.finite(w)) || any(w == 0))
        .debt_stop("equilibrium_failure", "Demand weights are outside numerical support.")
    list(s = c(w / rowSums(w)), logB = peak + log(rowSums(w)))
}

# U describes participation at a fixed benchmark in matched experiments.
# Ordinary fits continue to use their own premerger equilibrium as benchmark.
.market_shift <- function(m, pre, index, baseline) {
    if (!is.null(m@slopes$logOutside)) return(index$logB - m@slopes$logOutside)
    reference <- m@slopes$referencePrices
    if (is.null(reference)) {
        if (pre) return(numeric(length(m@mktSize)))
        reference <- baseline
    }
    index$logB - .market_index(m, reference)$logB
}

.market_state <- function(m, pre, p) {
    if (any(!is.finite(p)) || any(p <= 0))
        .debt_stop("equilibrium_failure", "Prices must be positive and finite.")
    owner <- if (pre) m@ownerPre else m@ownerPost
    debt <- if (pre) m@debtPre else m@debtPost
    firms <- unique(owner)
    f <- match(owner, firms)
    D <- stats::setNames(as.numeric(rowsum(debt, f, reorder = FALSE)), firms)
    cost <- unname(calcMC(m, pre))
    if (m@conduct == "auction2nd") return(.auction_state(m, pre, p, f, D, cost))
    index <- .market_index(m, p)
    shift <- .market_shift(m, pre, index, m@pricePre)
    if (m@conduct == "cournot")
        return(.quantity_state(m, p, f, D, cost, index$s, shift))
    .price_state(m, p, f, D, cost, index$s, shift)
}

# In CES the conditional profit coefficient uses expenditure times the
# proportional margin. In Logit it uses potential units times the markup.
.price_state <- function(m, p, f, D, cost, s, shift) {
    k <- length(m@mktSize)
    ces <- m@demand == "ces"
    shape <- m@shareOutParm
    group <- f[seq(1L, length(f), k)]
    by_firm <- function(x) t(rowsum(t(matrix(x, k)), group, reorder = FALSE))
    A <- by_firm(m@mktSize * s * (p - cost) / if (ces) p else 1)
    S <- by_firm(s)
    risk <- matrix(0, 2L, length(D), dimnames = list(c("threshold","default"), names(D)))
    outside <- matrix(0, k, length(D), dimnames = list(unique(m@marketID), names(D)))
    g <- outside
    for (i in seq_along(D)) {
        moments <- do.call(.debt_survival_moments, c(list(A[, i], D[i], shape,
            log_ratio = shift), m@slopes$controls))
        g[, i] <- moments$g
        outside[, i] <- moments$h / moments$g
        risk[, i] <- do.call(.debt_survival_moments, c(list(A[, i], D[i], shape,
            risk = TRUE, log_ratio = shift), m@slopes$controls))
    }
    effective <- c((S * (1 - outside))[, group, drop = FALSE])
    if (m@conduct == "moncom") effective[] <- 0
    if (ces) {
        gamma <- m@slopes$gamma
        target <- p * (1 - m@power) / (gamma - (gamma - 1) * effective)
        residual <- p - cost - target
    } else {
        residual <- p - cost + 1 / (m@slopes$alpha * (1 - effective))
        if (m@conduct == "bargaining") {
            residual <- .logit_negotiation(m, p, cost, s, shift, f, D, A, g, outside, risk)
        }
    }
    participation <- .debt_survival_moments(rep(1, k), 0, shape, log_ratio = shift)$g
    units <- m@mktSize * participation * s / if (ces) p else 1
    list(residual = residual, check = switch(m@conduct, moncom = "atomistic FOC",
        bargaining = "bargaining equation", "price FOC"), risk = risk,
        outside = outside, units = units, revenue = units * p)
}

# Nash-in-Nash. Remove just product j in disagreement. The seller compares
# equity in the two states, including sales recaptured by its other goods.
.logit_negotiation <- function(m, p, cost, s, shift, f, D, A, g, outside, risk) {
    shape <- m@shareOutParm
    a <- -m@slopes$alpha
    M <- m@mktSize
    equity <- c(A * g) - D * (1 - risk["default", ])
    gain <- equity[f]
    for (j in seq_along(p)) {
        other <- which(f == f[j] & seq_along(p) != j)
        if (!length(other)) next
        B <- M * sum(s[other] * (p[other] - cost[other])) / (1 - s[j])
        debt <- D[f[j]]
        if (B <= debt) next
        lr <- shift + log1p(-s[j])
        gd <- .debt_survival_moments(B, debt, shape, log_ratio = lr)$g
        pd <- .debt_survival_moments(B, debt, shape, risk = TRUE, log_ratio = lr)
        gain[j] <- gain[j] - (B * gd - debt * (1 - pd["default"]))
    }
    buyer <- .market_integral(shape, function(y) {
        if (length(s) == 1L) return(-stats::plogis(y - shift, log.p = TRUE))
        -log1p(-outer(stats::plogis(shift - y), s))
    }, shift = shift) * M / a
    sales <- M * s * .debt_survival_moments(1, 0, shape, log_ratio = shift)$g
    # Divide the Nash derivative by positive solvent sales and price slope.
    residual <- (p - cost) - (1 - outside[1, f]) * A[1, f] / M - 1 / a +
        m@power / (1 - m@power) * gain * sales / (buyer * M * s * g[1, f] * a)
    if (all(abs(residual / p) < 1e-7) && any(gain <= 0))
        .debt_stop("equilibrium_failure", "Seller has no positive gain from agreement.")
    residual
}

# CES inverse demand. At fixed quantities all prices are multiplied by r.
# With Y the inside share at expected prices, y = r Y solves
# 1-y = exp(logOdds) y^gamma / Y^(gamma-1). Solve in log outside odds.
.ces_inside <- function(logOdds, gamma, logY, logOutside = FALSE) {
    b <- logOdds - (gamma - 1) * logY
    x <- pmin(b, b / gamma)
    for (i in 1:30) {
        dx <- (x + (gamma - 1) * (pmax(x, 0) + log1p(exp(-abs(x)))) - b) /
            (1 + (gamma - 1) * stats::plogis(x))
        x <- x - dx
        if (max(abs(dx)) < 1e-11) break
    }
    if (any(!is.finite(dx)) || max(abs(dx)) > 1e-8)
        .debt_stop("integration_failure", "CES inverse demand did not converge.")
    if (logOutside) return(stats::plogis(x,log.p=TRUE))
    stats::plogis(-x)
}

.quantity_state <- function(m, p, f, D, cost, s, shift) {
    shape <- m@shareOutParm
    M <- m@mktSize
    ces <- m@demand == "ces"
    total <- function(x) as.numeric(rowsum(x, f, reorder = FALSE))
    S <- total(s)
    if (ces) {
        gamma <- m@slopes$gamma
        # E[r] = 1 fixes Y. The shock remains indexed by expected pre prices.
        balance <- function(z) .market_integral(shape, function(y)
            .ces_inside(y - shift, gamma, z), shift = shift) / exp(z) - 1
        logY <- stats::uniroot(balance, c(-40, 0), tol = 1e-11)$root
        Y <- exp(logY)
        q <- M * Y * s / p
        critical <- (D + total(cost * q)) / (M * S)
        if (any(critical >= 1))
            .debt_stop("zero_survival", "No solvent Cournot states.")
        cuts <- shift + log1p(-critical) - gamma * log(critical) + (gamma - 1) * logY
        integrand <- function(y) {
            inside <- .ces_inside(y - shift, gamma, logY)
            slope <- (gamma - 1) / (gamma * (inside + gamma * (1 - inside)))
            mr <- (inside / Y) * (1 - 1/gamma - outer(slope * inside, S))
            mr * outer(y, cuts, "<")
        }
        coefficient <- .market_integral(shape, integrand, cuts, shift)
        mr <- p * coefficient[f]
    } else {
        a <- -m@slopes$alpha
        center <- digamma(shape[1]) - digamma(shape[2])
        Y <- stats::plogis(shift - center)
        if (Y <= 0 || Y >= 1) .debt_stop("equilibrium_failure", "Interior quantities required.")
        q <- M * Y * s
        cuts <- center + a * (total((p - cost) * q) - D) / total(q)
        shock <- .market_integral(shape, function(y)
            ((center - y) / a) * outer(y, cuts, "<"), cuts, shift)
        mr <- (p - (1 + S[f] * Y / (1 - Y)) / a) * .debt_logit_cdf(cuts, shape)[f] + shock[f]
    }
    prob <- .debt_logit_cdf(cuts, shape)
    if (any(prob <= 1e-10))
        .debt_stop("zero_survival", "Insufficient solvent probability for the quantity FOC.")
    risk <- rbind(threshold = stats::plogis(cuts), default = .debt_logit_cdf(cuts, shape, FALSE))
    colnames(risk) <- names(D)
    list(residual = mr / prob[f] - cost, check = "quantity FOC", risk = risk,
         outside = matrix(1 - Y, 1, length(D), dimnames = list(m@marketID[1], names(D))),
         units = q, revenue = p * q)
}
