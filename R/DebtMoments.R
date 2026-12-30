# Deterministic quadrature for the solvency-weighted outside-share moments.
#
# U ~ Beta(a, b) is the outside share at fitted premerger prices and
# V = plogis(qlogis(U) - log_ratio) the outside share at current prices.
# Work in y = qlogis(U). Its density is analytic for every a, b > 0,
#   f(y) = plogis(y)^a plogis(-y)^b / B(a, b),
# and V = plogis(y - log_ratio), 1 - V = plogis(log_ratio - y), so a price
# change only translates the weights. Fixed Gauss-Kronrod rules on panels
# split at the solvency kinks are smooth in prices, unlike adaptive
# subdivision, which can change its mesh between solver iterations.

# QUADPACK dqk21: 21-point Kronrod nodes and weights with the embedded
# 10-point Gauss rule. Polynomial exactness is checked in the tests.
.gk21 <- local({
    x <- c(0.995657163025808080735527280689003, 0.973906528517171720077964012084452,
           0.930157491355708226001207180059508, 0.865063366688984510732096688423493,
           0.780817726586416897063717578345042, 0.679409568299024406234327365114874,
           0.562757134668604683339000099272694, 0.433395394129247190799265943165784,
           0.294392862701460198131126603103866, 0.148874338981631210884826001129720, 0)
    wk <- c(0.011694638867371874278064396062192, 0.032558162307964727478818972459390,
            0.054755896574351996031381300244580, 0.075039674810919952767043140916190,
            0.093125454583697605535065465083366, 0.109387158802297641899210590325805,
            0.123491976262065851077600525452802, 0.134709217311473325928054001771707,
            0.142775938577060080797094273138717, 0.147739104901338491374841515972068,
            0.149445554002916905664936468389821)
    wg <- c(0.066671344308688137593568809893332, 0.149451349150580593145776339657697,
            0.219086362515982043995534934228163, 0.269266719309996355091226921569469,
            0.295524224714752870173892994651338)
    gauss <- numeric(11)
    gauss[c(2, 4, 6, 8, 10)] <- wg
    list(x = c(-x[1:10], 0, rev(x[1:10])),
         k = c(wk[1:10], wk[11], rev(wk[1:10])),
         g = c(gauss[1:10], 0, rev(gauss[1:10])))
})

# Integrate a vector-valued function over consecutive panels. f(y) returns a
# matrix with one row per node. Returns per-panel Kronrod integrals (panels
# by outputs) and the Kronrod-Gauss differences as an error estimate.
.gk_panels <- function(f, edges) {
    lo <- edges[-length(edges)]
    half <- diff(edges) / 2
    keep <- half > 0
    lo <- lo[keep]
    half <- half[keep]
    p <- length(lo)
    if (!p) return(list(value = matrix(0, 0, 0), error = matrix(0, 0, 0)))
    nodes <- rep(lo + half, each = 21L) + rep(half, each = 21L) * .gk21$x
    values <- f(nodes)
    if (is.null(dim(values))) values <- matrix(values, ncol = 1L)
    k <- rowsum(values * (rep(half, each = 21L) * .gk21$k), rep(seq_len(p), each = 21L), reorder = FALSE)
    g <- rowsum(values * (rep(half, each = 21L) * .gk21$g), rep(seq_len(p), each = 21L), reorder = FALSE)
    list(value = k, error = abs(k - g))
}

# Log-density of y = qlogis(U), U ~ Beta(a, b).
.debt_logit_log_density <- function(y, shape) {
    shape[1] * stats::plogis(y, log.p = TRUE) + shape[2] * stats::plogis(-y, log.p = TRUE) -
        lbeta(shape[1], shape[2])
}

# Range outside which each tail of the logit-Beta law has mass below 1e-17,
# from the asymptotes f(y) ~ exp(a y)/B as y -> -Inf and exp(-b y)/B as y -> Inf.
.debt_logit_range <- function(shape) {
    a <- shape[1]
    b <- shape[2]
    mode <- log(a) - log(b)
    sd <- sqrt(trigamma(a) + trigamma(b))
    lo <- (log(1e-17) + log(a) + lbeta(a, b)) / a
    hi <- -(log(1e-17) + log(b) + lbeta(a, b)) / b
    c(min(lo, mode - 2 * sd), max(hi, mode + 2 * sd))
}

# Panel breaks for the logit-Beta law on its 1e-17 tail range, extended to
# [lower, upper] when those lie outside it:
# - the core, mode +- {0, .5, 1, 2, 4} standard deviations;
# - tails with steps based on the local log-density slope. Concavity
#   guarantees a fall of at least 8 log units per step, even for highly
#   concentrated laws where the asymptotic range is much too wide;
# - the logistic transition of the current share around log_ratio;
# - kinks, graded geometrically toward each side. Near a solvency kink the
#   integrand behaves like |y - kink|^s with s = min(a, b), so a graded mesh
#   restores fast convergence when s is small or not an integer.
.debt_logit_breaks <- function(shape, log_ratio = 0, kinks = numeric(), lower = Inf, upper = -Inf) {
    a <- shape[1]
    b <- shape[2]
    range <- .debt_logit_range(shape)
    range <- c(min(range[1], lower), max(range[2], upper))
    mode <- log(a) - log(b)
    sd <- sqrt(trigamma(a) + trigamma(b))
    core <- mode + sd * c(-4, -2, -1, -.5, 0, .5, 1, 2, 4)
    tail_edges <- function(y, direction) {
        edges <- numeric()
        while (y > range[1] && y < range[2] && .debt_logit_log_density(y, shape) > -745) {
            slope <- a * stats::plogis(-y) - b * stats::plogis(y)
            step <- min(8 / abs(slope), 2 * abs(y - mode))
            next_y <- y + direction * step
            if (next_y == y) .debt_stop("integration_failure", "Beta law too concentrated")
            y <- next_y
            edges <- c(edges, y)
        }
        edges
    }
    left <- tail_edges(core[1], -1)
    right <- tail_edges(core[9], 1)
    transition <- log_ratio + c(-40, -32, -24, -16, -8, -4, -2, -1, 0, 1, 2, 4, 8, 16, 24, 32, 40)
    kinks <- kinks[is.finite(kinks)]
    # Integer shapes make the one-sided integrand a polynomial in the cutoff.
    smooth <- all(shape == round(shape))
    depth <- if (smooth) -1L else if (min(shape) >= 1) 8L else as.integer(ceiling(40 / (1 + min(shape))))
    graded <- if (length(kinks) && depth >= 0L) as.vector(outer(kinks, c(-1, 1) %o% 2^-(0:depth), "+")) else numeric()
    breaks <- c(range, core, left, right, transition, kinks, graded)
    sort(unique(pmin(range[2], pmax(range[1], breaks[is.finite(breaks)]))))
}

# Halve every panel `level` times.
.debt_refine <- function(edges, level) {
    for (i in seq_len(level)) {
        mid <- edges[-length(edges)] + diff(edges) / 2
        edges <- sort(c(edges, mid))
    }
    edges
}

# Solver-scoped quadrature state. calcPrices() resets the refinement level at
# the start of each solve. Moments may only raise it, so the rule changes at
# most a few times and always toward more accuracy within a solve.
.debt_rule <- new.env(parent = emptyenv())
.debt_rule$level <- 0L
.debt_rule$error <- 0

# Partial moments of one market up to a premerger cutoff x in U:
#   G(x) = E[(1 - V) 1{U <= x}],  H(x) = E[V (1 - V) 1{U <= x}].
# Without a shift these are incomplete Beta functions. With a shift the
# integrals over y are tabulated once on fixed panels; a query adds the
# Kronrod integral from its panel's left edge.
# Exact series for few queries and moderate shifts (|shift| <= 2.3):
# expand the denominator in powers of t*Z, Z = U for B increasing and
# 1-U for B decreasing. Each term is a positive incomplete Beta moment.
.debt_focal_series <- function(shape, shift) {
    a <- shape[1]
    b <- shape[2]
    t <- -expm1(-base::abs(shift))
    series <- function(h) {
        # The relative remainder for H is at most (K+2)*t^(K+1).
        k <- 0:ceiling(log(1e-17) / log(t))
        aa <- a + h + k * (shift > 0)
        bb <- b + 1 + k * (shift < 0)
        coef <- t^k * exp(lbeta(aa, bb) - lbeta(a, b))
        if (h || shift < 0) coef <- coef * exp(-abs(shift))
        if (h) coef <- coef * (k + 1)
        function(x) {
            terms <- coef * stats::pbeta(rep(x, each = length(k)), aa, bb)
            colSums(matrix(terms, nrow = length(k)))
        }
    }
    g <- series(FALSE)
    h <- series(TRUE)
    function(x, y = NULL) cbind(g = g(x), h = h(x))
}

# Tables depend only on the law and the market's shift, which all firms in
# a market share, so keep the most recent ones for reuse within a pricing step.
.debt_rule$tables <- new.env(parent = emptyenv())
.debt_rule$table_count <- 0L

.debt_focal_table <- function(shape, log_ratio, few = FALSE) {
    if (log_ratio != 0 && few && base::abs(log_ratio) <= 2.3) return(.debt_focal_series(shape, log_ratio))
    key <- sprintf("%.17g|%.17g|%.17g", shape[1], shape[2], log_ratio)
    cached <- .debt_rule$tables[[key]]
    if (!is.null(cached)) return(cached)
    table <- .debt_build_focal_table(shape, log_ratio)
    if (.debt_rule$table_count >= 256L) {
        rm(list = ls(.debt_rule$tables), envir = .debt_rule$tables)
        .debt_rule$table_count <- 0L
    }
    assign(key, table, envir = .debt_rule$tables)
    .debt_rule$table_count <- .debt_rule$table_count + 1L
    table
}

.debt_build_focal_table <- function(shape, log_ratio) {
    a <- shape[1]
    b <- shape[2]
    if (log_ratio == 0) {
        return(function(x, y = NULL) {
            g <- beta_g_focal_integral(x, a, b)
            if (!is.null(y) && any(y < -700)) {
                left <- y < -700
                g[left] <- .debt_logit_cdf(y[left], shape)
            }
            cbind(g = g, h = beta_h_focal_integral(x, a, b))
        })
    }
    phi <- function(y) {
        mass <- exp(.debt_logit_log_density(y, shape))
        inside <- stats::plogis(log_ratio - y)
        cbind(mass * inside, mass * inside * stats::plogis(y - log_ratio))
    }
    # Below `lower` both plogis(y) and 1 - V are within exp(-40) of their
    # asymptotes, so the closed-form tail keeps tiny moments accurate.
    edges <- .debt_logit_breaks(shape, log_ratio, lower = min(-40, log_ratio - 40))
    panels <- .gk_panels(phi, edges)
    total <- colSums(panels$value)
    if (any(colSums(panels$error) > 1e-13 * pmax(total, 1e-300))) {
        edges <- .debt_refine(edges, 2L)
        panels <- .gk_panels(phi, edges)
        total <- colSums(panels$value)
    }
    cumulative <- rbind(0, apply(panels$value, 2, cumsum))
    lower <- edges[1]
    upper <- edges[length(edges)]
    lbab <- lbeta(a, b)
    function(x, y = stats::qlogis(pmin(1, pmax(0, x)))) {
        out <- matrix(0, length(x), 2L, dimnames = list(NULL, c("g", "h")))
        full <- y >= upper
        out[full, ] <- rep(total, each = sum(full))
        tail <- y < lower & is.finite(y)
        if (any(tail)) {
            # Left tail: 1 - V -> 1 and V -> exp(y - log_ratio).
            out[tail, "g"] <- exp(a * y[tail] - log(a) - lbab)
            out[tail, "h"] <- exp((a + 1) * y[tail] - log_ratio - log(a + 1) - lbab)
        }
        mid <- which(y >= lower & y < upper)
        if (length(mid)) {
            panel <- findInterval(y[mid], edges, rightmost.closed = TRUE)
            left <- edges[panel]
            half <- (y[mid] - left) / 2
            nodes <- rep(left + half, each = 21L) + rep(half, each = 21L) * .gk21$x
            piece <- rowsum(phi(nodes) * (rep(half, each = 21L) * .gk21$k),
                            rep(seq_along(mid), each = 21L), reorder = FALSE)
            out[mid, ] <- cumulative[panel, , drop = FALSE] + piece
        }
        out
    }
}

# Use the smaller argument in the Beta CDF. A finite logit can map to
# exactly 1 in floating point while the excluded probability is substantial.
.debt_logit_cdf <- function(y, shape, lower.tail = TRUE) {
    right <- y > 0
    p <- numeric(length(y))
    p[right] <- stats::pbeta(stats::plogis(-y[right]), shape[2], shape[1],
                             lower.tail = !lower.tail)
    p[!right] <- stats::pbeta(stats::plogis(y[!right]), shape[1], shape[2],
                              lower.tail = lower.tail)
    # Even the smaller argument can underflow for diffuse logit laws.
    extreme <- is.finite(y) & abs(y) > 700
    if (any(extreme)) {
        power <- ifelse(right[extreme], shape[2], shape[1])
        log_tail <- -power * abs(y[extreme]) - log(power) - lbeta(shape[1], shape[2])
        p[extreme] <- ifelse(right[extreme] == lower.tail, -expm1(log_tail), exp(log_tail))
    }
    p
}

# For a market with conditional profit A, return, for each remaining
# earnings level r, the moments of the event A V <= r:
#   g = E[(1 - V) 1{A V <= r}], h = E[V (1 - V) 1{A V <= r}], p = P(A V <= r).
.debt_focal_moments <- function(r, A, log_ratio, shape, table = .debt_focal_table(shape, log_ratio)) {
    n <- length(r)
    full <- table(1)
    out <- matrix(0, n, 3L, dimnames = list(NULL, c("g", "h", "p")))
    if (A == 0) {
        ok <- r >= 0
        out[ok, ] <- rep(c(full, 1), each = sum(ok))
        return(out)
    }
    cutoff <- r / A
    inner <- cutoff > 0 & cutoff < 1
    y <- stats::qlogis(cutoff[inner]) + log_ratio
    below <- if (any(inner)) cbind(table(stats::plogis(y), y), p = .debt_logit_cdf(y, shape)) else NULL
    if (A > 0) {
        all_in <- cutoff >= 1
        out[all_in, ] <- rep(c(full, 1), each = sum(all_in))
        if (any(inner)) out[inner, ] <- below
    } else {
        # A < 0: the event is V >= cutoff.
        all_in <- cutoff <= 0
        out[all_in, ] <- rep(c(full, 1), each = sum(all_in))
        if (any(inner)) out[inner, ] <- matrix(c(full, 1), sum(inner), 3L, byrow = TRUE) - below
    }
    out
}

# Two markets: integrate over the other market's y with the focal market's
# moments in closed form. Splits at the y values where the focal cutoff
# reaches 0 or 1, so each panel integrand is analytic.
.debt_two_market_moments <- function(profit, debt, shape, log_ratio, axis, risk, rel, abs) {
    other <- 3L - axis
    A <- profit[axis]
    B <- profit[other]
    R0 <- sum(profit) - debt
    table <- .debt_focal_table(shape, log_ratio[axis])
    kinks <- numeric()
    if (B != 0) {
        v <- (R0 - c(0, A)) / B
        v <- v[v > 0 & v < 1]
        kinks <- stats::qlogis(v) + log_ratio[other]
    }
    # Cover the far tails as well: when solvency requires an extreme share the
    # moments are tiny and the truncated tail must stay small relative to them.
    edges <- .debt_logit_breaks(shape, log_ratio[other], kinks,
        lower = min(-40, log_ratio[other] - 40), upper = max(40, log_ratio[other] + 40))
    integrand <- function(y) {
        mass <- exp(.debt_logit_log_density(y, shape))
        v <- stats::plogis(y - log_ratio[other])
        inside <- stats::plogis(log_ratio[other] - y)
        # A is positive. Form both distances from the cutoff to its
        # endpoints without subtracting a share rounded to one.
        r <- ifelse(v > .5, (A - debt) + B * inside, R0 - B * v)
        gap <- ifelse(v < .5, (debt - B) + B * v, debt - B * inside)
        log_r <- if (A == debt && B > 0)
            log(B) + stats::plogis(log_ratio[other] - y, log.p = TRUE) else log(pmax(0, r))
        log_gap <- if (B == debt && B > 0)
            log(B) + stats::plogis(y - log_ratio[other], log.p = TRUE) else log(pmax(0, gap))
        if (B < 0 && R0 == 0)
            log_r <- log(-B) + stats::plogis(y - log_ratio[other], log.p = TRUE)
        if (B < 0 && debt == 0)
            log_gap <- log(-B) + stats::plogis(log_ratio[other] - y, log.p = TRUE)
        cutoff <- log_r - log_gap + log_ratio[axis]
        probability <- .debt_logit_cdf(cutoff, shape)
        if (risk) return(matrix(mass * probability, ncol = 1L))
        focal <- cbind(table(stats::plogis(cutoff), cutoff), p = probability)
        cbind(mass * focal[, "g"], mass * focal[, "h"],
              mass * inside * focal[, "p"], mass * v * inside * focal[, "p"])
    }
    level <- .debt_rule$level
    repeat {
        panels <- .gk_panels(integrand, .debt_refine(edges, level))
        value <- colSums(panels$value)
        error <- colSums(panels$error)
        if (all(error <= pmax(abs, rel * base::abs(value)))) break
        level <- level + 1L
        if (level > 8L)
            .debt_stop("integration_failure", paste0("two-market quadrature failed its error bound; error = ",
                max(error)))
    }
    .debt_rule$level <- max(.debt_rule$level, level)
    .debt_rule$error <- max(.debt_rule$error, max(error / pmax(base::abs(value), 1e-300)))
    if (risk) return(value)
    g <- h <- numeric(2L)
    g[axis] <- value[1]
    h[axis] <- value[2]
    g[other] <- value[3]
    h[other] <- value[4]
    list(g = g, h = h)
}

# When one uniform market is narrower than a grid cell, condition on it
# instead of rounding its entire support to one midpoint. Between crossings
# of the other two markets' support boundaries, their truncated moments
# have degree at most four in the remaining surplus. Three Gauss nodes
# integrate these polynomials (and the weighted survival CDF) exactly.
.debt_thin_uniform <- function(profit, debt, risk) {
    m <- which.min(profit)
    a <- profit[m]
    b <- profit[-m]
    edges <- sort(unique(pmin(1, pmax(0, c(0, 1, (debt - c(0, b, sum(b))) / a)))))
    half <- diff(edges) / 2
    mid <- edges[-1] - half
    x <- c(mid - half * sqrt(.6), mid, mid + half * sqrt(.6))
    weights <- rep(c(5, 8, 5) / 9, each = length(mid)) * half
    g <- h <- numeric(3)
    survival <- 0
    for (i in seq_along(x)) {
        d <- debt - a * x[i]
        if (d >= sum(b)) next
        # Integrate the triangular or trapezoidal tail of two uniforms.
        t <- max(0, min(d, sum(b) - d))
        tail <- if (t <= min(b)) (t / b[1]) * (t / b[2]) / 2 else
            (t - min(b) / 2) / max(b)
        p <- if (d > sum(b) / 2) tail else 1 - tail
        survival <- survival + weights[i] * p
        if (risk) next
        z <- .debt_survival_moments(b, max(0, d), c(1, 1))
        g[-m] <- g[-m] + weights[i] * z$g
        h[-m] <- h[-m] + weights[i] * z$h
        g[m] <- g[m] + weights[i] * x[i] * p
        h[m] <- h[m] + weights[i] * x[i] * (1 - x[i]) * p
    }
    if (risk) return(survival)
    list(g = g, h = h)
}

# If no face of the unit cube clips the uniform solvent simplex, scaling
# U_i by its intercept b_i gives a uniform unit simplex. Its volume is
# 1/n! and the first two marginal moments are 1/(n+1), 2/((n+1)(n+2)).
# The restriction on surplus is essential. Larger regions require clipping.
.debt_many_market_moments <- function(profit, debt, shape, log_ratio, risk, rel, abs) {
    n <- length(profit)
    if (all(shape == 1) && all(log_ratio == 0) && all(profit > 0)) {
        surplus <- sum(profit) - debt
        if (surplus <= min(profit)) {
            b <- surplus / profit
            p <- if (n <= 170L) prod(b) / factorial(n) else exp(sum(log(b)) - lfactorial(n))
            if (risk) return(p)
            u <- b / (n + 1)
            h <- p * u * (1 - 2 * b / (n + 2))
            if (any(h <= 0)) .debt_stop("integration_failure", "uniform simplex moment underflow")
            return(list(g = p * (1 - u), h = h))
        }
        if (n == 3L && min(profit) < surplus / 2048)
            return(.debt_thin_uniform(profit, debt, risk))
    }
    .debt_convolution_moments(profit, debt, shape, log_ratio, risk, rel, abs)
}

# Three or more markets: with X_k = A_k V_k the firm is solvent when
# sum_k X_k <= R0. Shift each X_k to [0, |A_k|] and discretize it on a grid
# over [0, R'] with exact cell masses; mass beyond R' can never be solvent.
# The leave-one-out sum W_m = sum_{k != m} X_k comes from products of FFTs,
# padded so the linear convolution never wraps. Each market's moments then
# integrate its exact focal moments against W_m, so every market is treated
# alike. Cells are represented by their midpoints, giving O(grid^2) error;
# successive grid sizes provide Richardson extrapolation and its error estimate.
.debt_convolution_moments <- function(profit, debt, shape, log_ratio, risk, rel, abs) {
    n <- length(profit)
    low <- pmin(profit, 0)
    R1 <- sum(pmax(profit, 0)) - debt
    width <- base::abs(profit)
    tables <- lapply(seq_len(n), function(k) .debt_focal_table(shape, log_ratio[k]))
    shifted_cdf <- function(k, x) {
        # P(X_k - low_k <= x) for x >= 0.
        if (profit[k] > 0) {
            c <- pmin(1, x / width[k])
            return(.debt_logit_cdf(stats::qlogis(c) + log_ratio[k], shape))
        }
        c <- pmax(0, 1 - x / width[k])
        .debt_logit_cdf(stats::qlogis(c) + log_ratio[k], shape, lower.tail = FALSE)
    }
    # Exact mass and first moment of X_k - low_k on [x0, x1]. With
    # G(c) = E[(1 - V) 1{V <= c}], E[V 1{V <= c}] = P(V <= c) - G(c).
    cell_moment <- function(k, x0, x1) {
        if (profit[k] > 0) {
            c <- pmin(1, pmax(0, c(x0, x1) / width[k]))
        } else {
            c <- pmin(1, pmax(0, 1 - c(x1, x0) / width[k]))
        }
        y <- stats::qlogis(c) + log_ratio[k]
        P <- .debt_logit_cdf(y, shape)
        G <- tables[[k]](stats::plogis(y), y)[, "g"]
        first <- if (profit[k] > 0) profit[k] * ((P[2] - G[2]) - (P[1] - G[1])) else width[k] * (G[2] - G[1])
        c(P[2] - P[1], first)
    }
    # Exponential tilting moves rare solvent sums above FFT roundoff.
    # A common exponential factor commutes with convolution. Select its
    # rate once on the coarse grid, targeting a joint mean near R1, and
    # undo it at each leave-one-out sum before evaluating focal moments.
    tau <- 0
    solve_grid <- function(N, tilt = FALSE) {
        delta <- R1 / N
        edges <- delta * (0:N)
        L <- stats::nextn((n - 1L) * N + 1L, factors = 2L)
        # A support end inside a cell puts that cell's mass away from the
        # cell midpoint by O(delta), with an error that depends on where the
        # end falls and defeats extrapolation. Split each end cell's exact
        # mass between neighboring midpoints so its exact mean is preserved.
        place <- function(mass, j, moment) {
            m <- moment[1]
            if (!(m > 0)) return(mass)
            mu <- moment[2] / m
            center <- (j + .5) * delta
            # Remove only this end's own mass. When a market spans one or two
            # cells, its other end may already have placed mass in this cell.
            mass[j + 1L] <- mass[j + 1L] - m
            if (mu < center && j >= 1L) {
                theta <- (mu - center + delta) / delta
                mass[j] <- mass[j] + m * (1 - theta)
                mass[j + 1L] <- mass[j + 1L] + m * theta
            } else if (mu > center) {
                theta <- (mu - center) / delta
                mass[j + 1L] <- mass[j + 1L] + m * (1 - theta)
                mass[j + 2L] <- mass[j + 2L] + m * theta
            } else {
                mass[j + 1L] <- mass[j + 1L] + m
            }
            mass
        }
        masses <- lapply(seq_len(n), function(k) {
            mass <- numeric(L)
            if (profit[k] == 0) {
                mass[1] <- 1
            } else {
                mass[seq_len(N)] <- diff(shifted_cdf(k, edges))
                top <- floor(width[k] / delta)
                if (width[k] < R1 && top >= 1L && top < N) {
                    mass <- place(mass, top, cell_moment(k, top * delta, width[k]))
                }
                mass <- place(mass, 0L, cell_moment(k, 0, min(delta, width[k])))
            }
            mass
        })
        if (tilt) {
            x <- (0:N) / N
            center <- function(rate) {
                factor <- exp(-rate * x)
                sum(vapply(masses, function(mass) {
                    w <- mass[seq_along(x)] * factor
                    if (sum(w) == 0) .debt_stop("integration_failure", "unresolved solvent tail")
                    sum(x * w) / sum(w)
                }, numeric(1))) - 1
            }
            if (center(0) > 0) {
                if (center(300) > 0)
                    .debt_stop("integration_failure", "unresolved solvent tail beyond FFT range")
                tau <<- stats::uniroot(center, c(0, 300), tol = .01)$root
            }
        }
        if (tau > 0) {
            weight <- exp(-tau * (0:N) / N)
            masses <- lapply(masses, function(mass) {
                mass[seq_along(weight)] <- mass[seq_along(weight)] * weight
                mass
            })
        }
        transforms <- lapply(masses, stats::fft)
        degenerate <- profit == 0
        prefix <- vector("list", n + 1L)
        suffix <- vector("list", n + 1L)
        prefix[[1]] <- suffix[[n + 1L]] <- rep(1 + 0i, L)
        for (k in seq_len(n)) prefix[[k + 1L]] <- prefix[[k]] * transforms[[k]]
        for (k in n:1) suffix[[k]] <- suffix[[k + 1L]] * transforms[[k]]
        markets <- if (risk) 1L else seq_len(n)
        out <- matrix(0, length(markets), 3L)
        for (i in seq_along(markets)) {
            m <- markets[i]
            w <- Re(stats::fft(prefix[[m]] * suffix[[m + 1L]], inverse = TRUE))[seq_len(N + 1L)] / L
            w <- pmax(w, 0)
            if (tau > 0) w <- w / weight
            centers <- sum(!degenerate[-m]) / 2
            remaining <- R1 + low[m] - (0:N + centers) * delta
            focal <- .debt_focal_moments(remaining, profit[m], log_ratio[m], shape, tables[[m]])
            out[i, ] <- colSums(w * focal)
        }
        out
    }
    N <- 2048L
    coarse <- solve_grid(N)
    if (min(coarse[, 3]) < 1e-6) coarse <- solve_grid(N, tilt = TRUE)
    # Two error estimates. The Richardson difference bounds the error of the
    # finer grid. Once three grids exist, the change in the extrapolated value
    # bounds the error of the extrapolation itself, which is what is returned.
    # The second matters when a market spans only a few cells, for example a
    # nominally absent firm's small share, and the grid error decays slowly.
    previous <- NULL
    repeat {
        fine <- solve_grid(2L * N)
        value <- fine + (fine - coarse) / 3
        error <- base::abs(fine - coarse) / 3
        if (!is.null(previous)) error <- pmin(error, base::abs(value - previous))
        target <- if (risk) error[, 3] <= pmax(abs, rel * base::abs(value[, 3])) else
            error[, 1:2] <= rel * base::abs(value[, 1:2])
        if (all(target)) break
        previous <- value
        N <- 2L * N
        coarse <- fine
        if (N > 2L^17)
            .debt_stop("integration_failure", paste0("convolution grid failed its error bound; error = ",
                max(error)))
    }
    columns <- if (risk) 3L else 1:2
    .debt_rule$error <- max(.debt_rule$error,
        max(error[, columns] / pmax(base::abs(value[, columns]), 1e-300)))
    if (risk) return(value[1, 3])
    list(g = value[, 1], h = value[, 2])
}

# Integration method and the largest relative error estimate of the
# solvency moments at the model's pre- and post-merger prices. One market
# has no embedded estimate. Higher dimensions report the outer rule's
# Kronrod-Gauss differences or the Richardson estimate of the grid.
.debt_integration_report <- function(model) {
    n <- length(unique(model@marketID))
    method <- c("Beta moments with shift adjustment", "Gauss-Kronrod panels", "FFT convolution with exact uniform cases")[min(n, 3L)]
    tolerance <- .debt_integration_tolerance(model@control.cub, n)
    .debt_rule$error <- 0
    status <- tryCatch({
        .debt_shares(model, TRUE)
        .debt_shares(model, FALSE)
        "ok"
    }, error = function(e) conditionMessage(e))
    list(method = method, relative_error = if (n > 1L && status == "ok") .debt_rule$error else NA_real_,
         rel_tolerance = tolerance[["rel"]], abs_tolerance = tolerance[["abs"]], status = status)
}
