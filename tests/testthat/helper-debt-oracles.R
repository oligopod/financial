# Independent oracles for the solvency-weighted outside-share moments.
#
# Notation follows .debt_survival_moments(): U_k ~ Beta(a, b) is the outside
# share at fitted premerger prices, V_k = plogis(qlogis(U_k) - log_ratio_k) is
# the current outside share, and a firm with conditional market profits A_k
# and one payment D is solvent when sum_k A_k (1 - V_k) >= D, equivalently
# sum_k A_k V_k <= R0 = sum(A) - D. For each market m the pricing moments are
#   g_m = E[(1 - V_m) 1{solvent}],  h_m = E[V_m (1 - V_m) 1{solvent}].
#
# These oracles deliberately avoid the package's coordinates. They integrate
# over y = logit(U) with the logit-Beta density, obtain the innermost market's
# probability in closed form from pbeta(), and split every outer integral at
# the points where an inner support edge is crossed.

oracle_logit_density <- function(y, shape) {
    exp(shape[1] * stats::plogis(y, log.p = TRUE) +
        shape[2] * stats::plogis(-y, log.p = TRUE) - lbeta(shape[1], shape[2]))
}

# P(A V <= x) for one market, any sign of A.
oracle_market_cdf <- function(x, A, log_ratio, shape) {
    vapply(x, function(xi) {
        if (A == 0) return(as.numeric(xi >= 0))
        cutoff <- xi / A
        if (A > 0) {
            if (cutoff <= 0) return(0)
            if (cutoff >= 1) return(1)
            stats::pbeta(stats::plogis(stats::qlogis(cutoff) + log_ratio), shape[1], shape[2])
        } else {
            if (cutoff <= 0) return(1)
            if (cutoff >= 1) return(0)
            stats::pbeta(stats::plogis(stats::qlogis(cutoff) + log_ratio), shape[1], shape[2],
                lower.tail = FALSE)
        }
    }, numeric(1))
}

# Integrate f(y) over the real line, splitting at the supplied y values.
oracle_integrate_line <- function(f, breaks, rel.tol = 1e-11) {
    breaks <- sort(unique(breaks[is.finite(breaks)]))
    edges <- c(-Inf, breaks, Inf)
    sum(vapply(seq_len(length(edges) - 1L), function(i)
        stats::integrate(f, edges[i], edges[i + 1L], rel.tol = rel.tol,
            abs.tol = 1e-15, subdivisions = 2000L)$value, numeric(1)))
}

# All subset sums of x: the levels where a sum of bounded terms has a kink.
oracle_subset_sums <- function(x) {
    if (!length(x)) return(0)
    unique(as.vector(as.matrix(expand.grid(rep(list(0:1), length(x)))) %*% x))
}

# y values at which r - A V(y) equals one of the critical levels.
oracle_y_breaks <- function(r, A, log_ratio, levels) {
    if (A == 0) return(numeric())
    v <- (r - levels) / A
    v <- v[v > 0 & v < 1]
    c(stats::qlogis(v) + log_ratio, log_ratio)
}

# P(sum_{k in set} A_k V_k <= r) by recursive nested quadrature.
oracle_sum_cdf <- function(r, A, log_ratio, shape, set) {
    if (length(set) == 1L) return(oracle_market_cdf(r, A[set], log_ratio[set], shape))
    j <- set[1]
    rest <- set[-1]
    vapply(r, function(ri) {
        f <- function(y) {
            v <- stats::plogis(y - log_ratio[j])
            oracle_logit_density(y, shape) *
                oracle_sum_cdf(ri - A[j] * v, A, log_ratio, shape, rest)
        }
        oracle_integrate_line(f, oracle_y_breaks(ri, A[j], log_ratio[j], oracle_subset_sums(A[rest])))
    }, numeric(1))
}

# Pricing moments and survival for every market, n <= 3 is practical.
oracle_debt_moments <- function(profit, debt, shape, log_ratio = numeric(length(profit))) {
    n <- length(profit)
    R0 <- sum(profit) - debt
    one <- function(m, weight) {
        others <- setdiff(seq_len(n), m)
        f <- function(y) {
            v <- stats::plogis(y - log_ratio[m])
            w <- switch(weight, g = 1 - v, h = v * (1 - v), p = 1)
            inner <- if (length(others)) oracle_sum_cdf(R0 - profit[m] * v, profit, log_ratio,
                shape, others) else as.numeric(R0 - profit[m] * v >= 0)
            oracle_logit_density(y, shape) * w * inner
        }
        oracle_integrate_line(f, oracle_y_breaks(R0, profit[m], log_ratio[m],
            oracle_subset_sums(profit[others])))
    }
    list(g = vapply(seq_len(n), one, numeric(1), weight = "g"),
         h = vapply(seq_len(n), one, numeric(1), weight = "h"),
         survival = one(1L, "p"))
}

# Exact moments for independent uniform U without a shift, any number of
# markets with positive profits. The distribution of a sum of scaled uniforms
# is the inclusion-exclusion (Irwin-Hall type) formula with positive parts:
#   P(sum_{k in S} A_k U_k <= s) = sum_{T subset S} (-1)^|T| (s - sum_T A)_+^d / (d! prod_S A).
# This is the clipped version of the closed form the legacy Monte Carlo code
# applied without positive parts.
oracle_uniform_sum_cdf <- function(s, A) {
    d <- length(A)
    if (d == 0L) return(as.numeric(s >= 0))
    subsets <- as.matrix(expand.grid(rep(list(0:1), d)))
    shift <- as.vector(subsets %*% A)
    sign <- (-1)^rowSums(subsets)
    vapply(s, function(si) {
        if (si <= 0) return(0)
        if (si >= sum(A)) return(1)
        sum(sign * pmax(si - shift, 0)^d) / (factorial(d) * prod(A))
    }, numeric(1))
}

oracle_uniform_moments <- function(profit, debt, rel.tol = 1e-12) {
    n <- length(profit)
    stopifnot(all(profit > 0))
    R0 <- sum(profit) - debt
    one <- function(m, weight) {
        others <- profit[-m]
        breaks <- (R0 - oracle_subset_sums(others)) / profit[m]
        breaks <- sort(unique(c(0, 1, breaks[breaks > 0 & breaks < 1])))
        f <- function(u) {
            w <- switch(weight, g = 1 - u, h = u * (1 - u), p = 1)
            w * oracle_uniform_sum_cdf(R0 - profit[m] * u, others)
        }
        sum(vapply(seq_len(length(breaks) - 1L), function(i)
            stats::integrate(f, breaks[i], breaks[i + 1L], rel.tol = rel.tol,
                abs.tol = 1e-16, stop.on.error = rel.tol < 1e-10)$value, numeric(1)))
    }
    list(g = vapply(seq_len(n), one, numeric(1), weight = "g"),
         h = vapply(seq_len(n), one, numeric(1), weight = "h"),
         survival = one(1L, "p"))
}
