# A continuum of second-score opportunities shares one outside shock.
# Per-win financing enters the bid. Fixed debt is paid from total rents.
.auction_state <- function(m, pre, p, f, D, cost) {
    shape <- m@shareOutParm
    M <- m@mktSize
    firms <- names(D)
    total <- function(x) as.numeric(rowsum(x, f, reorder = FALSE))
    if (m@demand == "logit") {
        a <- -m@slopes$alpha
        index <- .market_index(m, cost)
        shift <- .market_shift(m, pre, index, calcMC(m))
        S <- total(index$s)
        # Firm rent per opportunity is -log(1 - win share) / a.
        rent <- .market_integral(shape, function(y) {
            u <- stats::plogis(y - shift)
            loss <- -log1p(-outer(1 - u, S))
            if (length(S) == 1L) loss[, 1] <- -stats::plogis(y - shift, log.p = TRUE)
            loss
        }, shift = shift) / a
        participation <- .debt_survival_moments(1, 0, shape, log_ratio = shift)$g
        units <- M * participation * index$s
        payment <- cost + (rent / (participation * S))[f]
        critical <- -expm1(-a * D / M) / S
        cuts <- shift - stats::qlogis(pmin(1, critical))
        if (length(S) == 1L) cuts <- shift - a * D / M - log(critical)
        outside <- 1 - participation
    } else {
        # At a given outside weight Z, the antitrust CES payment identity
        # implies s_f = X_f / (B + X_f), X_f = sum_j v_j c_j^(1-gamma).
        # Solve Z/B + sum_f s_f = 1, then recover quantities at state prices.
        gamma <- m@slopes$gamma
        index <- .market_index(m, cost)
        S <- total(index$s)
        # Shares here use the cost index, while the default outside
        # benchmark uses the reported (quantity-weighted) payment.
        ref <- m@slopes$referencePrices
        if (is.null(ref)) ref <- if (pre) p else m@pricePre
        shift <- if (!is.null(m@slopes$logOutside)) index$logB - m@slopes$logOutside else
            index$logB - .market_index(m, ref)$logB
        # B and Z below are measured relative to the aggregate cost index.
        evaluate <- function(y) {
            z <- y - shift
            draw <- .ces_auction_draw(z,S,gamma)
            share <- draw$share
            discount <- draw$discount
            cbind(share, share * discount)
        }
        value <- .market_integral(shape, evaluate, shift = shift)
        rev <- value[seq_along(S)]
        volume <- value[length(S) + seq_along(S)]
        payment <- cost * (rev / volume)[f]
        units <- M * index$s / S[f] * volume[f] / cost
        outside <- 1 - sum(rev)
        cuts <- vapply(seq_along(S), function(i) {
            if (D[i] == 0) return(Inf)
            if (D[i] >= M) return(-Inf)
            target <- D[i] / M
            if (length(S) == 1L) {
                # Solve in log(1-s) so high face values remain resolvable.
                x <- stats::uniroot(function(t) exp(-t) + exp(-t / (gamma - 1)) -
                    exp(-t * gamma / (gamma - 1)) - (1 - target),
                    c(0, max(1, gamma - 1) * 50), tol = 1e-12)$root
                return(shift - 2 * x - log(-expm1(-x)))
            }
            critical <- stats::uniroot(function(s)
                s * (-expm1(log1p(-s) / (gamma - 1))) - target, c(0, 1), tol = 1e-13)$root
            B <- S[i] * (1 - critical) / critical
            u <- 1 - sum(S / (B + S))
            if (u <= 0) -Inf else shift + log(B) + log(u)
        }, numeric(1))
    }
    risk <- rbind(threshold = stats::plogis(cuts), default = .debt_logit_cdf(cuts, shape, FALSE))
    colnames(risk) <- firms
    list(residual = p - payment, check = "payment identity", risk = risk,
         outside = matrix(outside, 1L, length(D), dimnames = list(m@marketID[1], firms)),
         units = units, revenue = payment * units)
}

.ces_auction_draw <- function(z, S, gamma) {
    if (length(S)==1L) {
        # B^2 = Z(B+1). Avoid subtracting near-unit shares in the lower tail.
        b <- z
        i <- z < 40
        b[i] <- z[i]/2 + asinh(exp(z[i]/2)/2)
        share <- matrix(stats::plogis(-b),ncol=1L)
        discount <- matrix(exp(stats::plogis(b,log.p=TRUE)/(gamma-1)),ncol=1L)
        return(list(logIndex=b,share=share,discount=discount))
    }
    lo <- z
    hi <- pmax(z, 0) + log1p(exp(-abs(z)))
    for (i in 1:55) {
        b <- (lo + hi) / 2
        share <- stats::plogis(outer(-b, log(S), "+"))
        high <- rowSums(share) < -expm1(z - b)
        hi[high] <- b[high]
        lo[!high] <- b[!high]
    }
    discount <- exp(stats::plogis(outer(b, log(S), "-"), log.p = TRUE) / (gamma - 1))
    list(logIndex = b, share = share, discount = discount)
}
