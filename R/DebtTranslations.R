# antitrust's registry accepts only its own specs. Keep its public lookup
# working when financial is attached after antitrust.
model_transition <- function(from, to, preserve = c("costs", "baseline")) {
    if (inherits(from, "antitrust_model_spec") && inherits(to, "antitrust_model_spec") &&
        missing(preserve)) return(antitrust::model_transition(from, to))
    debt <- function(x) inherits(x, "financial_model_spec") && identical(x$family, "debt") &&
        identical(x, model_spec("debt", x$demand, x$conduct))
    if (!debt(from) || !debt(to))
        stop("Supply two financial debt specifications. Bank liquidity has no debt conversion.")
    preserve <- match.arg(preserve)
    baseline <- preserve == "baseline"
    change <- from$demand != to$demand
    same <- from$conduct == to$conduct
    field <- function(x) switch(x$conduct, bargaining = "bargpowerPre",
        auction2nd = "financingPre", NULL)
    list(from = from, to = to, preserve = preserve,
         kind = if (change) "demand" else if (!same) "conduct" else "same",
         required_arguments = c(character(), if (change) switch(to$demand, logit = "alpha", ces = "gamma"),
             if (baseline && !same && to$conduct == "bargaining") "bargpowerPre"),
         retain = c("productID", "marketID", "labels", "ownerPre", "debtPre", "shareOutParm",
             if (same) field(from), if (!change) switch(to$demand, logit = "alpha", ces = "gamma"),
             if (!change) "mktSize", if (baseline) c("prices","quantities") else "mcPre",
             if (!baseline && !change) c("meanval","logOutside")),
         derived = c(character(), if (change) "mktSize", if (change || baseline) c("meanval","logOutside"),
             if (baseline) "mcPre"),
         discarded = c(if (!same) field(from), "post-change scenarios", "calibration inputs"),
         recompute = c(if (!baseline) c("prices","quantities"), "margins","default risk"),
         single_market = to$conduct %in% c("cournot","auction2nd") ||
             (to$conduct == "bargaining" && to$demand == "logit"),
         calibration_required = FALSE)
}

# s denotes conditional spending shares for CES and conditional unit shares
# for Logit. shift is log(inside index / outside benchmark). The common
# normalization within each market cancels for every outside shock.
.debt_weights <- function(m, p, s, shift) {
    eta <- if (m@demand == "ces") (1 - m@slopes$gamma) * log(p) else m@slopes$alpha * p
    level <- log(s) - eta
    scale <- apply(matrix(level, length(m@mktSize)), 1L, max)
    v <- level - scale
    if (m@demand == "ces") v <- exp(v)
    m@slopes$meanval <- unname(v)
    m@slopes$logOutside <- unname(-scale - shift)
    m
}

# At the reference prices, changing units to expenditure multiplies each
# product's weight by price, and the reverse divides by price. Scale market
# size by the same normalizer to preserve units pointwise in the shock.
.debt_translate_costs <- function(source, m, p) {
    ix <- .market_index(source, p)
    w <- if (m@demand == "ces") ix$s * p else ix$s / p
    scale <- rowSums(matrix(w, length(m@mktSize)))
    m@mktSize <- .debt_market_size(unname(source@mktSize * scale), unique(m@marketID))
    .debt_weights(m, p, w / scale, ix$logB - source@slopes$logOutside)
}

# Invert mean participation. Under Cournot the reported prices are
# expectations of market-clearing prices, so the posted-price inverse
# cannot be used even when the demand system stays the same.
.debt_participation_shift <- function(m, y) {
    shape <- m@shareOutParm
    quantity <- m@conduct == "cournot"
    if (quantity && m@demand == "logit")
        return(stats::qlogis(y) + digamma(shape[1]) - digamma(shape[2]))
    vapply(y, function(target) {
        excess <- function(x) {
            if (quantity) {
                .market_integral(shape, function(u)
                    .ces_inside(u - x, m@slopes$gamma, log(target)), shift = x) - target
            } else .debt_survival_moments(1, 0, shape, log_ratio = x)$g - target
        }
        stats::uniroot(excess, c(-40,40), tol = 1e-11, extendInt = "upX")$root
    }, numeric(1))
}

# In a CES auction, recover each owner's cost index relative to the outside
# benchmark from its unconditional expenditure share. Within an owner all
# goods have a common state discount. Hence the ratio of expected discounted
# expenditure to expenditure gives effective cost divided by reported price.
.debt_auction_indices <- function(m, s, y) {
    f <- match(m@ownerPre, unique(m@ownerPre))
    target <- y * c(rowsum(s, f, reorder = FALSE))
    n <- length(target)
    evaluate <- function(x, result = FALSE) {
        shift <- max(x) + log(sum(exp(x - max(x))))
        S <- exp(x - shift)
        moments <- .market_integral(m@shareOutParm, function(u) {
            draw <- .ces_auction_draw(u - shift, S, m@slopes$gamma)
            cbind(draw$share, draw$share * draw$discount)
        }, shift = shift)
        rev <- moments[seq_len(n)]
        if (!result) return(log(rev / target))
        list(cost = m@pricePre * (moments[n + seq_len(n)] / rev)[f],
             s = S[f] * s * y / target[f], shift = shift)
    }
    root <- .market_root(log(target / (1-y)), evaluate)
    evaluate(root, TRUE)
}

.debt_translate_baseline <- function(source, m) {
    p <- unname(source@pricePre)
    q <- unname(.debt_units(source, TRUE))
    aggregate <- function(x) rowSums(matrix(x, length(source@mktSize)))
    y <- aggregate(if (source@demand == "ces") q * p else q) / source@mktSize
    if (any(!is.finite(y) | y <= 0 | y >= 1) || any(!is.finite(q) | q <= 0))
        stop("Baseline conversion requires positive units and interior participation.")
    w <- if (m@demand == "ces") q * p else q
    s <- w / aggregate(w)
    if (source@demand != m@demand)
        m@mktSize <- .debt_market_size(unname(aggregate(w) / y), unique(m@marketID))
    auction <- m@conduct == "auction2nd"
    if (auction && m@demand == "ces") {
        bid <- .debt_auction_indices(m, s, y)
        m <- .debt_weights(m, bid$cost, bid$s, bid$shift)
        cost <- bid$cost
    } else {
        shift <- .debt_participation_shift(m, y)
        if (!auction && source@conduct != "auction2nd" && source@demand == m@demand) {
            m@slopes$logOutside <- unname(.market_index(m, p)$logB - shift)
        } else m <- .debt_weights(m, p, s, shift)
        if (auction) {
            # A trial bid equal to payment gives the unit rent at the
            # desired shares. Move intercepts with bids to keep shares fixed.
            m@mcPre <- p - m@financingPre
            cost <- p + .market_state(m, TRUE, p)$residual
            m <- .debt_weights(m, cost, s, shift)
        } else {
            # Solve the target conduct equations at the supplied prices.
            # Costs enter the solvency cutoff, even conditional on demand.
            equations <- function(x) {
                m@mcPre <- p * x
                .market_state(m, TRUE, p)$residual / p
            }
            cost <- p * .market_root(numeric(length(p)), equations)
        }
    }
    production <- unname(cost - m@financingPre)
    if (any(production < -1e-9 * p) || (m@demand == "ces" && any(cost <= 0)))
        stop("No admissible baseline conversion at the recovered costs. Check slope and financing.")
    m@mcPre <- m@mcPost <- pmax(0, production)
    m@financingPost <- m@financingPre
    state <- .market_state(m, TRUE, p)
    if (max(abs(c(state$residual / p, state$units / q - 1))) > 1e-7)
        stop("Could not verify target prices and expected quantities.")
    m
}
