\name{model_transition}
\alias{model_transition}
\title{Convert a debt market to a different demand or conduct model}
\description{
Inspect what a conversion requires and preserves. Use
\code{\link[antitrust]{respecify}()} on a \code{\linkS4class{DebtFit}}
to carry out the conversion. See \code{\link{debt-scenarios}} for the method.
}
\usage{
model_transition(from, to, preserve = c("costs", "baseline"))
}
\arguments{
\item{from,to}{Debt specifications from \code{\link{model_spec}}. A pair
of antitrust specifications without a \code{preserve} argument passes
through to \code{\link[antitrust]{model_transition}}.}
\item{preserve}{Keep production costs and solve again, or reproduce
baseline prices and expected units and infer target costs.}
}
\value{
A list including \code{required_arguments}, \code{retain}, \code{derived},
\code{discarded}, \code{recompute} and \code{single_market}.
The lookup describes the conversion before any explicit overrides.
The new fit records the transition in \code{fit@diagnostics$transition}.
}
\details{
Each of the ten games can serve as source or target, subject to the market
and feasibility restrictions below. Conversions use the pre-change market
of the supplied fit. They carry over product and market IDs, ownership,
fixed debt contributions and the two Beta shapes. The new fit discards
post-change scenarios and calibration inputs. Apply the same proposal
again to compare merger predictions. No margins are refitted.

When changing demand, supply the target slope by market, \code{gamma}
above one for CES or negative \code{alpha} for Logit. Prices and sales
alone do not identify that slope. CES uses potential spending and Logit
uses potential units. Converted qualities have a common normalization
within each market. Use the resulting \code{coef(fit)$meanval} scale
for new entrants.

Buyer powers and per-win financing carry across a demand change within
their respective games. Leaving the game discards those inputs. Supply
them again on return. Auction financing defaults to zero. When entering
bargaining, supply \code{bargpowerPre} for every product for baseline
conversion. Fixed-cost conversions retain the existing default of one half.
}
\section{Fixed production costs}{
With \code{preserve = "costs"}, a conduct change holds demand fixed and
solves the target game. For a demand change the converter matches ordinary
demand at one common vector of positive prices \code{at}, by default the
source's reported prices. With Logit conditional shares \eqn{s_j}, set
\eqn{A=\sum_j p_j s_j}, CES weights at the reference prices proportional
to \eqn{p_j s_j}, and CES market size to \eqn{A} times Logit market size.
In reverse divide expenditure shares by price, then use their sum as the
scale factor. Matching the inside index relative to the outside weight
preserves units at those prices for every outside draw.

This is a pointwise demand comparison. In auctions and Cournot the
reported prices summarize state prices. Actual expected sales and equilibrium
prices can change. Use the same \code{at} in both directions and restore
the original slope and conduct inputs to reverse the demand mapping.
}
\section{Matching a baseline}{
With \code{preserve = "baseline"}, each product keeps its reported price,
unconditional expected units and expected revenue. For each market, divide
inside units (Logit) or spending (CES) by source market size to obtain
mean participation. Divide the corresponding target total by that fraction
to obtain target market size. The converter retains the Beta shapes and
solves for the relative outside weight consistent with this fraction.
This can change the distribution of outside utility in target units.

The converter inverts target conduct equations at those prices, including
the dependence of default on costs. Cournot uses expected clearing prices.
Logit auctions recover bids by subtracting unit rents from payments. CES
auctions recover the firm cost indices from expected spending shares and
use the ratio of expected revenue to expected units to recover bids.
Per-win financing is then deducted to recover production costs.
Margins, default probabilities, welfare and merger predictions can change.
The solver verifies the equations and sales. It does not prove uniqueness.
}
\section{Limits}{
Cournot, second-score auctions and Logit bargaining require one market.
Other targets allow the balanced multi-market structure of
\code{\link{debt-games}}. Baseline matching requires positive quantities,
interior participation and admissible target costs. A requested slope,
payment or financing expense can make the conversion infeasible. The
converter stops if it cannot verify the solution. It never substitutes
a different slope. Bank liquidity models require distinct balance-sheet
and rate inputs and have no debt conversion.
}
\examples{
f <- financial::synthetic_market("logit", "bertrand", seed = 71)
from <- financial::model_spec("debt", "logit", "bertrand")
to <- financial::model_spec("debt", "ces", "cournot")
financial::model_transition(from, to, preserve = "baseline")$required_arguments
x <- antitrust::respecify(f, demand = "ces", conduct = "cournot",
                          gamma = 5, preserve = "baseline")
all.equal(calcQuantities(x), calcQuantities(f), tolerance = 1e-6)
y <- antitrust::respecify(f, demand = "ces", conduct = "cournot",
                          gamma = 5, preserve = "costs")
cbind(source = calcPrices(f), matched = calcPrices(x), fixed = calcPrices(y))
}
