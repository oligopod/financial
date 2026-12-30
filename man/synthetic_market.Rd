\name{synthetic_market}
\alias{synthetic_market}
\title{Simulate debt models on the same market draw}
\description{
Draw a single market and solve one or more debt models on it.
The default holds demand parameters fixed as conduct changes.
Observed mode instead recovers demand to reproduce common inside
shares and a reference margin under each form of competition.
}
\usage{
synthetic_market(demand = "logit", supply = "bertrand",
    mode = c("primitives", "observed"), ..., conduct, market = NULL,
    seed = NULL, shareOutParm = c(4, 6), mktSize = NULL,
    debtPre = NULL, debt_fraction = .1, parameters = NULL,
    bargpowerPre = NULL, financingPre = NULL)
}
\arguments{
\item{demand}{One or both of \code{"logit"} and \code{"ces"}, or \code{"all"}.}
\item{supply, conduct}{Choose one or more of \code{"bertrand"}, \code{"cournot"},
\code{"moncom"}, \code{"auction2nd"} and \code{"bargaining"}, or \code{"all"}.
\code{conduct} is a named alias for \code{supply}.}
\item{mode}{Choose \code{"primitives"} for common demand or \code{"observed"}
for common observed targets.}
\item{...}{Named inputs for \code{\link[antitrust]{fake_market}}.
Use \code{n_firms} (default three) and \code{n_products} (one count or
one per firm). A separate single-product reference firm is added.
Use \code{dirichlet_alpha}, \code{outside_beta} or \code{shares} for
the active products, and \code{costs}, \code{cost_rule},
\code{cost_level} or \code{cost_range} for production costs.
Supply \code{reference_margin} or draw it over \code{margin_range},
default \code{c(.12,.28)}. Product vectors include the reference product
last, except \code{dirichlet_alpha} which excludes it.}
\item{market}{An optional unsolved observed design from
\code{antitrust::fake_market()} with no passive share. Omit seed and
design inputs when reusing a market.}
\item{seed}{Optional integer seed. An explicit seed leaves the caller's
random seed unchanged. If omitted, the generator draws one seed.
The usual \code{fake_market()} random-number restrictions apply.}
\item{shareOutParm}{Two positive Beta shapes for the common outside
option at benchmark prices. The \code{outside_beta} design argument
controls the active reference firm's share, a separate quantity.}
\item{mktSize}{Potential units for Logit or potential expenditure for CES.
Defaults to one unit for Logit and the corresponding reference-price
budget for CES. A supplied scalar uses each model's native units, so
implied debt can then differ across demand systems.}
\item{debtPre}{Optional vector of fixed payment contributions by product.
Contributions sum by owner. The same vector applies to all models.}
\item{debt_fraction}{Nonnegative fraction of benchmark gross margin used
for debt when \code{debtPre} is omitted. Zero gives a debt-free design.}
\item{parameters}{Optional named list for one demand in primitives mode.
Supply \code{alpha} (negative) for Logit or \code{gamma} (above one) for CES,
and optionally \code{meanval} by product. You can also put
\code{shareOutParm} here. Specified qualities override those derived
from the design shares.}
\item{bargpowerPre}{Buyer powers by product for bargaining only.
The default is one half.}
\item{financingPre}{Nonnegative expenses per unit won for auctions only.
The default is zero.}
}
\details{
All models share the product and ownership IDs, production costs, payment
contributions within a demand system and outside-option law. The final
reference product is an active competitor. It is distinct from the
passive outside option. See \code{\link{debt-games}} for the timing and
interpretation of prices, payments and quantities.

Let m denote the reference margin, s the design shares and c the
production costs. Benchmark prices are \eqn{p^*_j=c_j/(1-m)}.
Let P be the reference product's benchmark price. Potential expenditure
is \eqn{M P} for Logit with M potential units and M for CES with M units
of expenditure. Each product contributes \code{debt_fraction} times
its design share times m times potential expenditure to its owner's
payment. The rule uses no solved prices or model-specific profits.

In primitives mode the default Logit coefficient is \eqn{-1/(mP)} and
the CES elasticity is \eqn{1/m}. The quality vector reproduces the
design shares at the benchmark prices. The outside weight equals the
inside index at these same prices times \eqn{U/(1-U)}, where U follows
the supplied Beta law. Each conduct model solves for its own equilibrium
using that fixed distribution, including when financing changes bids.
The benchmark prices are stored in \code{fit@parameters$referencePrices}.

In observed mode the reference price equals effective cost divided by
\eqn{1-m}. The solver finds the other prices, slope and relative qualities
that match conditional unit shares for Logit or expenditure shares for CES.
The Beta law refers to each model's own baseline as in ordinary debt
specification. Equilibrium prices and recovered demand can differ by conduct.

A failed equilibrium rejects the whole comparison. Use
\code{\link[antitrust]{simulate_markets}} with
\code{generator = financial::synthetic_market} and all requested models
in one call for matched replications. Inspect rejection reasons and seeds.
An unsuccessful solve does not establish nonexistence.
}
\value{
One \code{\linkS4class{DebtFit}} for a single model, otherwise a list
named by demand and conduct, such as \code{"ces::cournot"}.
\code{fit@diagnostics$synthetic} records the seed, original market,
debt contributions, size, outside shapes, realized shares and reference
margin, and maximum absolute scaled residual. Draw diagnostics use design
order. Fit rows follow the package's sorted order. Use named product IDs
when calling \code{antitrust::simulate()}. \code{financial_results()}
reports expected quantities including sales in default states.
}
\examples{
fits <- financial::synthetic_market("ces", c("bertrand", "moncom"),
    seed = 71, n_firms = 2, n_products = c(2, 1), cost_rule = "uniform")
owners <- c("1" = "1", "2" = "1", "3" = "1", "4" = "3")
deals <- lapply(fits, antitrust::simulate, ownerPost = owners)
sapply(deals, function(x) financial_results(x)$prices$post)

draw <- fits[[1]]@diagnostics$synthetic$market
matched <- financial::synthetic_market("logit", "bertrand",
    mode = "observed", market = draw)
matched@diagnostics$synthetic$reference_margin
}
