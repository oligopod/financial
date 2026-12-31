# financial

Can a merger raise prices and still reduce the buyer’s risk of default?
If two banks merge, how much of the change in loan and deposit rates comes
from sharing cash reserves?

`financial` extends [antitrust](https://oligopod.github.io/antitrust/) with
two model families. In the debt models, owners face uncertain demand.
They keep the profits left after debt payments and have
limited liability if the firm defaults. The bank model separates the effect
of joint pricing from the savings banks can realize by pooling liquidity.

## Installation

Run this in a fresh R session with R 4.0 or later. All three guides work with
supplied inputs and require no Bayesian estimation.

```r
install.packages("financial", repos = c(
  oligopod = "https://oligopod.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))
```

## Choose demand and conduct

Use `financial::model_spec("debt", demand, conduct)`. The default remains
Logit Bertrand. Both `"logit"` and `"ces"` support these choices.

| Conduct | What debt changes | Markets |
| --- | --- | --- |
| `bertrand` | Firms set prices to maximize expected equity. | One or more |
| `cournot` | Firms commit output before demand is known. Prices clear afterward. | One |
| `moncom` | Risk changes while the atomistic markup stays fixed. | One or more |
| `auction2nd` | Fixed debt changes default risk. Financing paid only on wins enters bids. | One |
| `bargaining` | Logit uses equity gains over disagreement. CES scales the solvent markup by the seller share. | One for Logit, one or more for CES |

For example, compare a CES auction with a higher fixed payment to one
with an extra financing cost per unit won.

```r
library(financial)
fit <- antitrust::specify_model(financial::model_spec("debt", "ces", "auction2nd"),
  parameters = list(gamma = 4, meanval = c(1, 1.2), shareOutParm = c(2, 3)),
  prices = c(5, 5), mcPre = c(3, 3.2), ownerPre = c("A", "B"),
  productID = c("x", "y"), mktSize = 10, debtPre = c(.1, .2))
fixed <- antitrust::simulate(fit, debtPost = c(x = .2, y = .2))
funded <- antitrust::simulate(fit, financingPost = c(x = .1, y = 0))
financial_results(fixed)$uncertainty_delta
financial_results(funded)$prices
```

Use `help("debt-games", package = "financial")` for the assumptions and
calibration inputs. CES uses expenditure shares and potential spending.
Logit uses unit shares and potential buyers. Supply the outside-share
distribution for the nine additional models.

## Compare conduct on the same market

How much does the predicted price change depend on who sets prices or
quantities? Draw once and solve all ten models. Firm 1 acquires both
products of firm 2 and assumes its payments. Firm 3 and the active
reference firm keep their products.

```r
fits <- financial::synthetic_market("all", "all", seed = 71,
  n_firms = 3, n_products = c(1, 2, 1), cost_rule = "uniform")
owner <- c("1" = "1", "2" = "1", "3" = "1", "4" = "3", "5" = "4")
deals <- lapply(fits, antitrust::simulate, ownerPost = owner)
t(vapply(deals, function(x) {
  r <- financial::financial_results(x)
  c(price_change_pct = 100 * (r$prices$post[1] / r$prices$pre[1] - 1),
    buyer_default_pct = 100 * r$uncertainty_delta$default_prob_post[["1"]])
}, numeric(2)))
```

The default holds costs, debt and demand primitives fixed across conduct
models within each demand system. To match the same inside shares and
reference margin instead, use `mode = "observed"`. To repeat the experiment
on matched draws, use `antitrust::simulate_markets(10, seed = 71,
generator = financial::synthetic_market, demand = "all", conduct = "all")`.
Inspect the batch diagnostics for rejected draws.

[Compare one merger across all ten debt models](vignettes/debt-model-comparison.Rmd)
to see how the choice of demand, conduct and financing affects prices,
purchases and default risk.

## Convert a fitted market

Which market facts should stay fixed when conduct changes? Use
`preserve = "baseline"` to compare merger predictions starting from
the same reported prices and expected units. The target equations imply
new costs. Use the default `preserve = "costs"` to hold production costs
fixed and let equilibrium prices and purchases change.

```r
f <- financial::synthetic_market("logit", "bertrand", seed = 71)
same_sales <- antitrust::respecify(f, demand = "ces", conduct = "cournot",
                                    gamma = 5, preserve = "baseline")
same_costs <- antitrust::respecify(f, demand = "ces", conduct = "cournot",
                                    gamma = 5, preserve = "costs")
sapply(list(source = f, baseline = same_sales, costs = same_costs), calcPrices)
```

Switching demand requires a target slope, `gamma` for CES or `alpha`
for Logit. The converter derives quality weights and market size. In
fixed-cost mode the demand systems match at a common vector of prices
before solving the new game. Baseline mode checks that target costs
are feasible and that expected quantities match. Use
`financial::model_transition(from, to, preserve = "baseline")` with two
financial debt specifications to inspect the inputs and market limits.

## Simulate a merger with debt

Three firms each sell one product at 10 per unit with a 50% margin and
owe 0.5 in debt payments. Firm 1 buys product B and assumes both payments.
Marginal costs stay fixed.

```r
library(financial)
fit <- antitrust::calibrate_model(financial::model_spec("debt"),
  prices = c(10, 10, 10), shares = c(.3, .3, .4),
  margins = c(.5, .5, .5),
  productID = c("A", "B", "C"), ownerPre = c("1", "2", "3"),
  debtPre = c(.5, .5, .5), mktSize = 1, density = "beta"
)
debt <- antitrust::simulate(fit, ownerPost = c(C = "3", A = "1", B = "1"))
antitrust::checkEquilibrium(debt)
out <- financial_results(debt)
p <- out$prices
data.frame(product = p$product, priceChangePct = round(100 * (p$post / p$pre - 1), 2))
u <- out$uncertainty_delta
data.frame(firm = u$firm, defaultChangePP = round(100 * u$delta_default_prob, 2))
```

The buyer now earns a margin when customers switch from A to B. It raises
both prices by **5.43%**. It can also use profits from both products to
service the combined debt. In this example its default probability falls
by **1.17 percentage points**, from about 77.8% to 76.6%. Firm 2’s
change is missing because it no longer owes a separate payment.

[Reproduce the price and default calculations](vignettes/debt-default-merger.Rmd)

## Entry followed by a merger

Use the same outside utility distribution as products enter and leave.
Here the new firm copies product 1's quality and cost, borrows 0.1 and
enters before the merger. The merger reduces the cost of product 2 by 5%.

```r
fit <- financial::synthetic_market("logit", "bertrand", seed = 71)
rival <- antitrust::entrant("X", coef(fit)$meanval[1], calcMC(fit)[1], debt = .1)
entry <- antitrust::counterfactual(entry = rival)
deal <- antitrust::add_step(entry, ownership = c("2" = "1"), costs = c("2" = -.05))
path <- antitrust::simulate(fit, deal)
calcPrices(path)
CV(path)
later <- antitrust::simulate(path, antitrust::counterfactual(exit = "X"))
calcPrices(later)
```

A surviving firm keeps the debt on its retired products. An entrant's
payment is counted once across markets. Use `help("debt-scenarios", package =
"financial")` for the complete matching rules and `help("debt-outcomes",
package = "financial")` for the welfare assumptions.

## Explore other scenarios

- **Atlantic City casinos.** How much does it matter whether debt payments
  change after the merger? Replacing fixed payments with observed payments
  adds 1.19 percentage points to the predicted slot price increase in the
  [reconstruction from rounded tables](https://oligopod.github.io/financial/reference/casinos.html).
  The [historical calibration](https://oligopod.github.io/financial/reference/casinoCalibration.html)
  uses different inputs.
- **Bank liquidity.** Compare independent banks, a merged bank with separate
  treasuries and a merged bank with shared reserves. The last two scenarios
  isolate the effect of pooling on loan rates, deposit rates and funding costs.

[Run the bank merger](vignettes/bank-liquidity-merger.Rmd)

## Check the results

Inspect the equilibrium checks before interpreting a price change. Name
ownership updates by product ID. For products sold in several markets,
identify both the product and the market. Count each debt payment once.

[Proofs and numerical checks](https://oligopod.github.io/ioverse/lean/Evidence.html#financial) · [Release notes](NEWS.md) · [Report a bug](https://github.com/oligopod/financial/issues/new?template=bug_report.yml)
