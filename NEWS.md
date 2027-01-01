# financial 0.2.0.9024

- Use `antitrust::transition_ok()` to verify the recorded changes to
  products, ownership, costs, demand, debt and financing in all ten debt games.

# financial 0.2.0.9023

- Restore a solved debt market with `antitrust::market_at()` and explore
  alternatives with `antitrust::branch_path()` in all ten debt games.
  Use `return_path = TRUE` to retain a single counterfactual as a path.

# financial 0.2.0.9022

- Check debt changes against every step's active product rows before
  solving. Named logical exit masks follow row labels even after sorting.
- Inspect operations with `antitrust::model_capabilities(fit)`. Bank fits
  accept a one-step ownership proposal for a merger of two banks.

# financial 0.2.0.9021

- Compare one merger across all ten debt models in the new
  `debt-model-comparison` vignette. It illustrates both conversion options
  and separates fixed debt from per-win auction financing.

# financial 0.2.0.9020

- Set incumbent fixed payments and per-win auction financing within a path
  with `debt_change()`. Fixed payments require unambiguous rows.

# financial 0.2.0.9019

- Convert among all ten debt games with `respecify()`. Keep production
  costs or match reported prices and expected units. Changing demand
  requires a target slope. Use `financial::model_transition()` to inspect
  what carries over and which inputs the target needs.

# financial 0.2.0.9018

- Use antitrust proposals for entry, exit, ownership, cost, quality and
  bargaining changes in all ten debt models. Resume multi-step paths.
- Read structural parameters with `coef()`, update a recorded calibration
  or respecify the baseline. Changes within demand preserve outside utility.
- Add unconditional quantities, revenues, operating surplus, price changes,
  elasticities, diversion, HHI and welfare measures. Price comparisons now
  use unconditional units for ordinary Logit Bertrand fits as well.
- Report an infinite CES auction expenditure change when a move to monopoly
  makes the mean diverge. See `help("debt-outcomes", package="financial")`.

# financial 0.2.0.9017

- Generate matched synthetic markets for all ten debt models. Choose fixed
  demand primitives or common observed shares and a reference margin.
  Batch simulations reject failed draws for all requested models together.
- Synthetic fits report expected quantities across all demand states.
  Use `parameters$referencePrices` to hold the outside option fixed at a
  common benchmark across separate specifications.

# financial 0.2.0.9016

- Extend debt specification, calibration, simulation and equilibrium checks
  to Logit and CES under Bertrand, Cournot, monopolistic competition,
  second-score auctions and bargaining. Existing Logit Bertrand calls are unchanged.
- Separate fixed firm obligations from per-win auction financing expenses.
  See `help("debt-games")` for timing, input units and market coverage.

# financial 0.2.0.9015

- Three or more markets: a market narrower than two grid cells, such as a
  nominally absent firm's small share, no longer loses probability mass when
  both ends of its support are placed. The lost mass gave coarse-grid moments
  errors of several percent, so the grid failed its error bound and the solve
  stopped. The grid now also stops when successive extrapolated values agree,
  and refines up to 2^17 cells.

# financial 0.2.0.9014

- Debt models with three or more markets use
  an FFT leave-one-out convolution with cell probabilities and a Richardson
  error estimate. For independent uniforms without a utility shift, the
  solver uses exact simplex moments when every intercept is at most one.
  Earlier cubature could stall or fail its error check.
- Two markets use fixed Gauss-Kronrod panels in the logit of the premerger
  outside share, split and graded at the solvency kinks. The rule is smooth in
  prices and covers shifted outside utility, which previously disabled the
  exact uniform path. Large shifts no longer nest adaptive integration.
- `control.cub` sets `relTol` and `absTol`, which were previously clamped to at
  most 1e-8 and 1e-10. Defaults are 1e-9 for one or two markets and 1e-7 for
  three or more. The full legacy default list is read as unset. Other
  cubature settings trigger a warning. Fits record the method and
  estimated error in `diagnostics$integration`.
- At trial prices without solvent states the price solver backtracks instead
  of discarding the run and printing errors. Nelder-Mead pre-search is off
  unless requested, and the stopping rule matches the maximum-norm check.
  Failed Newton polishing and default-risk diagnostics are now reported.
- Reference one- and two-market prices agree to 1e-7. Zero-profit markets
  are factored out, shifted cutoffs use log odds, and rare solvent states
  use exponential tilting. FFT pricing checks relative accuracy even when
  moments are below the absolute tolerance. Unresolved grids raise an
  integration error.

# financial 0.2.0.9013

- Debt calibration matches named market sizes to market IDs. Unnamed sizes,
  starting slopes and focal indices follow the model's sorted market order.
  Refit models that used named sizes in a different order to update their
  calibrated parameters and predicted prices.
- Debt calibration requires each product in every market exactly once, with
  consistent pre- and post-merger owners across markets.

# financial 0.2.0.9012

- Use `antitrust::specify_model(financial::model_spec("debt"), ...)` to
  solve premerger prices from supplied demand parameters, costs and payments.
- Add `casinoCalibration` and reproduce all nine corrected Figure 6 changes
  in the debt guide. A separate exercise fits the rounded `casinos` data.

# financial 0.2.0.9011

- Debt simulations now hold the distribution of outside utility fixed.
  The Beta or uniform distribution describes outside shares at fitted
  premerger prices. Previously the same share distribution was imposed
  after a price change. Postmerger prices and default risks can change.
  Refit saved models to refresh stored prices and diagnostics.
  Premerger calibration and bank models are unchanged.

# financial 0.2.0.9010

- Keep prices, shares, ownership, cost changes and market identifiers
  together in `summary(LogitDebt)`. Earlier market summaries could combine
  products from different markets. Count each debt payment once when
  calculating concentration and weight the Paasche index by postmerger
  quantities. The fitted equilibria are unchanged.

# financial 0.2.0.9009

- Use `pre` to select the state before a counterfactual (`TRUE`) or its
  outcome (`FALSE`). The argument name has changed. Defaults are unchanged.

# financial 0.2.0.9008

- `simulate()` on a `DebtFit` matches named `ownerPost` and `debtPost`
  vectors by unique product ID. Earlier versions ignored names. Unnamed
  vectors still use fitted row order. For repeated product IDs, pass an
  `updates` data frame keyed by `productID` and `marketID`. Incomplete,
  duplicate or unknown keys now raise errors.

# financial 0.2.0.9007

- Partial-margin debt fits respect changes of currency units. Sorting debt-model inputs now keeps product labels and solver starting prices aligned.

# financial 0.2.0.9006

- Calibrate two-market debt models with partial margins and a fixed outside-share law. The debt guide compares Atlantic City merger forecasts with Table 5.

# financial 0.2.0.9005

- Document the decision and official record for Eldorado/Caesars.

# financial 0.2.0.9004

- Add Atlantic City property inputs and published debt simulations in casinos.

# financial 0.2.0.9002

- Report the instrument in bank rate tables. `compare()` now separates loan
  and deposit rates even if the product labels change. Saved fits with the
  original four labels remain supported.

# financial 0.2.0.9001

- Add `compare()` for final predictions and within-model counterfactual changes.

# financial 0.2.0

- Add model discovery and shared construction through antitrust 1.0.1.
- Expose prices, default probabilities, bank tables and draw failures through financial_results().
- Check debt price conditions and stored bank rate residuals with checkEquilibrium().
- Reject incomplete ownership and payment vectors in merger simulations.

- Bank mergers now use the paper’s asset-scaled treasury objective, measured liquidity pressure and fixed-state participation response. Both scenarios reprice treasury risk. Fits consume gamma_kappa and return annual dollar savings.

# financial 0.1.0

- Document complete finite debt margins and runnable debt/bank examples, including optional total assets.
- Use the equilibrium solver's total-asset pooling weights when reporting the bank liquidity-penalty change; retain the existing rates and economic equations.

- Provide separate debt/limited-liability and bank liquidity merger families on the antitrust structural-fit interface.
- Add independent public bank FOC checks for overlapping ownership footprints and pooled liquidity.
- Retain documented legacy numerical limitations; release validation distinguishes converged economics from nonconverged historical solver outputs.

* Repair debt integration support, focal-market handling and extreme Beta
  normalization; correct the calibration Beta mean and proportional-margin
  cost initialization. Reject zero-survival conditioning and unverified roots
  with structured errors; replace invalid legacy parity targets with independent
  economic and integration checks.
