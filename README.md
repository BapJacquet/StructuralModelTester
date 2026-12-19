# Structural Model Tester

Visual path / SEM workbench for R: draw the model, set expected effects as priors, simulate or fit real data (classical, Model comparison / AIC/BIC, or Bayesian), and plan sample size — in one Shiny app.

<p align="center">
  <img src="man/figures/readme-app-overview.png" alt="Structural Model Tester app overview" width="900"/>
</p>

## What it does

- **Canvas model editor** — observed / latent / interaction (×) nodes; drag links that are *fixed*, *confirmatory*, *null* (predicted absence), *exploratory*, or *measurement*
- **Three inference frameworks** — classical **p-values** (optional exploratory / null marking + confirmatory multiplicity correction); **Model comparison (AIC/BIC)** with optional full model averaging and **Σw** link rejection; **Bayesian (brms)** with HDI, pd, ROPE, log BF₁₀, and MCMC / PPC diagnostics
- **Simulation from expected `b`** — unstandardized slopes (also used as normal priors under Bayesian); treatment contrasts for factors; Inter / Intra allocation with probability or exact level counts
- **Conditional / marginal & mediation plots** — inspect a link with prior band and fit overlay; path tables include via / total effects when mediators are present
- **Pedagogical field help** — clickable `?` modals on controls (priors, ROPE, BF₁₀, MCMC, …)
- **Confirmatory power analysis** — Monte Carlo power and false-detection curves (effects set to 0), with a recommended **N\*** (total participants to recruit for the whole study, not per between-group)

Works anywhere R runs (Linux, Windows, macOS). If no system browser is configured, `run_app()` still starts and prints the URL.

## Screenshots

### Path diagram with interactions

<p align="center">
  <img src="man/figures/readme-app-canvas.jpg" alt="Canvas with Age, Gender:Method → Score" width="520"/>
</p>

Build confirmatory mains and `Gender:Method` interactions on the canvas; dashed / solid styling reflects search, p-value, or Bayesian decisions after **Run** or **Simulate**.

### Conditional effects

<p align="center">
  <img src="man/figures/readme-interaction-effect.png" alt="Conditional interaction effect plot" width="700"/>
</p>

Selecting a link opens the **Conditional / marginal effect** panel. Interaction plots show simple slopes by moderator level, a dashed *mains-only* ghost line, and a correction arrow in the active group’s colour.

<p align="center">
  <img src="man/figures/readme-age-effect.png" alt="Continuous Age → Score effect with expected b" width="700"/>
</p>

Expected effects can be entered as raw **`b`** or standardized **β** (stored as entered; the other scale is inferred). Simulate / power / Bayes always use raw `b`.

### Power and false detections

<p align="center">
  <img src="man/figures/readme-power.png" alt="Power curve for confirmatory detection" width="700"/>
</p>

<p align="center">
  <img src="man/figures/readme-fdr.png" alt="Null false-detection rates by sample size" width="700"/>
</p>

**Run power…** estimates detection power under your expected effects and, with confirmatory effects set to 0, the rate of detecting *k* spurious links. In **Model comparison** mode, power applies the Min Σw floor only when **Reject links with Σw below threshold** is on (default); then N\* can target both power ≥ 80% and P(0 false detections) ≥ 95%. Under p-values, N\* uses power ≥ 80% only. **N / N\*** is always the total number of participants to recruit for the whole study (not the n per between-subjects level; with Intra factors, rows = N × within-subject cells).

## Install

```r
install.packages(c(
  "shiny", "htmltools", "ggplot2", "lavaan", "readr", "readxl",
  "jsonlite", "DT", "lme4", "lmerTest", "emmeans", "glmmTMB", "ordinal"
))
# Optional Bayesian backend:
# install.packages(c("brms", "cmdstanr"))  # or rstan
# from GitHub:
remotes::install_github("BapJacquet/StructuralModelTester")
```

From a local clone:

```r
# remotes::install_local(".", force = TRUE)
```

**Requirements:** R ≥ 4.1 and a modern browser.

## Run

```r
library(StructuralModelTester)
run_app()

# Seed the Data tab (skips the examples modal):
# run_app(my_data)

# Echo [smt-debug] lines to the console while developing:
# run_app(debug = TRUE)
```

During development from the source tree:

```r
# pkgload::load_all()  # or remotes::install_local(".", force = TRUE)
run_app()
```

Stop the app from the R console with **Esc** (RStudio / Positron) or **Ctrl+C** (terminal). If a browser does not open, paste the printed `http://…` URL manually (or set `options(browser = "firefox")` / the `BROWSER` env var).

## Quick start

1. On launch, a welcome modal offers built-in examples (**Path model**, **Causal chain**, **Interaction**, **Repeated measures**, **Latent measurement**, **Ordered quadratic**, **Beta + floor pile interaction**) or **Start blank**. Nothing is loaded until you choose. Reopen anytime via **Examples** in the top bar — or **Open data** (CSV / TSV / Excel / RDS). For SoSci Survey exports, set **Skip rows after header** to `1` on the Data tab to drop the description row.
2. In **Variables**, click **＋** to place observed nodes (or **Add node** / **Add latent** / **Interaction**).
3. On **Model**, drag between ports. Choose link role: Fixed / Confirmatory / Null (predicted absence) / Exploratory / Measurement. Pick a **Framework** (p-values, Model comparison (AIC/BIC), or Bayesian).
4. Open **Expected effects…** on a structural link (or from **Run power…**) to set means and uncertainty as raw `b` or standardized β. Null links lock Expected means at 0 and are omitted from that modal.
5. **Run** on loaded data, or **Simulate** from the generative settings, then inspect the canvas, equations, path-coefficient table, and link plots (plus MCMC/PPC under Bayesian).
6. Optionally **Run power…** for confirmatory N\* (total participants to recruit). Use **Prepare** to wrangle columns before mapping, and pin Results blocks into **Report** when you want an exportable write-up.

**Save project** / **Open project** stores the graph (nodes, links, priors, sim knobs) as JSON — not the Analysis-panel Framework / α / MCMC settings, and not the data table (open CSV/Excel/RDS separately).

Built-in example graphs and CSVs live under [`inst/sample_data/`](inst/sample_data/).

## Project file format

Projects are UTF-8 JSON (`version: 1`). They describe the **model graph and simulation knobs only** — not the data table (open CSV/Excel/RDS separately and re-map columns if needed).

Top-level keys:

| Key | Type | Role |
|-----|------|------|
| `version` | integer | Schema version (`1`) |
| `nodes` | array of objects | Variables / latents / × operators (interaction ids are `A:B`) |
| `edges` | array of objects | Structural, measurement, and × wiring links |
| `next_node` | integer | Counter for new node ids |
| `next_edge` | integer | Counter for new edge ids |
| `prepare` | object (optional) | Saved data-prepare recipe when present |

### Nodes

Each node is one canvas object. Important fields:

| Field | Notes |
|-------|--------|
| `id`, `label` | Stable id (referenced by edges); display label |
| `node_kind` | `observed`, `latent`, or `interaction` |
| `observed_column` | Mapped data column, or null / omitted if unmapped |
| `shape` | `box`, `ellipse`, or `operator` (×) |
| `x`, `y` | Canvas position |
| `cat_mode` | `split` or `omnibus` (categorical factors) |
| `factor_a`, `factor_b` | For interactions: ids of the two wired factors |
| `factor_base`, `factor_levels`, `factor_ordered` | Reference coding; `factor_levels` is newline-separated |
| `sim_var_kind` | Declared type for unmapped sim: `continuous`, `categorical`, `binary` |
| `sim_mean`, `sim_sd`, `sim_min`, `sim_max` | Exogenous continuous generative settings |
| `sim_intercept`, `sim_outcome_sd` | Intercept; continuous DV outcome SD (Gaussian: backsolve noise; beta: maps to precision φ; also β fallback) |
| `sim_design_mode` | `inter` / `intra` for factors |
| `sim_alloc_mode` | `probability` / `exact` |
| `sim_level_props`, `sim_level_counts` | Encoded level allocation strings |
| `repeated_measures`, `cluster_column`, `rm_slopes` | Clustered / RM DV options (`rm_slopes`: random slopes) |
| `dv_transform`, `dv_transform_min`, `dv_transform_max` | Outcome transform id (`none`, …) and optional bounds |
| `outcome_family` | `auto` / `gaussian` / `beta` / `binomial` / `ordinal` |
| `r_squared`, `r_squared_kind` | Fit diagnostics (often null in a saved project) |

### Edges

| Field | Notes |
|-------|--------|
| `id`, `from`, `to` | Edge id; node ids |
| `type` | `fixed`, `confirmatory`, `null`, `exploratory`, `measurement`, or `definitional` (× input wire) |
| `level` | Non-base category on a split factor (structural or definitional) |
| `to_port` | On × nodes: `a` or `b` |
| `to_level` | Response category when targeting a split categorical DV |
| `rel_kind` | Continuous expansion: usually `linear` |
| `prior_family`, `prior_scale`, `prior_mean`, `prior_sd` | Expected effect (`raw` or `std`); Simulate / Power / Bayes use raw `b`. Null links force means to 0 |
| `prior_mean2`/`prior_sd2`, `prior_mean3`/`prior_sd3` | Quadratic / cubic Expected terms when `rel_kind` is poly |
| `status`, `estimate`, `se`, `pvalue`, `estimate_std`, `label` | Fit/display fields (often pending / null when saved) |

Load/save in R with `model_from_json()` / `model_to_json()` (see also the sample JSON above).

## Live commands (while the app is running)

With `run_app()` open, a second R process can drive the same session via `smt_cmd()` (file inbox under `.smt/`, polled by Shiny):

```r
smt_cmd("ping")
smt_cmd("add_node", label = "X", kind = "observed")
smt_cmd("add_edge", from = "X", to = "Y", type = "confirmatory")
smt_cmd("set_edge_prior", from = "X", to = "Y", mean = 0.5, sd = 0.2)
smt_cmd("set_sim_var_kind", id = "Y", kind = "binary")
smt_cmd("simulate", n = 200, seed = 1)
smt_cmd_actions()  # list supported actions
```

**Agents:** use the full protocol, action table, and failure modes in [docs/agent-live-commands.md](docs/agent-live-commands.md) (also summarized in [AGENTS.md](AGENTS.md)).

## Analysis modes (short)

| Mode | What “detection” means | Typical extras |
|------|------------------------|----------------|
| **p-values** | Confirmatory links with *p* below α (optional Bonferroni / Holm / BH) | Mark unsupported exploratory / null links; confirmatory mute when *p* > α |
| **Model comparison (AIC/BIC)** | Link in the best IC model; optional **Σw** floor when the reject checkbox is on | Full model averaging; IC “null” = no free exploratory paths (not the Null *link* type) |
| **Bayesian (brms)** | Decision from HDI / ROPE / pd (and log BF₁₀ on estimates) | Joint residual correlations or independent equations; MCMC + PPC panels |

Final-model **bootstrap** or **plausible values** can be requested after the model is chosen (uncertainty conditional on that selection).

## License

MIT
