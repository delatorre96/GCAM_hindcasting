# Error propagation graph: where the hindcast error is born and where it is inherited

This folder traces the 2021 hindcast error of GCAM-Europe through the structure of the model. For every technology output it answers two questions:

1. How much of its error **originates** at that node, and how much is **inherited** from other parts of the model?
2. For the inherited part, **where was it born**?

To do this, GCAM-Europe is represented as a graph of technologies and markets, and the observed error is decomposed exactly along that graph.

- [1. The idea, step by step](#1-the-idea-step-by-step)
- [2. What is done in this folder](#2-what-is-done-in-this-folder)
- [3. What information enters each part, and why](#3-what-information-enters-each-part-and-why)
- [4. How to run it](#4-how-to-run-it)
- [5. Outputs](#5-outputs)
- [6. Further reading](#6-further-reading)
- [7. Main limitations](#7-main-limitations)

---

## 1. The idea, step by step

### 1.1 The hindcast error

Two runs of GCAM-Europe are compared for the year **2021**:

- `Reference` (base year 2021) reproduces the calibrated 2021 data. It plays the role of the observation: **ref**.
- `BaseYear2015_policy_test_noEEAtradetax` (base year 2015) projects 2021 from 2015: **chY**.

The error of any quantity X is measured as a log ratio:

$$
e(X) = \ln\frac{X^{chY}}{X^{ref}}
$$

e > 0 means the 2015-base run overestimates. For small values it is close to the relative error (e = 0.10 ≈ +10.5 %). A log is used because GCAM builds quantities as products (demand × share × share…), and the log of a product is the sum of the logs. This lets the error be split into pieces that add up exactly.

### 1.2 Technologies produce what they are asked for

In GCAM a technology does not decide how much to produce. It sells to a **market**, the market has a total demand, and the logit choice decides how that total is shared among competing technologies. Technologies are never connected directly: they are connected through markets.

```text
                supplies                consumes
 technology  ───────────►  MARKET  ───────────►  technology
 (supplier)                                       (consumer)
```

Because of this, a technology can show a large error **without being wrong itself**. Imagine that buildings demand 10 % too much electricity. The electricity market is then 10 % too large, every power plant sells 10 % too much, power plants buy too much gas, and gas producers produce too much. The error shows up in gas production, but it was born in building demand.

So quantities flow from suppliers to consumers, and **error flows the other way**: from consumers back to their suppliers.

### 1.3 Two kinds of error at every node

For any technology, its error can be split into:

- **inherited error**: the market it sells to asked for the wrong total;
- **local error**: given that total, the technology got the wrong share (the logit allocation was wrong).

*Example.* The electricity market grows from 100 to 110 instead of staying at 100 (+10 %). Gas power plants go from 45 to 56 (+24 %). Of the gas error (ln(56/45) = 0.219):

- 0.095 (44 %) is inherited: total electricity demand was too high;
- 0.123 (56 %) is local: gas, and within gas the combined-cycle plants, got too large a share.

### 1.4 Following the inherited error back to its origin

The inherited part is then followed back through the market:

- **Who in the market asked for too much?** If gas demand is 5 % too high, perhaps industry buys 25 % too much and buildings buy 8 % too little. The market error is split exactly among its consumers.
- **Why did that consumer ask for too much?** Either it produces too much itself (its error is in turn inherited or local), or it uses more input per unit of output (a change in efficiency), or it is final demand (food, services, policies) that does not depend on any other technology.

Doing this for every market at once gives a linear system, the same as Leontief's input–output model in economics. Its solution says, for every observed error, **which nodes it was born in and of what type**: local allocation, input coefficient, final demand or other.

*Example.* A chain buildings → electricity → gas. Gas production shows +8.7 %. Following it back:

| Where the error was born | Contribution to the gas error |
| --- | --- |
| Final demand for building services is 10 % too high | +115 % |
| Buildings use 4 % more electricity per unit | +47 % |
| Power plants use 5 % less gas per unit | −62 % |

Gas production has no error of its own: its +8.7 % is the net result of three errors born downstream.

### 1.5 Loops

Some chains close on themselves: refineries use electricity and some power plants use refined liquids. Inside such a loop the error goes round and is amplified. The method identifies these loops (GCAM-Europe has 18, one of them with about 7,450 nodes: the energy–agriculture core). The linear system already includes the amplification.

The full explanation, with every formula and more worked examples, is in the methodological note (sections 4–7).

## 2. What is done in this folder

The work has two stages, in two languages:

```text
  GCAM results (.dat)          GCAM-Europe input XMLs
  outputs by tech              <market-name>, <market>
  inputs by tech                       │
          │                            │
          └──────────┬─────────────────┘
                     ▼
     STAGE 1 – build the graph (Python, _build/)
       extract_dat.py → extract_markets.py → build_graph.py
                     │
                     ▼
       gcam_graph_nodes.csv          gcam_graph_edges.csv
       gcam_graph_sector_edges.csv   gcam_graph_feedback_loops.csv
                     │
                     ▼
     STAGE 2 – decompose and propagate the error (R, error_propagation.R)
       step 1: inherited vs local error of each technology
       step 2: attribution of each market's error to its consumers
       step 3: propagation system → where each error was born
       step 4: feedback loops
                     │
                     ▼
              out_*.csv results
```

**Stage 1 – building the graph.** The Python scripts in `_build/` read the rgcam project and the GCAM-Europe input XMLs, work out in which market every good is sold and bought, and write the graph as CSV tables: nodes (technologies, markets, sinks), edges (who sells to and buys from each market, with the flows in both runs) and loops. It is done once, and repeated only if the queries, scenarios or model version change.

**Stage 2 – the analysis.** `error_propagation.R` reads those tables and applies the four steps of section 1. It works entirely on the graph; it does not read GCAM files.

The two stages are separated because they are very different jobs: stage 1 parses large XML files and resolves GCAM-Europe's market structure, while stage 2 is algebra on a fixed graph that can be re-run and explored interactively (e.g. `error_origins(node)` for a given node).

## 3. What information enters each part, and why

| Information | Source | Used in | Why it is needed |
| --- | --- | --- | --- |
| **outputs by tech**, 2021, both runs | `2. Extraction/BaseYear2015_outputsByTech.dat` | Stage 1 → technology nodes and `supplies` edges | How much each technology produces. Its five keys (`region|sector|subsector|technology|output`) identify every node and match the hindcast error table. Needed for step 1. |
| **inputs by tech**, 2021, both runs | Same `.dat` (the query file in `2. Extraction` extracts both) | Stage 1 → `consumes` edges | How much of each input each technology buys: the demand side of every market. Needed for steps 2–4. |
| `<market-name>` and `<market>` | GCAM-Europe input XMLs, in the load order of `configuration_eur_ref.xml` | Stage 1 → which market each edge goes to | In GCAM-Europe many goods are not traded in the consumer's region (regional electricity grids, `European_Single_Market`, common agricultural market in `Austria`). Without this, the markets would not add up and steps 2–3 would be wrong. |
| Supply − recorded demand of each market | Computed in stage 1 | Stage 1 → sink edges | *inputs by tech* only records consumption by technologies; final food demand and policy markets are missing. The sink closes every market so that supply = demand exactly, which makes the decompositions exact. |
| Hindcast error table | `2. Extraction/Data/all_errors_output_by_tech*.csv` | Stage 2, check only | Used to confirm that every row of the error table matches a graph node. The errors themselves are recomputed from the graph's quantities. |

What each step of the analysis needs:

| Step | Needs |
| --- | --- |
| 1. Inherited vs local | outputs by tech grouped by market |
| 2. Market attribution | + inputs by tech, market regions, sinks |
| 3. Propagation system | steps 1 and 2 for all markets |
| 4. Loops | the graph structure (computed in stage 1) |

Step 1 alone can be done with *outputs by tech* only, grouping by `region|sector` instead of by market. That shortcut is enough to choose which logit, satiation and elasticity parameters to perturb, and is described in *Prioritising parameters for perturbation from the hindcast error.md*. Steps 2–4 always need the graph.

## 4. How to run it

**Requirements:** Python 3 with `pandas`, `numpy`, `networkx`; R with the packages in the project's `renv.lock` (`dplyr`, `readr`, `tidyr`, `igraph`, `Matrix`); a GCAM-Europe installation with its gcamdata XMLs generated (it is only read, not run).

**1. Extract the queries** (if not done yet). `2. Extraction/1. createPrj.R` creates `BaseYear2015_outputsByTech.dat` with *outputs by tech* and *inputs by tech*.

**2. Build the graph.** From `_build/`:

```bash
python extract_dat.py "../../../2. Extraction/BaseYear2015_outputsByTech.dat" pkl
python extract_markets.py "<gcam-europe>/exe/configuration_eur_ref.xml" build
python build_graph.py pkl build ..
```

This writes the `gcam_graph_*.csv` files into this folder. Details in [`_build/README.md`](_build/README.md).

**3. Run the analysis.** Open `error_propagation.R` and set, at the top:

- `base_dir`: this folder (where the `gcam_graph_*.csv` files are);
- `err_file`: the error table produced in `2. Extraction/Data/`.

Then run the script. It prints the share of error rows matched to the graph and the residual of the propagation system (both should be ≈ 1 and ≈ 0), and writes the `out_*.csv` files.

The graph CSVs and the results are not versioned (`*.csv` is in `.gitignore`), so stages 1 and 2 must be run on each machine.

## 5. Outputs

From stage 1 (graph):

| File | Content |
| --- | --- |
| `gcam_graph_nodes.csv` | Technologies, markets, sinks and exogenous inputs, with quantities in both runs |
| `gcam_graph_edges.csv` | `supplies`, `consumes` and `unrecorded_final_demand` edges with flows in both runs and how each market was resolved |
| `gcam_graph_sector_edges.csv` | Simplified `region|sector` graph, for visualisation |
| `gcam_graph_feedback_loops.csv` | Loops (strongly connected components) |

From stage 2 (`error_propagation.R`):

| File | Step | Content |
| --- | --- | --- |
| `out_decomposition_by_node.csv` | 1 | e_total, e_market and the three share errors for every technology |
| `out_decomposition_by_sector_EUR.csv` | 1 | The same, summarised by sector for Europe |
| `out_market_demand_attribution.csv` | 2 | Contribution of each consumer to each market's error |
| `out_error_origins_EUR.csv` | 3–4 | Origin of each European technology's error, by type, with its loop |
| `out_error_origins_by_sector_EUR.csv` | 3 | Origins summarised by sector (`born_here_ratio`, dominant origin type) |

## 6. Further reading

This README gives the overall picture. Each of the following documents goes deeper into one part:

- **[Hindcast error propagation in GCAM Europe methodological note](Hindcast%20error%20propagation%20in%20GCAM%20Europe%20methodological%20note.md)**: the method behind `error_propagation.R`, explained slowly. Covers why a log ratio is used, how the graph represents GCAM, the formula and a worked example for each of the four steps, how to read the indicators (`share_local`, `born_here_ratio`, `origin_type`), the numerical validation and a glossary of symbols. Read it to understand or check the results.
- **[Prioritising parameters for perturbation from the hindcast error](Prioritising%20parameters%20for%20perturbation%20from%20the%20hindcast%20error.md)**: how step 1 is used, with *outputs by tech* only, to rank logit exponents, satiation levels and demand elasticities by the error they can actually change, and so decide which parameters to explore most in the sensitivity analysis. This is the link between this folder and the sensitivity phase.
- **[`_build/README.md`](_build/README.md)**: what each Python script does, which GCAM files it reads, how market regions are resolved, the columns of every output table and the settings that are hard-coded. Read it before regenerating the graph or using it with another model version.

## 7. Main limitations

- **It is accounting, not causality.** It says where the error appears in the structure of the model, not which parameter causes it. That is the job of the sensitivity analysis.
- **European power plants are missing.** They are inside a `nesting-subsector`, which the queries do not reach. European generation is only visible through the regional grids.
- **Quantities only.** Without a price query, errors transmitted through prices stay inside the local (allocation) term.
- **Appearing or disappearing technologies** (zero in one run) have no log error. They are counted separately and not propagated.

Details and the rest of the limitations: methodological note, section 10.
