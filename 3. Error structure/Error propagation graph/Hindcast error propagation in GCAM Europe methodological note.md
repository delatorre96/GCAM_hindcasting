# Hindcast error propagation in GCAM-Europe: methodological note

Dec 1, 2026 · @Nacho

This note explains, step by step and with small numerical examples, the method implemented in `error_propagation.R`. It is meant to be read slowly: every step answers one simple question, and every formula is followed by an example with numbers that can be checked by hand. A glossary of symbols is at the end (section 11).

**Contents**

1. [The question](#1-the-question)
2. [The data and the error metric](#2-the-data-and-the-error-metric)
3. [How GCAM is represented: technologies and markets](#3-how-gcam-is-represented-technologies-and-markets)
4. [Step 1 – Is the error of a technology its own or its market's?](#4-step-1--is-the-error-of-a-technology-its-own-or-its-markets)
5. [Step 2 – Which consumer causes the error of a market?](#5-step-2--which-consumer-causes-the-error-of-a-market)
6. [Step 3 – Following the error through the whole model](#6-step-3--following-the-error-through-the-whole-model)
7. [Step 4 – Feedback loops](#7-step-4--feedback-loops)
8. [Reading the results](#8-reading-the-results)
9. [Numerical validation](#9-numerical-validation)
10. [Limitations](#10-limitations)
11. [Glossary of symbols](#11-glossary-of-symbols)
12. [References](#12-references)

---

## 1. The question

The 2021 hindcast gives an error for every technology output of GCAM-Europe. A large error in, say, gas production does not mean that the representation of gas production is wrong. In GCAM, **a technology does not decide how much it produces: it produces what it is asked for**. A gas producer supplies as much gas as power plants, industry and buildings demand, and the logit choice decides how that demand is shared among competing producers. If buildings demand too much heat, the error appears in gas production even if gas production itself is perfectly represented.

So, for every output, we want to separate:

- the part of the error that **originates** at that node (it would be there even if everything else were right), and
- the part that it **inherits** from other nodes through the market structure.

And, for the inherited part, we want to know **where it was born**.

The method does this with accounting identities that GCAM satisfies by construction. It does not estimate anything statistically: every decomposition adds up exactly to the observed error, with no residual. It also does not say *which parameter* causes the error; it says *where in the structure of the model* the error appears (see section 10).

The method has four steps, each answering one question:

| Step | Question | Information needed |
| --- | --- | --- |
| 1 | Is the error of this technology its own (allocation) or its market's (demand)? | Outputs of all suppliers of each market |
| 2 | If it is the market's, which consumer causes it? | Inputs bought by each consumer of each market |
| 3 | Following the chain through the whole model, where was each error born, and of what type? | Steps 1 and 2 for all markets at once |
| 4 | Where can the error go round in circles and be amplified? | The structure of the graph |

## 2. The data and the error metric

### 2.1 The two runs

Two runs of GCAM-Europe are compared in **2021**:

- `Reference`: base year 2021. It reproduces the calibrated 2021 data and plays the role of the observation. Its values are called **ref**.
- `BaseYear2015_policy_test_noEEAtradetax`: base year 2015, projecting 2021. Its values are called **chY**.

Quantities come from two queries: *outputs by tech* (how much each technology produces) and *inputs by tech* (how much of each input each technology buys).

### 2.2 The error: a log ratio

For any quantity X (the output of a technology, a flow between a market and a consumer, the total supply of a market):

$$
e(X) = \ln\frac{X^{chY}}{X^{ref}}
$$

- e > 0: the 2015-base run **overestimates**; e < 0: it underestimates.
- To read it as a percentage: 100 × (exp(e) − 1). For small values, e is close to the relative error. For example e = 0.10 means +10.5 %, and e = −0.10 means −9.5 %.

**Careful with the sign.** In the error table built in `2. Extraction` (`all_errors_output_by_tech*.csv`) the error is `value_ref − value_chY`, i.e. the opposite sign.

### 2.3 Why a logarithm

The key reason is that **the logarithm turns products into sums**. GCAM computes most quantities as products: a technology's output is the demand of its market times a chain of shares; a technology's input is its output times an input coefficient. With logs, the error of a product is exactly the sum of the errors of its factors:

$$
X = a \cdot b \cdot c \quad\Longrightarrow\quad e(X) = e(a) + e(b) + e(c)
$$

*Example.* A technology's output is 100 × 0.5 = 50 in ref and 110 × 0.6 = 66 in chY.
e(output) = ln(66/50) = 0.278; e(demand) = ln(110/100) = 0.095; e(share) = ln(0.6/0.5) = 0.182; and 0.095 + 0.182 = 0.278. The error splits into the two factors with nothing left over. With plain differences or percentages this does not happen: +10 % and +20 % give +32 %, not +30 %.

Other useful properties:

- **No units.** EJ, Mt and km³ can be compared. The unit-conversion scalar used in the error table cancels out in the ratio.
- **Symmetric.** Doubling (+0.69) and halving (−0.69) weigh the same.

When a quantity is zero in one of the runs (a technology that appears or disappears), the log is undefined. These cases are called the **extensive margin** and are handled separately (sections 6.5 and 10).

## 3. How GCAM is represented: technologies and markets

### 3.1 A graph with two kinds of node

In GCAM technologies are never connected directly. They are connected through **markets**: a technology sells its output to a market, and other technologies buy their inputs from that market. GCAM solves the equilibrium market by market. The method represents the model in the same way, as a graph with two kinds of node:

```text
                supplies                consumes
 technology  ───────────►  MARKET  ───────────►  technology
 (supplier)                 │                     (consumer)
                            │ unrecorded_final_demand
                            └───────────────────►  SINK
```

| Element | Identifier | Quantity attached |
| --- | --- | --- |
| Technology node | `region|sector|subsector|technology|output` (the 5 keys of outputs by tech) | Its output Q |
| Market node | `MKT|market_region|good` | Total supply S = sum of the outputs sold there |
| Sink node | `SINK|region|good` | Demand not recorded as a technology input |
| `supplies` edge | technology → market | The output sold |
| `consumes` edge | market → technology | The input bought, F (from inputs by tech) |
| `unrecorded_final_demand` edge | market → sink | Supply − recorded demand |

The graph is built by the Python scripts in `_build/` (see `_build/README.md`). Two details matter for the method:

- **Market region.** An input is not always bought in the consumer's region. Spain buys `regional electricity` in the `Iberian_Peninsula` grid; `traded …` goods are bought in `European_Single_Market`; European crops are sold to a common market based in `Austria`. This is read from the `<market-name>` and `<market>` elements of the GCAM-Europe input XMLs.
- **Sink.** *inputs by tech* only records consumption by technologies. Final food demand, policy markets and other demands that are not technologies are missing, so some markets would not balance. The difference between supply and recorded demand is added as an edge to a sink. After that, in **every** market and in both runs:

$$
S_M \;=\; \sum_{\text{suppliers } t} Q_t \;=\; \sum_{\text{consumers } c\ (\text{sink included})} F_c
$$

This equality is what makes steps 2 and 3 exact.

### 3.2 Which way does the error travel?

Quantities flow from suppliers to consumers (left to right in the diagram). **Error travels the other way**: a market passes the demand error of its consumers on to its suppliers. If buildings buy too much electricity, the electricity market is too large, and every power plant selling there inherits that error.

### 3.3 Primary and secondary outputs

A technology's output is **primary** when the output is the technology's own sector (gas production produces gas). Some technologies also produce co-products (**secondary** outputs, e.g. electricity from industrial cogeneration). Co-products are sold in their market and count in its supply, but their quantity is set by the technology's primary output, not by the demand of that market. That is why, in step 3, only primary outputs are unknowns of the system.

## 4. Step 1 – Is the error of a technology its own or its market's?

### 4.1 Intuition

A technology selling in market M produces a share of what M demands. Its error can come from two places:

- **the market asked for the wrong total** (too much or too little electricity was demanded in total): this is not the technology's fault, it is **inherited**;
- **the market gave the technology the wrong share** (gas got too much of the electricity market): this is decided locally by the logit, it is **local**.

### 4.2 Formula

The output of technology t is, by construction, the market total times a chain of nested shares:

$$
Q_t \;=\; S_M \cdot \underbrace{\frac{R}{S_M}}_{\text{region share}} \cdot \underbrace{\frac{U}{R}}_{\text{subsector share}} \cdot \underbrace{\frac{Q_t}{U}}_{\text{technology share}}
$$

- S_M: total supply of market M (all suppliers);
- R: supply of t's region and sector within M. It differs from S_M only in markets supplied by several regions, such as the regional electricity grids or the common agricultural market;
- U: supply of t's subsector.

This is an identity: the denominators cancel. Taking the log error, the product becomes an exact sum:

$$
e_t \;=\; \underbrace{e_{market}}_{\text{inherited}} \;+\; \underbrace{e_{region\_share} + e_{subsector\_share} + e_{tech\_share}}_{e_{local}}
$$

| Term | Meaning | What controls it in GCAM |
| --- | --- | --- |
| `e_market` = Δln S_M | Error of the market's total demand. The same for every supplier of the market. Its cause lies with the consumers (step 2). | Downstream demand |
| `e_region_share` | Error in the share of t's region in a multi-region market. 0 if only one region supplies the market. | Regional allocation in common markets |
| `e_subsector_share` | Error in the share of t's subsector within its sector | Sector logit: share-weights, logit exponent, relative costs |
| `e_tech_share` | Error in the share of t within its subsector | Subsector logit: share-weights, logit exponent, relative costs |

### 4.3 Worked example

An electricity market supplied by one region. The technology is gas combined cycle (CC), in the gas subsector.

| Quantity | ref | chY | Share ref | Share chY |
| --- | --- | --- | --- | --- |
| Market total S_M | 100 | 110 | | |
| Gas subsector U | 60 | 70 | 60/100 = 0.600 | 70/110 = 0.636 |
| Gas CC Q_t | 45 | 56 | 45/60 = 0.750 | 56/70 = 0.800 |

Errors:

- e_market = ln(110/100) = **0.0953**
- e_subsector_share = ln(0.636/0.600) = **0.0588**
- e_tech_share = ln(0.800/0.750) = **0.0645**
- e_region_share = 0 (one region)
- Total: ln(56/45) = **0.2187** = 0.0953 + 0.0588 + 0.0645 ✓

Reading: gas CC is overestimated by 24 %. 44 % of that error (0.0953 / 0.2187) is inherited: too much electricity was demanded in total. 56 % is local: gas gained share against other subsectors, and CC gained share against other gas technologies.

### 4.4 Two special cases

- **Single supplier.** If t is the only supplier of its market, all its shares are 1 in both runs, so e_local = 0 and its error is **100 % inherited**. Many transformation and distribution sectors are like this: their error is simply the error of their demand.
- **Multi-region market.** In the Iberian grid, Spain and Portugal both supply `MKT|Iberian_Peninsula|...`. If Spain's share of the grid is wrong, that appears in e_region_share.

### 4.5 In the script

`error_propagation.R`, section 3. The `supplies` edges are grouped by market (S), market + region + sector (R) and market + region + sector + subsector (U). The column `check = e_total − e_market − e_local` must be zero; the script stops if it is not. Results: `out_decomposition_by_node.csv`, and a European summary by sector in `out_decomposition_by_sector_EUR.csv`.

### 4.6 What step 1 does not tell

It tells us that part of the error is inherited, but not **who** made the market ask for the wrong total. That is step 2.

## 5. Step 2 – Which consumer causes the error of a market?

### 5.1 Intuition

The total of a market is what its consumers buy. If the electricity market is 10 % too large, someone is buying too much: buildings, industry, transport, the final-demand sink… Step 2 splits the market error e_market among the consumers.

### 5.2 Why this needs care

In step 1 the quantity was a **product** of factors, and the log of a product splits exactly. Here the quantity is a **sum**: S_M = Σ_c F_c. The log of a sum does not split into the logs of its terms.

The intuitive approach, weighting each consumer's error by its share of the market, does not add up. Example: a gas market goes from 100 to 105. Industry buys 40 → 50 (ln = +0.223) and buildings 60 → 55 (ln = −0.087). Weighting by reference shares:

> 0.4 × 0.223 + 0.6 × (−0.087) = 0.037

But the market error is ln(105/100) = 0.049. 24 % of the error is left unexplained.

### 5.3 The solution: the logarithmic mean (LMDI)

In **levels** the split is trivial, because the market is a sum:

$$
\hat S_M - S_M = \sum_c (\hat F_c - F_c) \qquad (\hat{\ } = \text{chY},\ \text{no hat} = \text{ref})
$$

In the example: 105 − 100 = (50 − 40) + (55 − 60), i.e. 5 = 10 − 5.

To move from levels to logs without losing anything, we use the **logarithmic mean**:

$$
L(a, b) = \frac{a - b}{\ln a - \ln b}, \qquad L(a, a) = a
$$

It always lies between a and b, and it satisfies **exactly** a − b = L(a, b) · ln(a/b). Dividing the equation in levels by L(Ŝ_M, S_M):

$$
\ln\frac{\hat S_M}{S_M} \;=\; \sum_c \underbrace{\frac{\hat F_c - F_c}{L(\hat S_M, S_M)}}_{contrib_c}
$$

Each consumer gets a share of the market error proportional to **how much its purchase changed**, and the contributions add up exactly to the market error. This is the LMDI method (Logarithmic Mean Divisia Index; Ang 2004, 2005), standard in energy decomposition analysis.

The same contribution can be written as a weight times the consumer's own error:

$$
contrib_c = \alpha_c \cdot \Delta\ln F_c, \qquad \alpha_c = \frac{L(\hat F_c, F_c)}{L(\hat S_M, S_M)}
$$

α_c is close to consumer c's share of the market, averaged between the two runs. This second form is the one used in step 3. It only works when the flow is positive in both runs; the first form works always.

### 5.4 Worked example

Gas market, 100 → 105. L(105, 100) = 5 / ln(1.05) = **102.48**.

| Consumer | F ref | F chY | Δln F | α | contrib = ΔF / 102.48 | Share of the error |
| --- | --- | --- | --- | --- | --- | --- |
| Industry | 40 | 50 | +0.2231 | 0.437 | +10 / 102.48 = **+0.0976** | 200 % |
| Buildings | 60 | 55 | −0.0870 | 0.561 | −5 / 102.48 = **−0.0488** | −100 % |
| **Market** | 100 | 105 | +0.0488 | | **+0.0488** = ln(1.05) ✓ | 100 % |

(α: L(50, 40) = 44.81 → 44.81 / 102.48 = 0.437; L(55, 60) = 57.46 → 0.561. Check: 0.437 × 0.2231 = 0.0976.)

Reading: gas demand is 5 % too high because industry buys 25 % too much, while buildings offset half of it. Shares above 100 % or below 0 % are normal when consumers offset each other.

### 5.5 Information needed

Step 2 needs the **demand side** of each market: what each consumer buys (*inputs by tech*), in which market it buys it (the XMLs), and the sink. This is why it cannot be done with *outputs by tech* alone and why the graph must be built first.

### 5.6 In the script

`error_propagation.R`, section 4. For every `consumes` and `unrecorded_final_demand` edge it computes `LS` = L(Ŝ_M, S_M), `contrib`, `alpha` and `dlnF`. Result: `out_market_demand_attribution.csv`, one row per market and consumer, with `contrib_share`.

### 5.7 What step 2 does not tell

It tells us that industry buys too much gas. But **why** does industry buy too much? Perhaps industry itself is asked for too much output (its error is in turn inherited), or perhaps it uses more gas per unit of output. To answer, we must chain steps 1 and 2 across the whole model. That is step 3.

## 6. Step 3 – Following the error through the whole model

### 6.1 Intuition

Think of a chain: final demand for building services → buildings buy electricity → power plants buy gas → gas producers. An error in gas production may come from any link of that chain. Steps 1 and 2 look at one link at a time. Step 3 links them all, loops included, and assigns every observed error to the nodes where it was **born**.

The tool is the same as in input–output economics (Leontief): a linear system where each node's error is what is born there plus what it receives from its consumers.

### 6.2 Three relations

**(i) Step 1, for a primary technology t selling in market M(t):**

$$
e_t = e_{local,t} + \Delta\ln S_{M(t)}
$$

**(ii) Step 2, for that market**, using the α form:

$$
\Delta\ln S_M = \sum_{k} \alpha_{M,k}\,\Delta\ln F_k \;+\; (\text{sink}) \;+\; (\text{other flows})
$$

**(iii) Each consumer k buys its input in proportion to its own output:** F_k = a_k · Q_k, where a_k is the **input coefficient** (input per unit of output, the inverse of an efficiency). In logs:

$$
\Delta\ln F_k = e_k + c_k, \qquad c_k = \Delta\ln a_k
$$

So a consumer can buy too much for two reasons: it produces too much (e_k) or it uses more input per unit (c_k).

### 6.3 Putting them together

Substituting (iii) into (ii), and (ii) into (i):

$$
e_t \;=\; \underbrace{e_{local,t} + o_{M(t)}}_{origin_t} \;+\; \sum_k \alpha_{M(t),k}\; e_k
$$

The error of t is what is **born** at t (origin_t) plus a weighted mix of the errors of the consumers of its market. The market term o_M collects what is born in the market itself:

$$
o_M = \underbrace{\sum_k \alpha_{M,k}\, c_k}_{o_{coef}} \;+\; \underbrace{contrib_{sink}}_{o_{final}} \;+\; \underbrace{\sum_{k\ \text{not endogenous}} contrib_k}_{o_{other}}
$$

So there are **four types of origin**:

| Origin | Symbol | What it means in GCAM |
| --- | --- | --- |
| Local allocation | `e_local` | Wrong logit shares: share-weights, logit exponents, relative costs and prices |
| Input coefficient | `o_coef` | A consumer uses more or less input per unit of output: efficiencies, technological change |
| Final demand | `o_final` | Error in demand that does not come from a technology: food, final services, policies. Its roots are GDP, population, elasticities, satiation |
| Other | `o_other` | Flows present in only one run, or consumers with no output in 2021 (the extensive margin) |

### 6.4 Matrix form

Writing the equation for all technologies at once, with B[t, k] = α_{M(t),k} (the weight of consumer k in the market that t sells to):

$$
\mathbf e = \mathbf{origin} + B\,\mathbf e \qquad\Longrightarrow\qquad \mathbf e = (I - B)^{-1}\,\mathbf{origin}
$$

What (I − B)⁻¹ means is easiest to see from its series expansion:

$$
(I - B)^{-1} = I + B + B^2 + B^3 + \dots
$$

- I: the error born at t stays at t;
- B: error born at a consumer reaches t directly (one step);
- B²: error reaches t through one intermediary (two steps);
- B³: through two intermediaries; and so on, loops included.

The element [(I − B)⁻¹]_{t,j} is a **multiplier**: how much of the error born at j ends up in t. The contribution of node j to the error of t is multiplier_{t,j} × origin_j, and summing over all j gives e_t exactly.

### 6.5 Worked example: a chain of three technologies

Buildings service H sells to final demand; it buys electricity from E; E buys gas from G. Each is the only supplier of its market, so e_local = 0 and every α = 1.

| Node | ref | chY | Error e | What is born in its market |
| --- | --- | --- | --- | --- |
| H: building service | 100 | 110 | ln(1.10) = **0.0953** | o_final = +0.0953: final demand is 10 % too high |
| E: electricity (H uses 0.50 → 0.52 per unit) | 0.50 × 100 = 50 | 0.52 × 110 = 57.2 | ln(1.144) = **0.1345** | o_coef = ln(0.52/0.50) = +0.0392: buildings are less efficient |
| G: gas (E uses 2.0 → 1.9 per unit) | 2.0 × 50 = 100 | 1.9 × 57.2 = 108.68 | ln(1.0868) = **0.0832** | o_coef = ln(1.9/2.0) = −0.0513: power plants are more efficient |

Note that the coefficient change of a consumer is booked in the market it buys from (and so in the origin of that market's suppliers): the buildings' extra electricity use appears in E's origin.

With B_EH = B_GE = 1 the system is:

- e_H = 0.0953
- e_E = 0.0392 + e_H = 0.1345 ✓
- e_G = −0.0513 + e_E = 0.0832 ✓

The gas error (+8.7 %) breaks down as:

| Origin | Contribution | Share of e_G |
| --- | --- | --- |
| Final demand for building services | +0.0953 | +115 % |
| Buildings use more electricity per unit | +0.0392 | +47 % |
| Power plants use less gas per unit | −0.0513 | −62 % |
| **Total** | **+0.0832** | 100 % |

Without step 3 we would see a +8.7 % error in gas and look for the problem in gas production. Step 3 shows that gas has **no error of its own**: it is the net result of three errors born downstream, two of which partly cancel.

### 6.6 How to use it: `error_origins(node)`

The function `error_origins(node_id)` in the script returns the nodes that contribute most to the error of a given node, with the multiplier and the contribution split by origin type (`contrib_local`, `contrib_coef`, `contrib_final`, `contrib_other`). It computes one row of (I − B)⁻¹ by solving a linear system, without inverting the full matrix. For example:

```r
error_origins("Spain|delivered gas|delivered gas|delivered gas|delivered gas")
```

### 6.7 Implementation details

- The unknowns are the **primary technologies with a defined error** (in the October 2026 run, 61,820 nodes). B is sparse (341,338 non-zero elements) and is handled with the `Matrix` package.
- A consumer is **endogenous** (enters B) if it is a primary technology with a defined error and its flow is positive in both runs. Otherwise its whole contribution goes to o_other.
- The market origin o_M is assigned to **every** supplier of M, because they all inherit it equally. When summarising a market, do not add the origins of several suppliers of the same market: the same term would be counted several times.
- Check: the residual e − (origin + B e) is printed by the script and must be close to zero.

Results: `out_error_origins_EUR.csv` (origin of each European technology, by type, with its loop) and `out_error_origins_by_sector_EUR.csv`.

## 7. Step 4 – Feedback loops

### 7.1 What a loop is

Sometimes the chain comes back on itself. Refineries use electricity, and some power plants use refined liquids. Error born in electricity travels to refining and comes back to electricity, then goes again to refining…

Formally, a loop is a **strongly connected component** (SCC): a set of nodes where any node can be reached from any other by following the edges. They are computed in `_build/build_graph.py` (sink edges excluded) and saved in `gcam_graph_feedback_loops.csv`. GCAM-Europe has 18 loops; one of them contains 7,450 nodes and is the energy–agriculture core (biofuels, ammonia and fertiliser, electricity, gas, refining, irrigation water).

### 7.2 Why they matter: amplification

Two nodes, electricity (EL) and refining (REF):

- 30 % of electricity demand comes from refining: B_EL,REF = 0.3;
- 20 % of liquids demand comes from power plants: B_REF,EL = 0.2;
- an error of 0.10 is born in electricity, nothing in refining.

The system is:

- e_EL = 0.10 + 0.3 · e_REF
- e_REF = 0.2 · e_EL

Solving: e_EL = 0.10 / (1 − 0.3 × 0.2) = 0.10 / 0.94 = **0.1064**, and e_REF = 0.0213.

The error born in electricity comes back to it **amplified by 6.4 %** after going through refining. The factor 1 / (1 − 0.06) is the sum of the series 1 + 0.06 + 0.06² + …, one term per round trip. With larger weights (0.6 and 0.5) the factor would be 1 / (1 − 0.3) = 1.43.

### 7.3 What step 4 adds

The amplification is already included in (I − B)⁻¹ in step 3: step 4 does not change any number. It **identifies where** loops are, so that one can check whether the nodes with the largest errors sit inside the big loop, where the error has more paths along which to be amplified. Each technology's `loop_id` is attached to `out_error_origins_EUR.csv`, and `loop_summary` lists the sectors in each loop.

### 7.4 Stability

(I − B)⁻¹ exists, and the series converges, when the error does not grow on every round trip of a loop (spectral radius of B below 1). In the data some rows of B add up to slightly more than 1 (up to 1.12), but the system solves and reproduces the observed errors, which indicates that the loops are damped.

## 8. Reading the results

| Indicator | Definition | How to read it |
| --- | --- | --- |
| `share_local` (step 1) | \|e_local\| / (\|e_local\| + \|e_market\|) | 0: the error is fully inherited from demand; 1: it is fully born in the allocation of the node |
| `born_here_ratio` (step 3, by sector) | mean \|origin\| / mean \|e\|, weighted by reference output within the sector | < 1: the sector receives more error than it generates; = 1: the error is born in the sector; > 1: it generates error that is partly offset within it |
| `origin_type` (step 3) | Origin component with the largest absolute value at each node | `local_share`, `input_coef`, `final_demand` or `other` |
| `contrib_share` (step 2) | contrib_c / Σ contrib | Share of a market's error explained by each consumer; can exceed 100 % or be negative |

Sector summaries average absolute errors weighted by reference output **within** each sector only, because units differ across sectors.

**First results (October 2026 run).** In the European `electricity` sector about four-fifths of the error is inherited from demand (born_here_ratio ≈ 0.21). In cement, chemicals, other industry and residential coal heating, the error is born in final demand (born_here_ratio = 1). In the gas and coal generation technologies that appear in the query, the error is almost entirely local.

## 9. Numerical validation

All decompositions are identities, so they must hold to machine precision. The checks obtained on the October 2026 data:

| Check | Result |
| --- | --- |
| Rows of the error table matched to a graph node | 15,769 / 15,769; log ratio identical (< 10⁻¹²) |
| Intermediate markets balancing supply and recorded demand before adding sinks | 90 % within 1 % (supports the market resolution in `_build/`) |
| Step 1: e_total − e_market − e_local | Maximum residual 1.8 × 10⁻¹⁵ |
| Step 3: e − (origin + B e) | Maximum 2.5 × 10⁻⁶; 99th percentile 10⁻¹³ |

The R script prints the system residual every time it is run.

## 10. Limitations

- **Accounting, not causality.** The decomposition says where the error passes through in the structure of the model, not which parameter causes it. That a node's error is 80 % inherited means it is explained arithmetically by its market's demand. Moving from "where" to "why" is the job of the sensitivity analysis. (For how step 1 is used to choose parameters to perturb, see *Prioritising parameters for perturbation from the hindcast error.md*.)
- **Quantities only, not prices.** The propagation captured is that of demand pull. In GCAM prices also transmit error: a more expensive input changes its consumers' shares. That effect stays inside e_local and cannot be separated without a price query.
- **European power plants.** They sit inside a `nesting-subsector` and the queries do not capture them. European generation appears only as a regional grid node, and its local error cannot be separated by technology.
- **Extensive margin.** Flows that exist in only one run have no log error. Their effect is counted in o_other but is not propagated through B.
- **Reference structure.** The graph uses the topology of the reference run; 616 technologies have output in only one of the two runs.
- **The root of final demand.** o_final says that the error is born in final demand, not what drives it. Whether the hindcast's GDP and population are the observed ones or those projected in 2015 changes the reading completely: with observed drivers, o_final points to elasticities and satiation; with projected drivers it also contains scenario error.
- **Sector-level graph.** In the `region|sector` graph used for visualisation, the flow of a market with several suppliers is split using reference shares, so the error on those edges reflects only the consumer's demand. The technology-level analysis does not have this limitation.

## 11. Glossary of symbols

| Symbol | Meaning |
| --- | --- |
| ref, chY | Values in the reference run (base 2021) and in the 2015-base run, for 2021 |
| X̂ (hat) | Value in the chY run; without hat, ref run |
| e(X), Δln X | ln(X^chY / X^ref), the log error |
| Q_t | Output of technology t |
| S_M | Total supply of market M (= total demand, sink included) |
| R, U | Supply of t's region\|sector and of t's subsector within M |
| F_c | Flow bought by consumer c from a market |
| e_market | Error of the market's total, inherited by its suppliers |
| e_local | e_region_share + e_subsector_share + e_tech_share: error born in the allocation |
| L(a, b) | Logarithmic mean (a − b) / (ln a − ln b) |
| contrib_c | Contribution of consumer c to its market's error |
| α_c | Weight of consumer c in its market (≈ its demand share) |
| a_k, c_k | Input coefficient of consumer k, and its log error |
| o_coef, o_final, o_other | Origins born in a market: coefficient change, final demand, extensive margin |
| origin_t | e_local,t + o_M(t): error born at t |
| B | Matrix of weights α linking each supplier with the consumers of its market |
| (I − B)⁻¹ | Multipliers: how much of the error born at j ends up in t |
| SCC | Strongly connected component (feedback loop) |

## 12. References

Cited from memory; bibliographic details should be verified before use in a publication.

- Ang, B. W. (2004). Decomposition analysis for policymaking in energy: which is the preferred method? *Energy Policy*, 32(9).
- Ang, B. W. (2005). The LMDI approach to decomposition analysis: a practical guide. *Energy Policy*, 33(7).
- Leontief, W. (1936). Quantitative input and output relations in the economic system of the United States. *Review of Economics and Statistics*, 18(3).
- Miller, R. E. and Blair, P. D. (2009). *Input-Output Analysis: Foundations and Extensions*, 2nd ed. Cambridge University Press.
- Tarjan, R. (1972). Depth-first search and linear graph algorithms. *SIAM Journal on Computing*, 1(2).
- GCAM documentation (JGCRI, gcam-doc): markets, nested logit and equilibrium.
