# Hindcast error propagation in GCAM-Europe: methodological note

Oct 27, 2026 · @Nacho

## 1. Objective and overview

The method answers one question: in the GCAM-Europe hindcast for 2021, what part of the error in each output **originates** at that node and what part **is inherited** from other nodes through the market structure? It does not look for causes in a statistical sense: it decomposes the observed error **exactly** (with no residual) according to the accounting identities that GCAM satisfies by construction.

Two runs of the same model are compared for the year 2021: `Reference` (base year 2021, which reproduces the calibrated data, value `ref`) and `BaseYear2015_policy_test_noEEAtradetax` (base year 2015, which projects 2021, value `chY`). Quantities come from the *outputs by tech* and *inputs by tech* queries.

The script `error_propagation.R` chains four steps:

1. **Exact decomposition of each technology's error** (supply side): separates the error inherited from the demand of the market it sells to from the local allocation error (logit shares).
2. **Attribution of each market's demand error** to its consumers, using the LMDI method.
3. **Leontief-type propagation system**: combines the two previous steps into a linear system that separates where the error originates (origin) from how it is transmitted through the graph, loops included.
4. **Feedback loops**: identifies the strongly connected components, where error circulates and is amplified.

Each step is an algebraic identity that can be checked numerically; section 8 reports the residuals obtained.

## 2. Error convention: the log ratio

For any quantity X (output of a technology, flow along an edge, supply of a market) the error is:

```latex
$$
e(X) = \ln\frac{X^{chY}}{X^{ref}} = \Delta \ln X
$$
```

An e > 0 means that the 2015-base run overestimates relative to the reference. To read it as a percentage: 100 × (exp(e) − 1). For small errors, e ≈ relative error (e = 0.10 is equivalent to +10.5 %).

The logarithm is used, rather than the difference `value_ref − value_chY` from the error database, for four reasons:

- **It turns products into sums.** GCAM computes quantities as products (demand × share × share …; output × coefficient). With logarithms, the error of a product is the exact sum of the errors of its factors. This property underpins steps 1 and 3.
- **It does not depend on units or scale.** It allows EJ, Mt and km³ to be compared, and the normalization factor of your error database cancels out: the graph's log ratio matches that of `all_errors_output_by_tech.csv` to within less than 10⁻¹².
- **It is symmetric.** Doubling (+0.69) and halving (−0.69) weigh the same, which is not the case with relative error.
- **It is additive along a chain.** A node's error can be split among the links that make it up with no cross terms.

When one of the two quantities is zero (a technology that appears or disappears), the logarithm is undefined. These cases are treated separately as the "extensive margin" (sections 5 and 6).

Watch the sign: in `all_errors_output_by_tech.csv` the error is `value_ref − value_chY`, i.e. the opposite.

## 3. The technology–market graph

The graph reproduces how GCAM solves the equilibrium: technologies are not connected directly to each other, but through **markets**. It is a bipartite graph with two types of node and three types of edge.

| Element | Identifier | Associated quantity |
| --- | --- | --- |
| Technology node | `region\|sector\|subsector\|technology\|output` (the 5 keys of *outputs by tech*) | Output Q\_t |
| Market node | `MKT\|market_region\|good` | Supply S\_M = sum of the outputs sold in it |
| Sink node | `SINK\|region\|good` | Unrecorded final demand |
| `supplies` edge | technology → market | Output sold |
| `consumes` edge | market → technology | Input purchased F (from *inputs by tech*) |
| `unrecorded_final_demand` edge | market → sink | Supply − recorded demand |

&#91;embedded content: technology–market chain · where the error originates and where it travels\]

Quantities flow from left to right, but error is inherited from right to left: each market passes on to its suppliers the demand error of its consumers. This is the same chain as in the example in section 6.

**Market region.** An input is not always purchased in the consumer's region. GCAM-Europe has nested markets: countries buy `regional electricity` from their grid (for example `Iberian_Peninsula`), `traded …` goods are bought in `European_Single_Market`, and European crops are sold to a common market based in `Austria`. The region is taken from the XML files loaded by `configuration_eur_ref.xml`: the `<market-name>` of each input (demand side) and the `<market>` of each agricultural sector or resource (supply side). When the XML does not specify it, the consumer's region is used.

**Unrecorded final demand.** *Inputs by tech* only records consumption by technologies. Final food demand (`FoodDemand_*`), policy markets and other demands are not technologies, so some markets do not balance. The difference between supply and recorded demand is added as an edge to a sink. Thus, in every market:

```latex
$$
S_M = \sum_{t \in \text{prov}(M)} Q_t = \sum_{c \in \text{cons}(M)} F_c
$$
```

where the sum over consumers includes the sink. This equality is what makes steps 2 and 3 exact.

**Graph validation.** Before adding the sinks, 90 % of intermediate markets already balanced with less than a 1 % difference, which confirms that market resolution is correct. All 15,769 rows of your error database are matched to a technology node.

**Primary technology.** A technology has a primary output when the output matches its sector. Co-products (for example, electricity from industrial cogeneration) enter the supply of the market they sell to, but their quantity is set by the technology's primary output, not by that market's demand. That is why the unknowns in step 3 are only the primary technologies.

## 4. Step 1: exact decomposition of each technology's error

A technology's error is split exactly into the error in its market's total demand (inherited) and the error in the share that technology takes of the market (local).

**Motivation.** In GCAM a technology does not decide how much it produces: the market it sells to sets a total demand, and the nested logit function allocates it among regions (in common markets), subsectors and technologies. The output of a technology t selling in market M is, by construction, the product of total supply and nested shares:

```latex
$$
Q_t = S_M \cdot \underbrace{\frac{R_{r}}{S_M}}_{s_{reg}} \cdot \underbrace{\frac{U_{u}}{R_{r}}}_{s_{sub}} \cdot \underbrace{\frac{Q_t}{U_{u}}}_{s_{tec}}
$$
```

where S\_M is the market's total supply, R\_r the supply of t's region and sector within M, and U\_u that of its subsector. It is an identity: the denominators cancel.

**Formula.** Applying the log error, the product becomes an exact sum:

```latex
$$
e_t = \underbrace{\Delta\ln S_M}_{e_{market}} + \underbrace{\Delta\ln s_{reg} + \Delta\ln s_{sub} + \Delta\ln s_{tec}}_{e_{local}}
$$
```

- **e\_market (inherited):** how wrong the market's total demand is. It is shared by all suppliers to the market; its origin lies downstream, in the consumers (step 2).
- **e\_region\_share:** in markets with several supplying regions (the Iberian grid, the common agricultural market), how wrong the region's share is. It is 0 when there is only one region.
- **e\_subsector\_share and e\_tech\_share:** error in the logit shares within the sector. This captures share-weights, logit exponents and relative input prices.

In the script they are computed by grouping the `supplies` edges by market (`S`), by market + region + sector (`R`) and by market + region + sector + subsector (`U`). The column `check = e_total − e_market − e_local` must be 0; the maximum residual obtained is 1.8 × 10⁻¹⁵.

**Example.** An electricity market with a single supplying region. The technology is gas CC within the gas subsector.

| Quantity | ref | chY | Error (ln chY/ref) |
| --- | --- | --- | --- |
| Market supply S\_M | 100 | 110 | e\_market = ln(1.10) = 0.0953 |
| Gas subsector U | 60 | 70 | e\_sub = ln((70/110)/(60/100)) = 0.0588 |
| Gas CC technology Q\_t | 45 | 56 | e\_tec = ln((56/70)/(45/60)) = 0.0645 |
| Total |  |  | e\_t = ln(56/45) = 0.2187 |

The sum 0.0953 + 0.0588 + 0.0645 = 0.2187 balances exactly. Gas CC overestimates by 24 %. 44 % of that error (0.0953 / 0.2187) is inherited from electricity demand; 56 % originates in the logit allocation: the gas subsector gains share against other subsectors and, within it, CC gains share against other technologies.

**Reading "100 % inherited".** If a technology is the only supplier to its market, all its shares equal 1 in both runs and e\_local = 0 by definition. Many transformation and distribution sectors are in this situation: their error is entirely that of their demand.

## 5. Step 2: attribution of each market's demand error to its consumers

The inherited error e\_market from step 1 is split exactly among the market's consumers, so it is known which consumer generates it.

**Motivation.** A market's total demand is the sum of what each consumer buys: S\_M = Σ\_c F\_c (including the final demand sink). If supply is overestimated, it is because some consumer is buying too much. The problem is to split the log error of a **sum** (not a product) among its terms without leaving a residual.

**The logarithmic mean.** For a, b > 0 it is defined as:

```latex
$$
L(a,b) = \frac{a-b}{\ln a - \ln b}, \qquad L(a,a) = a
$$
```

It satisfies a − b = L(a, b) · ln(a/b) exactly, and always lies between a and b. It is the tool behind the LMDI method (*Logarithmic Mean Divisia Index*, Ang 2004, 2005), standard in the decomposition of energy indicators.

**Formula.** Since Ŝ\_M − S\_M = Σ\_c (F̂\_c − F\_c), dividing by L(Ŝ\_M, S\_M):

```latex
$$
\Delta\ln S_M = \sum_{c} \underbrace{\frac{\hat F_c - F_c}{L(\hat S_M, S_M)}}_{contrib_c} = \sum_{c} \underbrace{\frac{L(\hat F_c, F_c)}{L(\hat S_M, S_M)}}_{\alpha_c}\,\Delta\ln F_c
$$
```

- **contrib\_c** (column `contrib`): contribution of consumer c to the market's error, in log-error units. The contributions sum exactly to e\_market.
- **α\_c** (column `alpha`): weight of c. It is approximately c's share of market demand, computed with a logarithmic mean between both runs. It is used in step 3.
- **contrib\_share**: contrib\_c / Σ contrib. It can exceed 100 % or be negative when some consumers offset others.

The first form (difference in levels over L) also works when a flow is zero in one run or when the sink is negative; the second only works when both flows are positive.

**Example.** A gas market with two consumers.

| Consumer | F ref | F chY | Δln F | contrib | Contributes |
| --- | --- | --- | --- | --- | --- |
| Industry | 40 | 50 | +0.2231 | 10 / 102.48 = +0.0976 | 200 % |
| Buildings | 60 | 55 | −0.0870 | −5 / 102.48 = −0.0488 | −100 % |
| Market S\_M | 100 | 105 | +0.0488 | +0.0488 | 100 % |

With L(105, 100) = 102.48, the contributions sum exactly to the market's error (+0.0488). The reading: gas is overestimated by 5 % because industry buys 25 % too much, although buildings offset half of it.

**Why weighting by shares is not enough.** The intuitive alternative, Σ (share\_ref × Δln F), gives 0.4 × 0.2231 + 0.6 × (−0.0870) = 0.0371, not 0.0488: it leaves 24 % unexplained. LMDI leaves no residual and treats both runs symmetrically.

The result is saved to `out_market_demand_attribution.csv`: one row per market and consumer.

## 6. Step 3: Leontief-type propagation system and error origin

Combining steps 1 and 2 across all technologies at once yields a linear system: each technology's error is what originates in it plus a combination of its consumers' errors. Solving it splits each observed error among the nodes where it originated.

**Motivation.** Steps 1 and 2 look at a single link. But the demand error received by a gas plant comes from the electricity grid, which in turn receives it from buildings, which receive it from final demand. All links need to be chained, loops included, without double counting. This is the same problem that Leontief's input-output analysis solves for production: the Leontief inverse sums direct and indirect effects along all chains.

**Derivation.** We start from three relations:

1. Step 1, for a primary technology t selling in M(t): e\_t = e\_local,t + Δln S\_M(t).
2. Step 2, for that market: Δln S\_M = Σ\_k α\_k Δln F\_k + (sink terms and zero-flow terms).
3. Each consumer k buys F\_k = a\_k · Q\_k, where a\_k is its input coefficient (the inverse of an efficiency). In logarithms: Δln F\_k = e\_k + c\_k, with c\_k = Δln a\_k.

Substituting 3 into 2 and 2 into 1:

```latex
$$
e_t = \underbrace{e_{local,t} + o_{M(t)}}_{origin_t} + \sum_{k} \alpha_{M(t),k}\, e_k
$$
```

with the market origin term:

```latex
$$
o_M = \underbrace{\sum_k \alpha_{M,k}\, c_k}_{o_{coef}} + \underbrace{contrib_{sumidero}}_{o_{final}} + \underbrace{\sum_{k\ \text{no endógenos}} contrib_k}_{o_{other}}
$$
```

In matrix form, with B\_tk = α\_M(t),k (the weight of consumer k in the market t sells to):

```latex
$$
\mathbf{e} = \mathbf{origin} + B\,\mathbf{e} \quad\Longrightarrow\quad \mathbf{e} = (I - B)^{-1}\,\mathbf{origin}
$$
```

**The four origin types.**

| Origin | Symbol | What it means in GCAM |
| --- | --- | --- |
| Local allocation | e\_local | Error in logit shares: share-weights, exponents, relative prices |
| Input coefficient | o\_coef | A consumer uses more or less input per unit of output (efficiency, technological change) |
| Final demand | o\_final | Error in demand that does not come from another technology: food, final services, policies. Its root lies in GDP, population and elasticities |
| Other | o\_other | Flows that exist in only one run (extensive margin) or consumers with no output in 2021 |

**What (I − B)⁻¹ tells us.** Its series expansion is I + B + B² + B³ + …: error originating in j reaches t directly (B), through one intermediary (B²), through two (B³), etc. The element \[(I − B)⁻¹\]\_tj is the **multiplier**: how much of the error originating in j ends up in t. The contribution of j to t's error is multiplier\_tj × origin\_j, and the sum over all j reproduces e\_t exactly.

The function `error_origins(node)` computes row t of (I − B)⁻¹ by solving (I − B)ᵀ y = u\_t (without inverting the matrix) and returns the nodes that contribute most, broken down by origin type.

**Example: a chain of three technologies.** A buildings technology H (which sells to final demand) consumes electricity from a plant E, which consumes gas from a producer G. Each is the only supplier to its market, so e\_local = 0 and all α equal 1.

| Node | ref | chY | Error e | Origin arising in its market |
| --- | --- | --- | --- | --- |
| H: buildings service | 100 | 110 | ln(1.10) = 0.0953 | o\_final = 0.0953 (final demand overestimates by 10 %) |
| E: electricity (H uses 0.50 → 0.52 per unit) | 50 | 57.2 | 0.1345 | o\_coef = ln(0.52/0.50) = +0.0392 (H is less efficient) |
| G: gas (E uses 2.0 → 1.9 per unit) | 100 | 108.68 | 0.0832 | o\_coef = ln(1.9/2.0) = −0.0513 (E is more efficient) |

With B\_EH = B\_GE = 1, the system gives e\_H = 0.0953; e\_E = 0.0392 + e\_H = 0.1345; e\_G = −0.0513 + e\_E = 0.0832. All three match the observed values. The gas error (+8.7 %) breaks down as follows:

- **+115 %** comes from final demand for buildings services (0.0953 / 0.0832).
- **+47 %** comes from buildings using more electricity per unit.
- **−62 %** is offset by the plant's efficiency improvement.

Without the system we would only see +8.7 % in gas and attribute it to the gas sector. The system shows that gas has no error of its own: it is the net result of three errors originating downstream.

**Implementation details.**

- The unknowns are the primary technologies with a defined error (61,820 nodes). B is sparse (341,338 non-zero elements) and is solved with `Matrix`.
- A consumer is endogenous if it is a primary technology with a defined error and its flow is positive in both runs. Otherwise, its entire contribution goes to o\_other.
- The origin o\_M is assigned to every supplier of market M, because they all inherit it equally. For a market total, do not sum the origins of several suppliers in the same market: the same term would be counted several times.
- o\_coef is booked to the supplier, although conceptually it is a change in consumer k. `error_origins()` shows it in the supplier's `contrib_coef` column.
- Check: e − (origin + B e) has a maximum residual of 2.5 × 10⁻⁶ and a 99th percentile of 10⁻¹³.

## 7. Step 4: feedback loops

The graph has 18 loops; one of them contains 7,450 nodes and is the energy–agriculture core (biofuels, ammonia and fertilizer, electricity, gas, refining, irrigation water). Within a loop, error is not only transmitted: it feeds back on itself and is amplified.

**Definition.** A loop is a strongly connected component (SCC): a set of nodes in which any node can be reached from any other by following the edges. For example, electricity is used in refining and refined liquids are used in power plants. They are computed with Tarjan's algorithm (1972) on the technology–market graph, excluding the sinks (which have no outgoing edges). The result is in `gcam_graph_feedback_loops.csv`: `loop_id`, `loop_size` and the nodes of each loop.

**Why they matter.** In a graph without loops, the series I + B + B² + … ends after a finite number of steps. With loops, error returns to its starting point again and again, and the series sums all those passes. That is why the system in step 3 is solved with (I − B)⁻¹ rather than by traversing chains: it is the only way to correctly account for circulating error.

**Example: amplification in a two-node loop.** Suppose 30 % of electricity demand comes from refining (B\_EL,REF = 0.3) and 20 % of liquids demand comes from power plants (B\_REF,EL = 0.2):

```latex
$$
B = \begin{pmatrix} 0 & 0.3 \\ 0.2 & 0 \end{pmatrix}, \qquad (I-B)^{-1} = \frac{1}{1 - 0.3 \cdot 0.2}\begin{pmatrix} 1 & 0.3 \\ 0.2 & 1 \end{pmatrix}
$$
```

The factor 1 / (1 − 0.06) = 1.064 means that an error originating in electricity returns to it amplified by 6.4 % after passing through refining. With larger weights the amplification grows quickly: with 0.6 and 0.5 it would be 1.43.

**Stability condition.** (I − B)⁻¹ exists and the series converges if the spectral radius of B is less than 1, i.e. if in no loop does the error multiply on each pass. In your data, the row sum of B reaches 1.12 at some nodes, but the system solves without problems and reproduces the observed errors, which indicates that the loops are damped.

**Use in the script.** Each technology's `loop_id` is added to `out_error_origins_EUR.csv`. This makes it possible to check whether the nodes with the largest error are inside the large loop, where error has more paths along which to be amplified, and `loop_summary` lists the sectors in each loop.

## 8. Summaries, outputs and numerical validation

All identities hold to machine precision, so the results are decompositions of the observed error, not estimates.

**Sector summaries (Europe).** Within each sector, the errors of its technologies are averaged in absolute value, weighted by reference output. Weighting is done only within the sector because units differ across sectors.

- `share_local` = |e\_local| / (|e\_local| + |e\_market|): the part of the error that originates in the node's own allocation.
- `born_here_ratio` = mean of |origin| / mean of |e|. If it is less than 1, the sector receives more error than it generates; if it is greater than 1, it generates error that is partly offset within it.
- `origin_type`: the origin component with the largest absolute value at each node (local allocation, coefficient, final demand or other).

**Files written by the script.**

| File | Content |
| --- | --- |
| `out_decomposition_by_node.csv` | Step 1 for each technology: e\_total, e\_market, the three shares and share\_local |
| `out_decomposition_by_sector_EUR.csv` | Step 1 summarized by sector in Europe |
| `out_market_demand_attribution.csv` | Step 2: contribution of each consumer to each market's error |
| `out_error_origins_EUR.csv` | Step 3: origin of each European technology, by type, with its loop |
| `out_error_origins_by_sector_EUR.csv` | Step 3 summarized by sector |

**Validation.**

| Check | Result |
| --- | --- |
| Graph log ratio vs. `all_errors_output_by_tech.csv` | Maximum difference < 10⁻¹² across all 15,769 rows |
| Intermediate markets balancing supply and demand before adding sinks | 90 % with difference < 1 % |
| Step 1: e\_total − e\_market − e\_local | Maximum residual 1.8 × 10⁻¹⁵ |
| Step 3: e − (origin + B e) | Maximum 2.5 × 10⁻⁶; 99th percentile, 10⁻¹³ |
| Step 3: solution of (I − B) e = origin vs. observed e | Maximum difference 2.5 × 10⁻⁶ |

These figures come from the Python replica of the script, run on your data. The R version prints the system residual when run.

**First results.** In the European `electricity` sector, about four-fifths of the error is inherited from demand (born\_here\_ratio ≈ 0.21). In cement, chemicals, other industry and residential coal heating, the error originates in final demand (born\_here\_ratio = 1). In the gas and coal generation technologies that appear in the query, the error is almost entirely local.

## 9. Limitations and interpretation

The decomposition is an accounting one: it tells where the error passes through according to GCAM's structure, not which parameter causes it. Moving from "where" to "why" belongs to the sensitivity phase.

- **Identity, not causality.** That 80 % of a node's error is inherited means it is explained arithmetically by its market's demand. That demand error may in turn come from a poorly calibrated parameter downstream, which is what step 3 tries to locate.
- **Quantities only, not prices.** The propagation captured is that of demand pull. In GCAM, prices also transmit error downstream: a more expensive input changes its consumers' shares. That effect stays inside e\_local and cannot be separated without the price query. With it, the logit share could be recomputed with observed prices to isolate the part due to parameters.
- **European power plants.** They sit inside a `nesting-subsector` and the query does not capture them. European generation appears only as a regional grid node, and its local error cannot be separated by technology. A query with one more subsector level needs to be added.
- **Extensive margin.** Flows that exist in only one run have no log error. Their effect is counted in o\_other, but is not propagated through B.
- **Reference structure.** The graph is built with the topology of the reference run; 616 technologies have output in only one of the two runs.
- **The root of final demand.** o\_final indicates that the error originates in final demand, but not what drives it. Whether the hindcast's GDP and population are the observed values or those projected in 2015 completely changes the reading: with observed drivers, o\_final points to elasticities and saturation; with projected drivers, it mixes this with scenario error.
- **Sector-level graph.** In visualizations at the region|sector level, the flow of a market with several suppliers is split using reference shares. As a result, the error on those edges reflects only the consumer's demand. The script `error_propagation.R` works at the technology level and does not have this limitation.

## 10. References

Cited from memory; bibliographic details should be verified before use in a text.

- Ang, B. W. (2004). Decomposition analysis for policymaking in energy: which is the preferred method? *Energy Policy*, 32(9). Justifies LMDI over other indices (step 2).
- Ang, B. W. (2005). The LMDI approach to decomposition analysis: a practical guide. *Energy Policy*, 33(7). Logarithmic mean formulas and treatment of zeros.
- Leontief, W. (1936). Quantitative input and output relations in the economic system of the United States. *Review of Economics and Statistics*, 18(3). Origin of the inverse (I − A)⁻¹ (step 3).
- Miller, R. E. and Blair, P. D. (2009). *Input-Output Analysis: Foundations and Extensions*, 2nd ed. Cambridge University Press. Series expansion of the inverse and multipliers.
- Tarjan, R. (1972). Depth-first search and linear graph algorithms. *SIAM Journal on Computing*, 1(2). Strongly connected components algorithm (step 4).
- GCAM documentation (JGCRI, gcam-doc): market representation, nested logit function and equilibrium, which justify the identity in step 1.

Code: `error_propagation.R` and the scripts in `_build/` in `Hindcasting\5. Error propagation graph`.
