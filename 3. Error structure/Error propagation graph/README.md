# GCAM-Europe Graph for Studying Hindcast Error Propagation

Evaluation year: **2021**. `value_ref` = `Reference` scenario (base year 2021); `value_chY` = `BaseYear2015_policy_test_noEEAtradetax` (base year 2015).

Source: `2. Extraction/BaseYear2015_outputsByTech.dat` (*outputs by tech* and *inputs by tech* queries) + `market-name` / `market` from the XML files loaded by `exe/configuration_eur_ref.xml` (GCAM-Europe v8.7.2, commit 0d962e4).

## Graph Structure

GCAM is a **bipartite technology ↔ market graph**: technologies sell to markets and purchase inputs from other markets. This structure is represented explicitly, as equilibrium is solved at the market level.

```text
technology (supplier) --supplies--> MKT|market_region|good --consumes--> technology (consumer)
                                                               \--unrecorded_final_demand--> SINK|region|good
```

### `gcam_graph_nodes.csv`

| column | meaning |
|---|---|
| `node_id` | Technologies: `region|sector|subsector|technology|output` (**the same 5 keys as in *outputs by tech***). Markets: `MKT|market_region|good`. Sinks: `SINK|region|good`. |
| `node_type` | `technology`, `market`, `exogenous_or_resource` (resources, water, land: not included in *outputs by tech*), `final_demand_residual` |
| `output_kind` | `primary` (output = sector), `secondary` (co-product), `market`, `sink`, `none` (consumes inputs but has no output in 2021) |
| `in_europe` | European region, including network regions and `European_Single_Market` |
| `value_ref`, `value_chY` | Technology output in 2021 under each scenario |
| `sells_to_market` | Market to which the technology sells its output |
| `supply_*`, `demand_*` | Markets: total supply and recorded demand |

### `gcam_graph_edges.csv`

| column | meaning |
|---|---|
| `from`, `to` | Source and destination `node_id` |
| `edge_type` | `supplies` (technology → market), `consumes` (market → technology), `unrecorded_final_demand` (market → sink) |
| `good`, `Units` | Exchanged good |
| `flow_ref`, `flow_chY` | Flow in 2021 under each scenario (edges also carry errors) |
| `market_source` | How the market region was resolved: `xml_technology`, `xml_sector`, `xml_region`, `xml_supply_market`, `same_region_sector`, `default_own_region` |
| `cross_region` | Whether the edge crosses regional boundaries (trade, common markets, network) |

### Other Files

- `gcam_graph_sector_edges.csv`: Collapsed graph `region|sector → region|sector`. When a market has multiple suppliers, the flow is allocated according to each supplier's share of total supply.
- `gcam_graph_feedback_loops.csv`: Strongly connected components (feedback loops). There are 18. The largest contains **7,450 nodes**: the energy–agriculture core (biofuels, fertiliser/ammonia, electricity, gas, refining, irrigation water).
- `error_propagation.R`: Complete analysis (see below).
- `_build/`: Scripts to regenerate everything if the queries or model version change.

## Validation

- All 15,769 rows in `all_errors_output_by_tech.csv` are matched to a graph node. The log-ratio `ln(value_chY/value_ref)` matches the one in your dataset (difference < 1e-12), because the normalisation factor cancels out.
- 90% of intermediate markets balance supply and demand with a discrepancy of less than 1%. The remaining markets, mostly food markets, do not balance because final food demand (`FoodDemand_*`) is not a technology and is therefore not included in *inputs by tech*. This discrepancy is explicitly modelled as `unrecorded_final_demand`.
- The error decomposition is an **exact identity** (residual < 1e-14), and the propagation system reproduces the observed errors (maximum residual: 2.5e-6).

## Method (`error_propagation.R`)

Error: `e = ln(value_chY / value_ref)`. Note: your dataset defines `error = value_ref − value_chY`, i.e. with the opposite sign.

1. **Local / inherited error decomposition** for each technology *t* supplying market *M*:
   `e_t = e_market + e_region_share + e_subsector_share + e_tech_share`.

   `e_market` is the error inherited from market demand. The remaining terms represent the "local" allocation error (logit), including the regional share in common markets.

2. **Attribution of market demand error** to its consumers, using an exact LMDI decomposition:

   `d ln S_M = Σ_c (F̂_c − F_c) / L(Ŝ_M, S_M)`

3. **Leontief-type propagation system**:

   `e = origin + B e`, therefore `e = (I − B)⁻¹ origin`.

   `origin` is the error that **originates** at each node, with four components: local allocation, changes in input coefficients, unrecorded final demand, and new or discontinued flows. `(I − B)⁻¹` describes **how the error propagates**, including feedback loops.

   `error_origins(node_id)` returns the nodes that originate the error observed at a given node.

## Limitations

1. **Power plants in European countries.** In GCAM-Europe, these are nested within a `nesting-subsector`, and the XPath used in your query (`*[@type='sector']/*[@type='subsector']/*[@type='technology']`) does not descend to that level. As a result, they are not included in either the graph or `all_errors_output_by_tech.csv`: European electricity generation is only visible through the regional network (`Iberian_Peninsula|base load generation|Spain base load generation…`). To include them, an additional query level would need to be added for the subsector (something like `*[@type='sector']/*[@type='subsector']/*[@type='subsector']/*[@type='technology']/…`; the XPath should be checked in ModelInterface) and the graph regenerated.

2. Technologies with zero output in 2021 under both scenarios are not included. This is expected, as they do not transmit any error.

3. **Only quantities, not prices, are available.** The captured propagation therefore reflects quantity-driven effects (demand pull). Price-mediated effects are embedded in the "local" term (logit allocation) and cannot be isolated without a price query.

4. The graph structure corresponds to the reference run. 616 technologies have output in only one scenario and therefore have NA values in the other.

## Regeneration (`_build/`)

```bash
python extract_dat.py "<project>.dat" pkl
python extract_markets.py "<gcam-europe>/exe/configuration_eur_ref.xml" build
python build_graph.py pkl build output
```

Requires Python 3 with pandas and networkx. Scenario names are defined at the beginning of `build_graph.py`.
