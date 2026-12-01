# =============================================================================
# GCAM-Europe hindcast: where the error originates and how it propagates
# -----------------------------------------------------------------------------
# PURPOSE
#   For every technology in GCAM-Europe, split its 2021 hindcast error into:
#     - the part it INHERITS from the demand of the market it sells to, and
#     - the part that ORIGINATES at the node itself,
#   and then follow the error through the whole technology-market graph
#   (including feedback loops) to find where each observed error was born.
#
# INPUTS (same folder as this script, produced by the scripts in _build/):
#   gcam_graph_nodes.csv           nodes: technologies, markets, resources, sinks
#   gcam_graph_edges.csv           edges: supplies (technology -> market),
#                                  consumes (market -> technology),
#                                  unrecorded_final_demand (market -> sink)
#   gcam_graph_sector_edges.csv    collapsed graph region|sector -> region|sector
#   gcam_graph_feedback_loops.csv  strongly connected components (loops)
#   ../2. Extraction/Data/all_errors_output_by_tech.csv   error database
#
# KNOWN LIMITATION: the "outputs/inputs by tech" queries use the XPath
#   *[@type='sector']/*[@type='subsector']/*[@type='technology']
# which does not descend into nesting-subsectors. In European countries the
# power plants (base load / intermediate / subpeak / peak generation) are
# nested and do NOT appear: electricity is only visible through the regional
# grid.
#
# Evaluation year: 2021. value_ref = Reference (base year 2021),
#                        value_chY = base year 2015 run projecting 2021.
# Error convention in this script:  e = ln(value_chY / value_ref)
#   e > 0  -> the base-2015 run overestimates relative to the reference.
#   (CAREFUL: in all_errors_output_by_tech.csv  error = value_ref - value_chY,
#    i.e. the opposite sign.)
#
# STRUCTURE OF THE SCRIPT
#   1. Match the graph with the error database
#   2. Build the igraph object and navigation helpers
#   3. Exact decomposition of each technology's error (inherited vs local)
#   4. Attribution of each market's demand error to its consumers (LMDI)
#   5. Leontief-type propagation system: origin of the error
#   6. Feedback loops
#   7. Sector-level graph for visualisation
#   8. Save results
# =============================================================================

library(dplyr)
library(readr)
library(tidyr)
library(igraph)
library(Matrix)

base_dir <- "C:/GCAM/Nacho/Hindcasting/3. Error structure/Error propagation graph"
err_file <- "C:/GCAM/Nacho/Hindcasting/2. Extraction/Data/all_errors_output_by_tech.csv"

nodes <- read_csv(file.path(base_dir, "gcam_graph_nodes.csv"), guess_max = 200000, show_col_types = FALSE)
edges <- read_csv(file.path(base_dir, "gcam_graph_edges.csv"), guess_max = 200000, show_col_types = FALSE)
sector_edges <- read_csv(file.path(base_dir, "gcam_graph_sector_edges.csv"), guess_max = 200000, show_col_types = FALSE)
loops <- read_csv(file.path(base_dir, "gcam_graph_feedback_loops.csv"), show_col_types = FALSE)
errors <- read_csv(err_file, show_col_types = FALSE)

# ---- helpers ---------------------------------------------------------------

# Log ratio ln(a / b): the error metric used throughout the script.
# It turns products into sums, so the error of a product of factors is the
# exact sum of the errors of the factors. Returns NA when either value is
# missing or <= 0 (the log is not defined: technologies that appear or
# disappear between runs, the "extensive margin").
lnr <- function(a, b) {
  ok <- !is.na(a) & !is.na(b) & a > 0 & b > 0
  out <- rep(NA_real_, length(a)); out[ok] <- log(a[ok] / b[ok]); out
}

# Logarithmic mean L(a, b) = (a - b) / (ln a - ln b), with L(a, a) = a.
# Key property: a - b = L(a, b) * ln(a / b) exactly. It is the tool of the
# LMDI method (Ang 2004, 2005) and lets us convert a difference in levels into
# a difference in logs without leaving a residual (used in step 4).
lmean <- function(a, b) {
  ok <- !is.na(a) & !is.na(b) & a > 0 & b > 0
  out <- rep(NA_real_, length(a))
  same <- ok & abs(a - b) <= 1e-12 * pmax(abs(a), abs(b))   # a == b: limit is a
  diff <- ok & !same
  out[same] <- a[same]
  out[diff] <- (a[diff] - b[diff]) / log(a[diff] / b[diff])
  out
}

# Technology node identifier: the 5 keys of the "outputs by tech" query.
make_id <- function(region, sector, subsector, technology, output)
  paste(region, sector, subsector, technology, output, sep = "|")

# =============================================================================
# 1. Match the graph with the error database (outputs by tech)
# -----------------------------------------------------------------------------
# Each row of the error database is one technology output. We build the same
# node_id used in the graph and join, to check that every error row has a
# technology node. The expected share of matched rows is 1.
# =============================================================================
errors <- errors %>%
  mutate(node_id = make_id(region, sector, subsector, technology, output))

err_nodes <- errors %>%
  left_join(nodes %>% select(node_id, node_type, sells_to_market, value_ref_raw = value_ref,
                             value_chY_raw = value_chY),
            by = "node_id")

cat("Share of error rows matched to a graph node:", mean(!is.na(err_nodes$node_type)), "\n")

# =============================================================================
# 2. igraph object and navigation functions
# -----------------------------------------------------------------------------
# The graph is bipartite: technologies never connect directly to each other,
# only through markets:
#   technology --supplies--> MKT|market_region|good --consumes--> technology
#                                                    \--unrecorded_final_demand--> SINK
# Quantities flow along the edges (left to right); the error is inherited in
# the opposite direction (a market passes the demand error of its consumers
# on to its suppliers).
# =============================================================================
g <- graph_from_data_frame(
  d = edges %>% select(from, to, everything()),
  vertices = nodes %>% select(node_id, everything()),
  directed = TRUE
)

# Upstream = suppliers (against the direction of the edges)
upstream <- function(node, order = 2) {
  v <- ego(g, order = order, nodes = node, mode = "in")[[1]]
  nodes %>% filter(node_id %in% names(v))
}
# Downstream = consumers (along the direction of the edges)
downstream <- function(node, order = 2) {
  v <- ego(g, order = order, nodes = node, mode = "out")[[1]]
  nodes %>% filter(node_id %in% names(v))
}
# Examples:
# upstream("Spain|delivered gas|delivered gas|delivered gas|delivered gas", order = 2)
# downstream("MKT|Spain|delivered gas", order = 1)

# European subgraph: European nodes plus the markets they buy from / sell to
eur_ids <- nodes$node_id[nodes$in_europe %in% TRUE]
eur_nb <- unique(unlist(lapply(adjacent_vertices(g, eur_ids, mode = "all"), names)))
g_eur  <- induced_subgraph(g, unique(c(eur_ids, eur_nb)))

# =============================================================================
# 3. STEP 1 - Exact decomposition of each technology's error (supply side)
# -----------------------------------------------------------------------------
# In GCAM a technology does not choose how much it produces: the market it
# sells to sets a total demand, and the nested logit shares it out among
# regions (in common markets), subsectors and technologies. So, by
# construction, the output of technology t selling in market M is:
#
#   Q_t = S_M * (R / S_M) * (U / R) * (Q_t / U)
#         \_/   \_______/   \_____/   \_______/
#        market  region    subsector  technology
#        total   share     share      share
#
#   S_M = total supply of market M          (group: market)
#   R   = supply of t's region|sector in M  (group: market + region + sector)
#   U   = supply of t's subsector           (group: market + region + sector + subsector)
#
# This is an identity: the denominators cancel. Taking log errors, the
# product becomes an exact sum:
#
#   e_total = e_market + e_region_share + e_subsector_share + e_tech_share
#             \______/   \_____________________________________________/
#            INHERITED                     LOCAL (e_local)
#
#   e_market          error in the market's total demand. It is the same for
#                     every supplier of the market: its cause lies downstream,
#                     in the consumers (see step 2).
#   e_region_share    error in the share of t's region in a multi-region
#                     market (regional grids, common agricultural market).
#                     0 when only one region supplies the market.
#   e_subsector_share error in the logit share of the subsector (sector nest).
#   e_tech_share      error in the logit share of the technology (subsector nest).
#
# A technology that is the only supplier of its market has all shares = 1 in
# both runs, so e_local = 0 and its error is 100 % inherited.
#
# Example: market 100 -> 110, gas subsector 60 -> 70, gas CC 45 -> 56
#   e_market = ln(110/100) = 0.0953
#   e_sub    = ln((70/110)/(60/100)) = 0.0588
#   e_tec    = ln((56/70)/(45/60))  = 0.0645
#   e_total  = ln(56/45) = 0.2187 = 0.0953 + 0.0588 + 0.0645
# =============================================================================
sup <- edges %>%
  filter(edge_type == "supplies") %>%                       # technology -> market
  mutate(flow_ref = coalesce(flow_ref, 0), flow_chY = coalesce(flow_chY, 0)) %>%
  # recover the 5 keys of the technology from its node_id
  separate_wider_delim(from, delim = "|", names = c("region", "sector", "subsector", "technology", "output"),
                       cols_remove = FALSE, too_many = "merge") %>%
  # nested totals within each market, for both runs
  group_by(to) %>%                                          # S: whole market
  mutate(S_ref = sum(flow_ref), S_chY = sum(flow_chY)) %>%
  group_by(to, region, sector) %>%                          # R: region|sector in the market
  mutate(R_ref = sum(flow_ref), R_chY = sum(flow_chY)) %>%
  group_by(to, region, sector, subsector) %>%               # U: subsector
  mutate(U_ref = sum(flow_ref), U_chY = sum(flow_chY)) %>%
  ungroup() %>%
  mutate(
    e_total           = lnr(flow_chY, flow_ref),                  # observed error of t
    e_market          = lnr(S_chY, S_ref),                        # inherited
    e_region_share    = lnr(R_chY / S_chY, R_ref / S_ref),        # local
    e_subsector_share = lnr(U_chY / R_chY, U_ref / R_ref),        # local (sector logit)
    e_tech_share      = lnr(flow_chY / U_chY, flow_ref / U_ref),  # local (subsector logit)
    e_local           = e_region_share + e_subsector_share + e_tech_share,
    check             = e_total - e_market - e_local              # must be ~ 0 (identity)
  ) %>%
  rename(node_id = from, market_id = to) %>%
  left_join(nodes %>% select(node_id, output_kind, in_europe), by = "node_id")

# The identity must hold to machine precision
stopifnot(max(abs(sup$check), na.rm = TRUE) < 1e-8)

# share_local = |e_local| / (|e_local| + |e_market|): the fraction of the
# error that originates in the node's own allocation (0 = fully inherited).
decomp <- sup %>%
  select(node_id, region, sector, subsector, technology, output, output_kind, in_europe, market_id,
         flow_ref, flow_chY, e_total, e_market, e_region_share, e_subsector_share, e_tech_share, e_local) %>%
  mutate(share_local = abs(e_local) / (abs(e_local) + abs(e_market)))

# Summary by sector (Europe, primary outputs only). Absolute errors are
# averaged weighting by reference output WITHIN each sector, because units
# differ across sectors.
decomp_sector <- decomp %>%
  filter(in_europe %in% TRUE, !is.na(e_total), output_kind == "primary") %>%
  group_by(sector) %>%
  summarise(n = n(),
            abs_e_total  = weighted.mean(abs(e_total), flow_ref),
            abs_e_market = weighted.mean(abs(e_market), flow_ref),
            abs_e_local  = weighted.mean(abs(e_local), flow_ref),
            share_local  = abs_e_local / (abs_e_local + abs_e_market),
            .groups = "drop") %>%
  arrange(desc(abs_e_total))

# =============================================================================
# 4. STEP 2 - Attribution of each market's demand error to its consumers
# -----------------------------------------------------------------------------
# Step 1 says how wrong the total demand of a market is (e_market), but not
# who causes it. The market's total supply equals what its consumers buy
# (including the sink for final demand that is not a technology):
#
#   S_M = sum_c F_c        (F_c = flow bought by consumer c, from inputs by tech)
#
# so the difference in levels splits trivially among consumers:
#
#   S^_M - S_M = sum_c (F^_c - F_c)          (^ = chY run, no hat = ref run)
#
# To express it in log errors without a residual, divide both sides by the
# logarithmic mean L(S^_M, S_M), using a - b = L(a, b) * ln(a / b):
#
#   ln(S^_M / S_M) = sum_c (F^_c - F_c) / L(S^_M, S_M)
#                         \_______________________/
#                               contrib_c
#
#   contrib_c  contribution of consumer c to the market error (log units).
#              The contributions add up exactly to e_market. contrib_share
#              can exceed 100 % or be negative when consumers offset each
#              other.
#   alpha_c    = L(F^_c, F_c) / L(S^_M, S_M), approximately c's share of the
#              market demand. Equivalent form: contrib_c = alpha_c * dlnF_c
#              (valid only when the flow is positive in both runs). It is
#              the weight used in the propagation system of step 3.
#   dlnF       = ln(F^_c / F_c), the error of the flow itself.
#
# Example: gas market 100 -> 105, industry 40 -> 50, buildings 60 -> 55
#   L(105, 100) = 102.48
#   industry : 10 / 102.48 = +0.0976    buildings: -5 / 102.48 = -0.0488
#   sum      : 0.0488 = ln(1.05)
# (The naive sum share_ref * dlnF gives 0.037 and leaves 24 % unexplained.)
# =============================================================================
mk <- nodes %>% filter(node_type == "market") %>% select(node_id, supply_ref, supply_chY)

dem <- edges %>%
  filter(edge_type %in% c("consumes", "unrecorded_final_demand")) %>%   # market -> consumer
  mutate(flow_ref = coalesce(flow_ref, 0), flow_chY = coalesce(flow_chY, 0)) %>%
  inner_join(mk, by = c("from" = "node_id")) %>%
  mutate(LS      = lmean(supply_chY, supply_ref),         # L(S^_M, S_M)
         contrib = (flow_chY - flow_ref) / LS,            # contribution to the market error
         alpha   = lmean(flow_chY, flow_ref) / LS,        # weight of the flow's error
         dlnF    = lnr(flow_chY, flow_ref)) %>%           # error of the flow
  rename(market_id = from, consumer_id = to)

market_attribution <- dem %>%
  group_by(market_id) %>%
  mutate(e_market = lnr(first(supply_chY), first(supply_ref)),
         contrib_share = contrib / sum(contrib, na.rm = TRUE)) %>%
  ungroup() %>%
  select(market_id, consumer_id, edge_type, good, flow_ref, flow_chY, dlnF, contrib, contrib_share, e_market) %>%
  arrange(market_id, desc(abs(contrib)))

# Example: who explains the error in a region's electricity / gas demand?
# market_attribution %>% filter(market_id == "MKT|Iberian_Peninsula|electricity")
# market_attribution %>% filter(market_id == "MKT|Spain|delivered gas")

# =============================================================================
# 5. STEP 3 - Leontief-type propagation system and origin of the error
# -----------------------------------------------------------------------------
# Steps 1 and 2 look at a single link. To find where an error is really born
# we chain them over the whole graph. Three relations:
#
#   (i)   step 1, for a primary technology t selling in market M(t):
#           e_t = e_local,t + dln S_M(t)
#   (ii)  step 2, for that market:
#           dln S_M = sum_k alpha_{M,k} * dlnF_k  + sink + zero-flow terms
#   (iii) each consumer k buys F_k = a_k * Q_k, where a_k is its input
#         coefficient (inverse of an efficiency). In logs:
#           dlnF_k = e_k + c_k,     c_k = dln a_k  (change in input coefficient)
#
# Substituting (iii) into (ii) and (ii) into (i):
#
#   e_t = e_local,t + o_M(t) + sum_k alpha_{M(t),k} * e_k
#         \__________________/
#              origin_t
#
#   with the market origin term
#   o_M = sum_k alpha_k * c_k          (o_coef : input-coefficient change)
#       + contrib of the sink          (o_final: final demand not from technologies)
#       + contrib of non-endogenous k  (o_other: flows existing in one run only,
#                                       consumers with no output in 2021)
#
# In matrix form, with B[t, k] = alpha_{M(t),k}:
#
#   e = origin + B e    =>    e = (I - B)^-1 origin
#
#   origin    = error BORN at each node (four types: local allocation, input
#               coefficient, final demand, other).
#   (I-B)^-1  = I + B + B^2 + ... : how the error TRAVELS. B counts direct
#               transmission, B^2 transmission through one intermediary, etc.,
#               loops included. [(I-B)^-1]_{t,j} is the multiplier: how much of
#               the error born at j ends up in t.
#
# Example (chain buildings H -> electricity E -> gas G, single suppliers):
#   o_final(H) = +0.0953, o_coef(E) = +0.0392, o_coef(G) = -0.0513
#   e_H = 0.0953; e_E = 0.0392 + e_H = 0.1345; e_G = -0.0513 + e_E = 0.0832
#   The gas error has no origin of its own: it is born downstream.
# =============================================================================

# 5a. Unknowns: primary technologies with a defined error, indexed t = 1..N
prim <- decomp %>% filter(output_kind == "primary", !is.na(e_total)) %>% mutate(t = row_number())
N <- nrow(prim)
q_err <- setNames(prim$e_total, prim$node_id)      # observed error e_k of each consumer

# 5b. Classify every consumption flow and compute the origin terms
#   coef = c_k = dlnF_k - e_k   (input-coefficient change of consumer k)
#   endo = consumer k is endogenous: a primary technology with a defined
#          error and a positive flow in both runs. Only these enter B.
dem2 <- dem %>%
  mutate(k     = match(consumer_id, prim$node_id),
         coef  = dlnF - q_err[consumer_id],
         endo  = edge_type == "consumes" & !is.na(k) & !is.na(alpha) & !is.na(dlnF),
         o_coef  = ifelse(endo, alpha * coef, 0),                                   # coefficient change
         o_final = ifelse(edge_type == "unrecorded_final_demand", coalesce(contrib, 0), 0),  # sink
         o_other = ifelse(!endo & edge_type == "consumes", coalesce(contrib, 0), 0))         # rest

# 5c. Origin of each market, o_M = o_coef + o_final + o_other
oM <- dem2 %>% group_by(market_id) %>%
  summarise(o_coef = sum(o_coef, na.rm = TRUE), o_final = sum(o_final), o_other = sum(o_other),
            .groups = "drop")

# 5d. Origin of each technology: its local allocation error plus the origin of
#     the market it sells to. The market origin is assigned to every supplier
#     of that market, because they all inherit it equally (do not add the
#     origins of several suppliers of the same market: it would be counted
#     several times).
prim <- prim %>% left_join(oM, by = "market_id") %>%
  mutate(across(c(o_coef, o_final, o_other), ~ coalesce(.x, 0)),
         origin = e_local + o_coef + o_final + o_other)

# 5e. Sparse matrix B: row t (supplier) receives alpha of each endogenous
#     consumer k of the market t sells to.
Bdf <- dem2 %>% filter(endo) %>%
  inner_join(prim %>% select(market_id, t), by = "market_id", relationship = "many-to-many")
B <- sparseMatrix(i = Bdf$t, j = Bdf$k, x = Bdf$alpha, dims = c(N, N))
A <- Diagonal(N) - B                                # I - B

# 5f. Check: e_t == origin + B e must hold (identity)
res <- prim$e_total - (prim$origin + as.numeric(B %*% prim$e_total))
cat("Maximum residual of the system:", max(abs(res)), "\n")

# 5g. Origin of the error of a specific node: contribution of every node j
#       e_t = sum_j [(I-B)^-1]_{t,j} * origin_j
#     Row t0 of (I-B)^-1 is obtained by solving (I-B)^T y = u_t0, without
#     inverting the matrix. Returns the nodes that contribute most to the
#     error of `node`, split by origin type.
error_origins <- function(node, top = 25) {
  t0 <- match(node, prim$node_id)
  if (is.na(t0)) stop("Node not found among the primary technologies")
  u <- numeric(N); u[t0] <- 1
  y <- as.numeric(solve(t(A), u))                  # row t0 of (I-B)^-1
  prim %>%
    mutate(multiplier = y,
           contrib_local  = y * e_local,
           contrib_coef   = y * o_coef,
           contrib_final  = y * o_final,
           contrib_other  = y * o_other,
           contrib        = y * origin) %>%
    filter(abs(contrib) > 0) %>%
    arrange(desc(abs(contrib))) %>%
    select(node_id, region, sector, technology, multiplier, contrib, contrib_local, contrib_coef,
           contrib_final, contrib_other) %>%
    head(top)
}
# Examples:
# error_origins("Spain|delivered gas|delivered gas|delivered gas|delivered gas")
# error_origins("Iberian_Peninsula|regional electricity|domestic electricity|domestic electricity|regional electricity")

# 5h. European map of where the error is born: size of the origin at each
#     node and its dominant type. The loop id is attached (see step 4 below).
prim <- prim %>% left_join(loops %>% select(node_id, loop_id), by = "node_id")

origin_eur <- prim %>%
  filter(in_europe %in% TRUE) %>%
  mutate(abs_origin = abs(origin),
         # origin component with the largest absolute value at each node
         origin_type = c("local_share", "input_coef", "final_demand", "other")[
           max.col(abs(cbind(e_local, o_coef, o_final, o_other)), ties.method = "first")]) %>%
  arrange(desc(abs_origin))

# Summary by sector:
#   born_here_ratio = mean |origin| / mean |e|
#     < 1 : the sector receives more error than it generates (mostly inherited)
#     = 1 : the error is born in the sector
#     > 1 : the sector generates error that is partly offset within it
origin_by_sector <- origin_eur %>%
  group_by(sector) %>%
  summarise(n = n(),
            mean_abs_origin = weighted.mean(abs(origin), flow_ref),
            mean_abs_e      = weighted.mean(abs(e_total), flow_ref),
            born_here_ratio = mean_abs_origin / mean_abs_e,
            main_origin_type = names(which.max(table(origin_type))),
            .groups = "drop") %>%
  arrange(desc(mean_abs_e))

# =============================================================================
# 6. STEP 4 - Feedback loops
# -----------------------------------------------------------------------------
# A loop is a strongly connected component (SCC): a set of nodes where any node
# can be reached from any other (e.g. electricity is used in refining and
# refined liquids are used in power plants). The SCCs are computed in _build/
# with Tarjan's algorithm, sinks excluded. Inside a loop the error comes back
# to where it started and is amplified; (I-B)^-1 in step 3 already accounts
# for this, here we only identify where it happens.
#
# Example (two-node loop): B_EL,REF = 0.3 and B_REF,EL = 0.2
#   amplification factor 1 / (1 - 0.3 * 0.2) = 1.064 (+6.4 %)
# =============================================================================
loop_summary <- loops %>%
  left_join(nodes %>% select(node_id, node_type, region, sector, in_europe), by = "node_id") %>%
  group_by(loop_id, loop_size) %>%
  summarise(n_eur = sum(in_europe %in% TRUE),
            sectors = paste(head(sort(unique(sector)), 15), collapse = "; "),
            .groups = "drop")

# =============================================================================
# 7. Sector-level graph (easier to visualise)
# -----------------------------------------------------------------------------
# Nodes are region|sector. When a market has several suppliers, the flow is
# split using reference shares, so the error on these edges only reflects the
# consumer's demand. Use it for visualisation, not for attribution.
# =============================================================================
g_sec <- sector_edges %>%
  filter(in_europe) %>%
  mutate(from = paste(from_region, from_sector, sep = "|"),
         to   = paste(to_region, to_sector, sep = "|"),
         e_flow = lnr(flow_chY, flow_ref)) %>%
  select(from, to, everything()) %>%
  graph_from_data_frame(directed = TRUE)

# Local visualisation example (red: overestimated flow, blue: underestimated)
sub <- make_ego_graph(g_sec, order = 10, nodes = c("Iberian_Peninsula|electricity"), mode = "all")[[1]]
plot(sub, vertex.label.cex = 0.6, edge.arrow.size = 0.3,
     edge.color = ifelse(E(sub)$e_flow > 0, "firebrick", "steelblue"))

# =============================================================================
# 8. Save results
# -----------------------------------------------------------------------------
#   out_decomposition_by_node.csv          step 1 for every technology
#   out_decomposition_by_sector_EUR.csv    step 1 summarised by sector (Europe)
#   out_market_demand_attribution.csv      step 2: contribution of each consumer
#   out_error_origins_EUR.csv              step 3: origin of each European technology
#   out_error_origins_by_sector_EUR.csv    step 3 summarised by sector
# =============================================================================
write_csv(decomp,             file.path(base_dir, "out_decomposition_by_node.csv"))
write_csv(decomp_sector,      file.path(base_dir, "out_decomposition_by_sector_EUR.csv"))
write_csv(market_attribution, file.path(base_dir, "out_market_demand_attribution.csv"))
write_csv(origin_eur %>% select(node_id, region, sector, subsector, technology, flow_ref, e_total,
                                e_market, e_local, o_coef, o_final, o_other, origin, origin_type, loop_id),
          file.path(base_dir, "out_error_origins_EUR.csv"))
write_csv(origin_by_sector,   file.path(base_dir, "out_error_origins_by_sector_EUR.csv"))
