###############################################################################
# Network analysis protocol: attitudes towards drug policy
#
# How to run: open this file in RStudio, change work_dir in Step 0,
# select everything (Ctrl+A, on Mac Cmd+A) and press Run (Ctrl+Enter).
# After restarting R, always run Step 0 again first.
# All item choices are made in the node registry (Excel file), not here.
# network_protocol_steps.docx explains each step.
###############################################################################


#### Step 0. Settings #########################################################

# The only line you need to change: the folder with the data and registry.
# Paste the path from File Explorer between r"( and )". Backslashes are fine.
work_dir      <- r"(C:\Users\timov\Desktop\Utrecht\Drugs\attitude onderzoek\Qualtrics\sascha)"

run_id        <- "run04_p12"      # runNN_<data>: p1, p2, p12 or main
data_file     <- "pilots_joined.csv"
registry_file <- "node_registry_pilots.xlsx"

# Which respondents to use. Pilots: both waves. Main study: set both to NULL.
subset_var    <- "pilot"
subset_values <- c(1, 2)

# Speed check (step 1). Set duration_var to NULL if there is no duration column.
duration_var     <- "duration_min"
speeder_cut      <- 1/3     # flag respondents faster than this share of the median time
exclude_speeders <- FALSE   # FALSE: keep them in the main analysis

# Item screening (step 2)
min_endorse  <- 0.10        # binary items endorsed by fewer than 10% are dropped
redundancy_r <- 0.50        # item pairs with |r| at or above this are flagged

# Policy composites (step 3)
alpha_min <- 0.80           # minimum Cronbach's alpha to average sliders into one node

# Network estimation (steps 4 and 5)
ebic_gamma <- 0.25
edge_rule  <- "AND"
seed       <- 2026

# Bootstrap (step 6)
n_boot      <- 200          # samples for edge intervals
n_boot_case <- 20           # samples per share of dropped cases (main study: 50)
n_cores     <- max(1, parallel::detectCores() - 1)   # run bootstraps in parallel

# Packages for the whole protocol. Missing ones are installed once.
packages <- c("readxl", "huge", "psych", "mgm", "qgraph", "bootnet")
missing_packages <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) install.packages(missing_packages)
invisible(lapply(packages, library, character.only = TRUE))

# Working folder and output folder
setwd(work_dir)
out_dir <- file.path("output", "network", run_id)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# File names follow <run_id>_sNN_<content>.<ext>
out_file <- function(step, content, ext) {
  file.path(out_dir, sprintf("%s_s%02d_%s.%s", run_id, step, content, ext))
}

# Save the settings as a text file
setting_names <- c("run_id", "data_file", "registry_file", "subset_var",
                   "subset_values", "duration_var", "speeder_cut",
                   "exclude_speeders", "min_endorse", "redundancy_r",
                   "alpha_min", "ebic_gamma", "edge_rule", "seed",
                   "n_boot", "n_boot_case", "n_cores")
setting_values <- sapply(setting_names, function(x) {
  value <- get(x)
  if (is.null(value)) "NULL" else paste(value, collapse = ", ")
})
writeLines(c(paste("Date:", Sys.time()),
             paste0(setting_names, ": ", setting_values)),
           file.path(out_dir, paste0(run_id, "_settings.txt")))

set.seed(seed)
message("Step 0 done: settings saved in ", out_dir)


#### Step 1. Load and check the data ##########################################

## 1a. Read the data and the node registry ------------------------------------
dat_raw  <- read.csv(data_file)
registry <- as.data.frame(read_excel(registry_file, sheet = "registry"))



# The registry must have these columns and allowed values
needed_cols <- c("variable", "label", "block", "type", "include",
                 "composite", "binarise_at")
stopifnot(all(needed_cols %in% names(registry)))
stopifnot(all(registry$type %in% c("continuous", "ordinal", "binary")))
stopifnot(all(registry$include %in% c(0, 1)))

# Keep the items marked include = 1
nodes_reg <- registry[registry$include == 1, ]
stopifnot(!anyDuplicated(nodes_reg$label))

# Every selected item must exist in the data
not_found <- setdiff(nodes_reg$variable, names(dat_raw))
if (length(not_found) > 0) {
  stop("These registry items are not in the data: ",
       paste(not_found, collapse = ", "))
}
print(table(block = nodes_reg$block))

## 1b. Select respondents ------------------------------------------------------
dat <- dat_raw
if (!is.null(subset_var)) {
  dat <- dat[dat[[subset_var]] %in% subset_values, ]
}
n_selected <- nrow(dat)

## 1c. Missing values per item -------------------------------------------------
# Items missing for many respondents were probably not asked of everyone.
# They would remove whole groups in 1e, so the script stops.
missing_tab <- data.frame(
  variable      = nodes_reg$variable,
  label         = nodes_reg$label,
  block         = nodes_reg$block,
  n_missing     = colSums(is.na(dat[nodes_reg$variable])),
  share_missing = round(colMeans(is.na(dat[nodes_reg$variable])), 3),
  row.names     = NULL
)
write.csv(missing_tab, out_file(1, "missing", "csv"), row.names = FALSE)
print(missing_tab[missing_tab$n_missing > 0, ])

too_many <- missing_tab$label[missing_tab$share_missing > 0.20]
if (length(too_many) > 0) {
  stop("More than 20% missing for: ", paste(too_many, collapse = ", "),
       ". Set include to 0 in the registry or change subset_values.")
}

## 1d. Flag very fast respondents ----------------------------------------------
dat$speeder <- FALSE
if (!is.null(duration_var)) {
  median_time <- median(dat[[duration_var]], na.rm = TRUE)
  time_limit  <- speeder_cut * median_time
  dat$speeder <- !is.na(dat[[duration_var]]) & dat[[duration_var]] < time_limit
  message("Median time ", round(median_time, 1), " min, limit ",
          round(time_limit, 1), " min, ", sum(dat$speeder), " flagged")
}

## 1e. Remove incomplete cases and save the sample -----------------------------
complete <- complete.cases(dat[nodes_reg$variable])
dat <- dat[complete, ]

n_speeders <- sum(dat$speeder)
if (exclude_speeders) dat <- dat[!dat$speeder, ]

sample_tab <- data.frame(
  stage = c("selected", "incomplete removed", "speeders flagged",
            "speeders removed", "final sample"),
  n     = c(n_selected, sum(!complete), n_speeders,
            ifelse(exclude_speeders, n_speeders, 0), nrow(dat))
)
write.csv(sample_tab, out_file(1, "sample", "csv"), row.names = FALSE)
print(sample_tab)
if (!is.null(subset_var)) print(table(dat[[subset_var]]))

stopifnot(nrow(dat) > 0)
message("Step 1 done: ", nrow(dat), " respondents and ",
        nrow(nodes_reg), " registry items")


#### Step 2. Prepare and screen the items #####################################

## 2a. Make the node data ------------------------------------------------------
# One column per included item, named by its label.
# Binary items are coded 0/1 using the cut-off in binarise_at.
nodes_dat <- dat[nodes_reg$variable]
names(nodes_dat) <- nodes_reg$label

for (i in which(nodes_reg$type == "binary")) {
  lab <- nodes_reg$label[i]
  cut <- nodes_reg$binarise_at[i]
  if (!is.na(cut)) nodes_dat[[lab]] <- as.integer(nodes_dat[[lab]] >= cut)
  if (!all(nodes_dat[[lab]] %in% c(0, 1))) {
    stop(lab, " is binary but not coded 0/1. Fill in binarise_at in the registry.")
  }
}

## 2b. Drop binary items that almost nobody (or almost everybody) endorses -----
# The group node is never dropped.
bin_reg <- nodes_reg[nodes_reg$type == "binary" & nodes_reg$block != "group", ]
endorse_tab <- data.frame(
  label     = bin_reg$label,
  block     = bin_reg$block,
  share_yes = round(colMeans(nodes_dat[bin_reg$label]), 3),
  row.names = NULL
)
endorse_tab$kept <- endorse_tab$share_yes >= min_endorse &
                    endorse_tab$share_yes <= 1 - min_endorse
write.csv(endorse_tab, out_file(2, "endorsement", "csv"), row.names = FALSE)
print(endorse_tab)

dropped <- endorse_tab$label[!endorse_tab$kept]
nodes_reg <- nodes_reg[!nodes_reg$label %in% dropped, ]
nodes_dat <- nodes_dat[nodes_reg$label]
if (length(dropped) > 0) message("Dropped: ", paste(dropped, collapse = ", "))

## 2c. Flag item pairs that may measure the same thing -------------------------
# Spearman correlations between the attitude items (not policy, not group).
# Policy sliders are checked in step 3; strong item-policy links are what
# we want to find, so they are not redundancy.
# Pairs at or above redundancy_r are only flagged; deciding is up to us.
screen_labels <- nodes_reg$label[!nodes_reg$block %in% c("policy", "group")]
cor_mat <- cor(nodes_dat[screen_labels], method = "spearman")
write.csv(round(cor_mat, 2), out_file(2, "correlations", "csv"))

high <- which(abs(cor_mat) >= redundancy_r & upper.tri(cor_mat), arr.ind = TRUE)
block_of <- setNames(nodes_reg$block, nodes_reg$label)
comp_of  <- setNames(nodes_reg$composite, nodes_reg$label)
pairs_tab <- data.frame(
  item_1  = rownames(cor_mat)[high[, 1]],
  item_2  = colnames(cor_mat)[high[, 2]],
  r       = round(cor_mat[high], 2)
)
pairs_tab$block_1 <- block_of[pairs_tab$item_1]
pairs_tab$block_2 <- block_of[pairs_tab$item_2]
# Pairs within the same composite are expected to correlate highly
pairs_tab$same_composite <- !is.na(comp_of[pairs_tab$item_1]) &
                            comp_of[pairs_tab$item_1] %in% comp_of[pairs_tab$item_2]
pairs_tab <- pairs_tab[order(-abs(pairs_tab$r)), ]
write.csv(pairs_tab, out_file(2, "redundant_pairs", "csv"), row.names = FALSE)
print(pairs_tab, row.names = FALSE)

message("Step 2 done: ", ncol(nodes_dat), " items left, ",
        length(dropped), " dropped, ", sum(!pairs_tab$same_composite),
        " pairs flagged outside composites")


#### Step 3. Composites and policy nodes ######################################

## 3a. Average items into a composite if they hang together --------------------
# Items with the same name in the registry column composite are averaged into
# one node, but only if Cronbach's alpha is at least alpha_min.
# Otherwise they stay as separate nodes.
# psych::alpha is written out in full because ggplot2 also has an alpha().
comp_names <- unique(nodes_reg$composite[!is.na(nodes_reg$composite) &
                                         nodes_reg$composite != ""])
alpha_tab <- data.frame()

for (comp in comp_names) {
  members <- nodes_reg$label[nodes_reg$composite %in% comp]
  # suppressMessages hides a harmless note that psych prints for sliders
  a <- suppressMessages(
    psych::alpha(nodes_dat[members], warnings = FALSE)$total$raw_alpha)
  formed <- a >= alpha_min
  alpha_tab <- rbind(alpha_tab, data.frame(
    composite = comp, items = paste(members, collapse = ", "),
    alpha = round(a, 2), formed = formed))

  if (formed) {
    member_rows <- nodes_reg[nodes_reg$label %in% members, ]
    nodes_dat[[comp]] <- rowMeans(nodes_dat[members])
    nodes_dat <- nodes_dat[setdiff(names(nodes_dat), members)]
    new_row <- member_rows[1, ]
    new_row$variable  <- paste(member_rows$variable, collapse = " + ")
    new_row$label     <- comp
    new_row$type      <- "continuous"
    new_row$composite <- NA
    nodes_reg <- rbind(nodes_reg[!nodes_reg$label %in% members, ], new_row)
  } else {
    message("Composite ", comp, " not formed (alpha ", round(a, 2),
            "); its items stay as separate nodes")
  }
}
nodes_dat <- nodes_dat[nodes_reg$label]
write.csv(alpha_tab, out_file(3, "composites", "csv"), row.names = FALSE)
print(alpha_tab, row.names = FALSE)

## 3b. Transform the policy sliders --------------------------------------------
# The sliders are skewed and pile up at the ends of the scale.
# The nonparanormal transformation replaces each value by its rank on a
# normal scale, so the model can treat the sliders as continuous.
policy_labels <- nodes_reg$label[nodes_reg$block == "policy"]
policy_before <- nodes_dat[policy_labels]

nodes_dat[policy_labels] <- huge::huge.npn(as.matrix(policy_before),
                                           verbose = FALSE)

policy_tab <- data.frame(
  node        = policy_labels,
  mean_raw    = round(colMeans(policy_before), 1),
  sd_raw      = round(apply(policy_before, 2, sd), 1),
  skew_raw    = round(psych::skew(policy_before), 2),
  skew_after  = round(psych::skew(nodes_dat[policy_labels]), 2),
  row.names   = NULL
)
write.csv(policy_tab, out_file(3, "policy_nodes", "csv"), row.names = FALSE)
print(policy_tab, row.names = FALSE)

stopifnot(!anyNA(nodes_dat))
message("Step 3 done: ", ncol(nodes_dat), " nodes, of which ",
        length(policy_labels), " policy nodes")


#### Step 4. Estimate the network #############################################

## 4a. Variable types for the model --------------------------------------------
# Binary items: categorical with 2 levels ("c").
# Continuous and ordinal items: Gaussian ("g").
node_type  <- ifelse(nodes_reg$type == "binary", "c", "g")
node_level <- ifelse(nodes_reg$type == "binary", 2, 1)

## 4b. Fit the mixed graphical model -------------------------------------------
fit <- mgm(data       = as.matrix(nodes_dat),
           type       = node_type,
           level      = node_level,
           lambdaSel  = "EBIC",
           lambdaGam  = ebic_gamma,
           ruleReg    = edge_rule,
           binarySign = TRUE,
           k          = 2,
           pbar       = FALSE,
           signInfo   = FALSE)
saveRDS(fit, out_file(4, "fit", "rds"))

## 4c. Signed edge weights -----------------------------------------------------
W <- fit$pairwise$wadj * fit$pairwise$signs
W[is.na(W)] <- 0
dimnames(W) <- list(nodes_reg$label, nodes_reg$label)
if (any(fit$pairwise$wadj != 0 & is.na(fit$pairwise$signs))) {
  warning("Some edges have no sign; they are shown as 0 in W")
}
write.csv(round(W, 3), out_file(4, "weights", "csv"))

## 4d. Edge list and edges with the policy nodes -------------------------------
block_of <- setNames(nodes_reg$block, nodes_reg$label)   # now includes composites
idx <- which(W != 0 & upper.tri(W), arr.ind = TRUE)
edge_tab <- data.frame(
  node_1 = rownames(W)[idx[, 1]],
  node_2 = colnames(W)[idx[, 2]],
  weight = round(W[idx], 3)
)
edge_tab$block_1 <- block_of[edge_tab$node_1]
edge_tab$block_2 <- block_of[edge_tab$node_2]
edge_tab <- edge_tab[order(-abs(edge_tab$weight)), ]
write.csv(edge_tab, out_file(4, "edges", "csv"), row.names = FALSE)

policy_edges <- edge_tab[edge_tab$block_1 == "policy" |
                         edge_tab$block_2 == "policy", ]
write.csv(policy_edges, out_file(4, "policy_edges", "csv"), row.names = FALSE)
print(policy_edges, row.names = FALSE)

n_nodes  <- ncol(W)
n_edges  <- nrow(edge_tab)
isolated <- rownames(W)[rowSums(W != 0) == 0]
message(n_edges, " of ", n_nodes * (n_nodes - 1) / 2, " possible edges; ",
        "isolated nodes: ", ifelse(length(isolated) == 0, "none",
                                   paste(isolated, collapse = ", ")))

## 4e. Predictability: how well each node is explained by its neighbours ------
# R2 for continuous nodes; nCC for binary nodes (accuracy beyond the
# most common answer, 0 = no better than guessing the most common answer).
pred <- predict(fit, as.matrix(nodes_dat), errorCon = "R2", errorCat = "nCC")
pred_tab <- data.frame(node  = nodes_reg$label,
                       block = nodes_reg$block,
                       type  = nodes_reg$type,
                       R2    = round(pred$errors$R2, 2),
                       nCC   = round(pred$errors$nCC, 2))
pred_tab$predictability <- ifelse(nodes_reg$type == "binary",
                                  pred_tab$nCC, pred_tab$R2)
write.csv(pred_tab, out_file(4, "predictability", "csv"), row.names = FALSE)
print(pred_tab[pred_tab$block == "policy", ], row.names = FALSE)

## 4f. Plot ---------------------------------------------------------------------
# Blue edges are positive, red edges negative; thicker means stronger.
# The ring around each node shows its predictability.
plot_net <- function() {
  qgraph(W,
         layout     = "spring",
         groups     = nodes_reg$block,
         labels     = nodes_reg$label,
         pie        = pmax(pred_tab$predictability, 0),
         theme      = "colorblind",
         vsize      = 8,
         label.scale.equal = TRUE,   # same text size for all labels
         legend     = TRUE,
         legend.cex = 0.4,
         title      = paste(run_id, "main network"))
}
set.seed(seed)
pdf(out_file(4, "network", "pdf"), width = 10, height = 7)
plot_net()
invisible(dev.off())
set.seed(seed)
plot_net()   # same plot in the RStudio plot window

message("Step 4 done: ", n_edges, " edges, ", nrow(policy_edges),
        " involving policy")


#### Step 5. Check the effect of the tuning settings ##########################

## 5a. Estimate the network under five settings --------------------------------
# The main setting from step 4, two less strict EBIC settings, the OR rule
# and cross-validation (CV). If speeders were flagged in step 1, the main
# setting is also run without them.
signed_W <- function(f) {
  W_s <- f$pairwise$wadj * f$pairwise$signs
  W_s[is.na(W_s)] <- 0
  dimnames(W_s) <- list(nodes_reg$label, nodes_reg$label)
  W_s
}

fit_net <- function(data, sel, gamma, rule) {
  set.seed(seed)   # CV splits the data at random
  mgm(data = as.matrix(data), type = node_type, level = node_level,
      lambdaSel = sel, lambdaGam = gamma, lambdaFolds = 10,
      ruleReg = rule, binarySign = TRUE, k = 2,
      pbar = FALSE, signInfo = FALSE)
}

grid <- data.frame(
  sel   = c("EBIC",     "EBIC", "EBIC", "EBIC", "CV"),
  gamma = c(ebic_gamma, ebic_gamma, 0,   0,     ebic_gamma),
  rule  = c(edge_rule,  "OR",   "AND",  "OR",   "AND")
)
grid$setting <- ifelse(grid$sel == "CV", paste("CV", grid$rule),
                       paste0("EBIC ", grid$gamma, " ", grid$rule))
grid$setting[1] <- paste(grid$setting[1], "(main)")
grid$data <- "all"
if (any(dat$speeder)) {
  grid <- rbind(grid, data.frame(sel = "EBIC", gamma = ebic_gamma,
                                 rule = edge_rule,
                                 setting = "main without speeders",
                                 data = "no speeders"))
}

W_list <- list()
overview <- data.frame()
for (s in seq_len(nrow(grid))) {
  d_s <- if (grid$data[s] == "all") nodes_dat else nodes_dat[!dat$speeder, ]
  f_s <- fit_net(d_s, grid$sel[s], grid$gamma[s], grid$rule[s])
  W_s <- signed_W(f_s)
  W_list[[grid$setting[s]]] <- W_s
  p_s <- predict(f_s, as.matrix(d_s), errorCon = "R2", errorCat = "nCC")
  overview <- rbind(overview, data.frame(
    setting  = grid$setting[s],
    n        = nrow(d_s),
    edges    = sum(W_s[upper.tri(W_s)] != 0),
    isolated = sum(rowSums(W_s != 0) == 0),
    t(setNames(round(p_s$errors$R2[nodes_reg$block == "policy"], 2),
               paste0("R2_", policy_labels)))
  ))
}
write.csv(overview, out_file(5, "overview", "csv"), row.names = FALSE)
print(overview, row.names = FALSE)

## 5b. Compare the edges across settings ---------------------------------------
# One row per edge found in at least one setting, one column per setting.
any_edge <- Reduce(`|`, lapply(W_list, function(x) x != 0)) & upper.tri(W)
idx_all  <- which(any_edge, arr.ind = TRUE)
edge_comp <- data.frame(node_1 = rownames(W)[idx_all[, 1]],
                        node_2 = colnames(W)[idx_all[, 2]])
for (s in names(W_list)) edge_comp[[s]] <- round(W_list[[s]][idx_all], 3)
weights_only <- as.matrix(edge_comp[names(W_list)])
edge_comp$in_main <- weights_only[, 1] != 0
edge_comp$in_all  <- rowSums(weights_only != 0) == ncol(weights_only)
edge_comp <- edge_comp[order(-abs(weights_only[, 1]), -rowSums(weights_only != 0)), ]
write.csv(edge_comp, out_file(5, "edge_comparison", "csv"), row.names = FALSE)

policy_comp <- edge_comp[block_of[edge_comp$node_1] == "policy" |
                         block_of[edge_comp$node_2] == "policy", ]
write.csv(policy_comp, out_file(5, "policy_edge_comparison", "csv"),
          row.names = FALSE)
print(policy_comp, row.names = FALSE)

## 5c. Plot the main and the least strict network side by side -----------------
# Both use the layout of the main network and the same scale for edge width,
# so they can be compared directly.
main_layout <- qgraph(W, layout = "spring", DoNotPlot = TRUE)$layout
lenient <- names(W_list)[which.max(overview$edges)]
max_w <- max(abs(W_list[[1]]), abs(W_list[[lenient]]))
plot_pair <- function() {
  par(mfrow = c(1, 2))
  for (s in c(names(W_list)[1], lenient)) {
    qgraph(W_list[[s]], layout = main_layout, groups = nodes_reg$block,
           labels = nodes_reg$label, theme = "colorblind", vsize = 8,
           label.scale.equal = TRUE, maximum = max_w,
           legend = FALSE, title = s)
  }
  par(mfrow = c(1, 1))
}
pdf(out_file(5, "main_vs_lenient", "pdf"), width = 14, height = 7)
plot_pair()
invisible(dev.off())
plot_pair()

message("Step 5 done: ", sum(edge_comp$in_main & edge_comp$in_all), " of ",
        sum(edge_comp$in_main), " main edges found under every setting")


#### Step 6. Bootstrap: accuracy of edges and stability of centrality #########
# This step takes a while (roughly 10 to 30 minutes). A progress bar is shown.

## 6a. Set up the main network in bootnet --------------------------------------
# Same model and settings as step 4; the check below confirms this.
net <- estimateNetwork(nodes_dat, default = "mgm",
                       type = node_type, level = node_level,
                       tuning = ebic_gamma, criterion = "EBIC",
                       rule = edge_rule, binarySign = TRUE, verbose = FALSE)
stopifnot(isTRUE(all.equal(unname(net$graph), unname(W), tolerance = 1e-6)))

## 6b. Edge accuracy: resample respondents with replacement --------------------
set.seed(seed)
boot_edges <- bootnet(net, nBoots = n_boot, type = "nonparametric",
                      statistics = "edge", nCores = n_cores)
saveRDS(boot_edges, out_file(6, "boot_edges", "rds"))

# For each edge: weight in the data, 95% bootstrap interval, and the share
# of bootstrap samples in which the edge was estimated (not zero).
edge_ci <- summary(boot_edges, statistics = "edge")
edge_ci <- data.frame(node_1    = edge_ci$node1,
                      node_2    = edge_ci$node2,
                      weight    = round(edge_ci$sample, 3),
                      ci_lower  = round(edge_ci$q2.5, 3),
                      ci_upper  = round(edge_ci$q97.5, 3),
                      inclusion = round(1 - edge_ci$prop0, 2))
edge_ci$block_1 <- block_of[edge_ci$node_1]
edge_ci$block_2 <- block_of[edge_ci$node_2]
edge_ci <- edge_ci[order(-abs(edge_ci$weight), -edge_ci$inclusion), ]
write.csv(edge_ci, out_file(6, "edge_ci", "csv"), row.names = FALSE)

# Edges in the main network, and policy edges found in at least 50% of samples
print(edge_ci[edge_ci$weight != 0, ], row.names = FALSE)
print(edge_ci[(edge_ci$block_1 == "policy" | edge_ci$block_2 == "policy") &
              edge_ci$inclusion >= 0.5, ], row.names = FALSE)

pdf(out_file(6, "edge_ci", "pdf"), width = 8, height = 14)
print(plot(boot_edges, labels = FALSE, order = "sample"))
invisible(dev.off())

## 6c. Centrality: strength and expected influence ------------------------------
# Strength: sum of absolute edge weights of a node.
# Expected influence: sum of signed edge weights (negative edges subtract).
# The group node only absorbs differences between samples, so its edges are
# left out of the centrality of the other nodes, and it is not ranked itself.
substantive <- nodes_reg$label[nodes_reg$block != "group"]
centrality_from <- function(Wm) {
  Wm <- Wm[substantive, substantive]
  data.frame(node = substantive,
             strength = colSums(abs(Wm)),
             expected_influence = colSums(Wm),
             row.names = NULL)
}
centrality <- centrality_from(W)
centrality$block <- block_of[centrality$node]
centrality[2:3] <- round(centrality[2:3], 3)
centrality <- centrality[order(-centrality$expected_influence),
                         c("node", "block", "strength", "expected_influence")]
write.csv(centrality, out_file(6, "centrality", "csv"), row.names = FALSE)
print(centrality, row.names = FALSE)

## 6d. Stability of centrality: drop growing shares of respondents -------------
# The network is re-estimated on subsamples keeping 95% down to 25% of the
# respondents (10 levels, about n_boot_case samples per level).
set.seed(seed)
boot_case <- bootnet(net, nBoots = n_boot_case * 10, type = "case",
                     caseMin = 0.05, caseMax = 0.75, caseN = 10,
                     statistics = "edge", nCores = n_cores)
saveRDS(boot_case, out_file(6, "boot_case", "rds"))

# CS-coefficient: the largest share of respondents that can be dropped while
# the centrality order still correlates at least 0.7 with the original
# in 95% of samples. 0.25 is the minimum, 0.5 or more is preferred.
# Centrality is recomputed in every sample from the edges, without the group node.
edges_to_W <- function(tab) {
  Wm <- matrix(0, length(nodes_reg$label), length(nodes_reg$label),
               dimnames = list(nodes_reg$label, nodes_reg$label))
  Wm[cbind(tab$node1, tab$node2)] <- tab$value
  Wm[cbind(tab$node2, tab$node1)] <- tab$value
  Wm
}
case_tab <- do.call(rbind, lapply(
  split(boot_case$bootTable[boot_case$bootTable$type == "edge", ],
        boot_case$bootTable$name[boot_case$bootTable$type == "edge"]),
  function(x) {
    cen <- centrality_from(edges_to_W(x))
    data.frame(drop = round(1 - x$nPerson[1] / nrow(nodes_dat), 2),
               r_strength = cor(cen$strength, centrality_from(W)$strength),
               r_ei = cor(cen$expected_influence,
                          centrality_from(W)$expected_influence))
  }))
cs_coef <- function(r, drop, r_min = 0.7, share = 0.95) {
  ok <- tapply(r > r_min, drop, mean, na.rm = TRUE)
  passed <- as.numeric(names(ok))[ok >= share]
  if (length(passed) == 0) 0 else max(passed)
}
cs_tab <- data.frame(
  statistic = c("strength", "expected influence"),
  CS        = c(cs_coef(case_tab$r_strength, case_tab$drop),
                cs_coef(case_tab$r_ei, case_tab$drop))
)
write.csv(case_tab, out_file(6, "case_drop", "csv"), row.names = FALSE)
write.csv(cs_tab, out_file(6, "cs_coefficients", "csv"), row.names = FALSE)
print(cs_tab, row.names = FALSE)

# Plot: average correlation with the original order per share dropped
case_mean <- aggregate(cbind(r_strength, r_ei) ~ drop, data = case_tab, FUN = mean)
plot_case <- function() {
  matplot(case_mean$drop, case_mean[, 2:3], type = "b", pch = 16, lty = 1,
          col = c("black", "grey50"), ylim = c(0, 1),
          xlab = "Share of respondents dropped",
          ylab = "Mean correlation with original centrality")
  abline(h = 0.7, lty = 2)
  legend("bottomleft", c("strength", "expected influence"),
         col = c("black", "grey50"), pch = 16, bty = "n")
}
pdf(out_file(6, "case_drop", "pdf"), width = 7, height = 5)
plot_case()
invisible(dev.off())
plot_case()

message("Step 6 done: CS strength ", cs_tab$CS[1],
        ", CS expected influence ", cs_tab$CS[2])


#### Step 7. Summary of the run ###############################################

## 7a. Key results in one text file ---------------------------------------------
summary_lines <- c(
  paste("Run:", run_id, "  Date:", Sys.time()),
  paste("Respondents:", nrow(nodes_dat), "  Nodes:", ncol(nodes_dat)),
  paste("Items dropped as rare (step 2):",
        ifelse(length(dropped) == 0, "none", paste(dropped, collapse = ", "))),
  paste("Item pairs flagged as possibly redundant (step 2):",
        sum(!pairs_tab$same_composite)),
  paste("Composites formed (step 3):",
        ifelse(nrow(alpha_tab) == 0, "none",
               paste0(alpha_tab$composite, " (alpha ", alpha_tab$alpha, ", ",
                      ifelse(alpha_tab$formed, "formed", "not formed"), ")",
                      collapse = "; "))),
  paste("Edges in main network (step 4):", n_edges, "of",
        n_nodes * (n_nodes - 1) / 2),
  paste("Main edges found under every tuning setting (step 5):",
        sum(edge_comp$in_main & edge_comp$in_all), "of", sum(edge_comp$in_main)),
  paste("CS strength:", cs_tab$CS[1], "  CS expected influence:", cs_tab$CS[2],
        ifelse(max(cs_tab$CS) < 0.25, "(below 0.25: do not interpret centrality)", "")),
  "",
  "Policy predictability (R2, step 4):",
  paste0("  ", pred_tab$node[pred_tab$block == "policy"], ": ",
         pred_tab$R2[pred_tab$block == "policy"]),
  "",
  "Edges between attitudes and policy (step 4, with bootstrap inclusion from step 6):"
)
att_policy <- edge_ci[edge_ci$weight != 0 &
                      xor(edge_ci$block_1 == "policy", edge_ci$block_2 == "policy"), ]
summary_lines <- c(summary_lines,
  if (nrow(att_policy) == 0) "  none" else
  paste0("  ", att_policy$node_1, " - ", att_policy$node_2,
         ": weight ", att_policy$weight, ", inclusion ", att_policy$inclusion))
writeLines(summary_lines, file.path(out_dir, paste0(run_id, "_summary.txt")))
cat(summary_lines, sep = "\n")

## 7b. R and package versions ---------------------------------------------------
writeLines(capture.output(sessionInfo()),
           file.path(out_dir, paste0(run_id, "_sessionInfo.txt")))

message("Step 7 done: summary and session info saved in ", out_dir)
