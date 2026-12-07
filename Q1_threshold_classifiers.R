# =====================================================================
# Q1: threshold classifiers  s(x, y) > T
#   Classifier A: left-left pairs, different years
#   Classifier B: right-left pairs, different years
# No training stage: every eligible pair is evaluated.
#
# Needs these data frames already loaded in R:
#   annotations  (160 x 4)   image id, identity, orientation, year
#   features     (160 x 1540) 4 extra columns + 1536 feature values
#   (bbox is not needed for this task)
# =====================================================================
library(tidyverse)

# ---------------------------------------------------------------------
# 0. INSPECT FIRST - run these lines and look at the output
# ---------------------------------------------------------------------
glimpse(annotations)
head(annotations)
names(features)[1:8]          # which are the 4 non-feature columns?
tail(names(features), 4)
dim(features)                 # expect 160 x 1540

# ---------------------------------------------------------------------
# 1. CONFIG - EDIT after looking at the output above
# ---------------------------------------------------------------------
# Columns of `annotations` (default: first four, in this order)
ann_id       <- names(annotations)[1]   # image id
ann_identity <- names(annotations)[2]   # turtle identity
ann_side     <- names(annotations)[3]   # orientation: left / right
ann_year     <- names(annotations)[4]   # year (or a date such as 2018-07-12)

# Column of `features` holding the image id (must match ann_id values)
feat_id_col <- names(features)[1]

# The 1536 feature columns. Default: the LAST 1536 columns of `features`
# (the 4 extra columns are assumed to be at the front). If they are
# elsewhere, set feat_cols by name instead.
feat_cols <- tail(names(features), 1536)

# ---------------------------------------------------------------------
# 2. METADATA AND FEATURE MATRIX, ALIGNED BY IMAGE ID
# ---------------------------------------------------------------------
side_raw <- tolower(trimws(as.character(annotations[[ann_side]])))
side <- case_when(startsWith(side_raw, "l") ~ "left",    # left, Left, L
                  startsWith(side_raw, "r") ~ "right",   # right, Right, R
                  TRUE ~ NA_character_)

year_raw <- annotations[[ann_year]]
year <- if (inherits(year_raw, "Date")) {
  as.integer(format(year_raw, "%Y"))
} else {
  suppressWarnings(as.integer(substr(trimws(as.character(year_raw)), 1, 4)))
}

meta <- tibble(
  image_id = as.character(annotations[[ann_id]]),
  identity = as.character(annotations[[ann_identity]]),
  side     = side,
  year     = year
)
stopifnot("side has values other than left/right" = !anyNA(meta$side),
          "year could not be read (check ann_year)" = !anyNA(meta$year),
          "year values look wrong"                  = all(meta$year > 1990 & meta$year < 2100),
          "duplicate image ids in annotations"      = !anyDuplicated(meta$image_id))

stopifnot("some feature columns are not numeric" =
            all(vapply(features[feat_cols], is.numeric, logical(1))))
feat_mat <- as.matrix(features[, feat_cols])
rownames(feat_mat) <- as.character(features[[feat_id_col]])
stopifnot("expected 1536 feature columns" = ncol(feat_mat) == 1536,
          "missing values in features"     = !anyNA(feat_mat),
          "image ids in annotations not found in features" =
            all(meta$image_id %in% rownames(feat_mat)))

feat_mat <- feat_mat[meta$image_id, , drop = FALSE]   # same order as meta
meta$row <- seq_len(nrow(meta))

print(table(meta$side, meta$year))   # e.g. 40 images per side per year
print(table(table(meta$identity)))   # expect every identity has 4 images

# ---------------------------------------------------------------------
# 3. COSINE SIMILARITY MATRIX
# ---------------------------------------------------------------------
F_norm <- feat_mat / sqrt(rowSums(feat_mat^2))
S <- F_norm %*% t(F_norm)             # S[i, j] = cosine similarity of images i, j
stopifnot(max(abs(diag(S) - 1)) < 1e-8)

# ---------------------------------------------------------------------
# 4. ELIGIBLE PAIRS
# ---------------------------------------------------------------------
add_info <- function(p) {
  p %>% mutate(
    image_a = meta$image_id[a], image_b = meta$image_id[b],
    id_a    = meta$identity[a], id_b    = meta$identity[b],
    year_a  = meta$year[a],     year_b  = meta$year[b],
    label   = as.integer(id_a == id_b),     # 1 = same turtle, 0 = different
    sim     = S[cbind(a, b)]
  )
}

left_rows  <- meta$row[meta$side == "left"]
right_rows <- meta$row[meta$side == "right"]

# Left-left: UNORDERED pairs (each pair once; cosine is symmetric),
# different years. a < b removes self-pairs and duplicate orderings.
ll_idx <- t(combn(left_rows, 2))
ll_pairs <- tibble(a = ll_idx[, 1], b = ll_idx[, 2]) %>%
  add_info() %>%
  filter(year_a != year_b)

# Right-left: right image (a) vs left image (b), different years.
# The two sets are disjoint, so there are no duplicates or self-pairs.
rl_pairs <- expand_grid(a = right_rows, b = left_rows) %>%
  add_info() %>%
  filter(year_a != year_b)

# Sanity checks
stopifnot(all(ll_pairs$a < ll_pairs$b),
          !anyDuplicated(ll_pairs[c("a", "b")]),
          !anyDuplicated(rl_pairs[c("a", "b")]),
          all(ll_pairs$year_a != ll_pairs$year_b),
          all(rl_pairs$year_a != rl_pairs$year_b),
          all(meta$side[ll_pairs$a] == "left", meta$side[ll_pairs$b] == "left"),
          all(meta$side[rl_pairs$a] == "right", meta$side[rl_pairs$b] == "left"))

pair_summary <- tibble(
  classifier = c("Left-Left", "Right-Left"),
  n_pairs    = c(nrow(ll_pairs), nrow(rl_pairs)),
  n_positive = c(sum(ll_pairs$label), sum(rl_pairs$label)),
  n_negative = c(sum(ll_pairs$label == 0), sum(rl_pairs$label == 0))
) %>% mutate(prevalence = n_positive / n_pairs)
print(pair_summary)

# ---------------------------------------------------------------------
# 5. THRESHOLD CLASSIFIER: predict "same" (1) if s > T
# ---------------------------------------------------------------------
metrics_from_counts <- function(thr, TP, FP, TN, FN) {
  sens <- TP / (TP + FN)
  spec <- TN / (TN + FP)
  prec <- ifelse(TP + FP == 0, NA_real_, TP / (TP + FP))
  tibble(threshold = thr, TP = TP, FP = FP, TN = TN, FN = FN,
         sensitivity = sens, specificity = spec, precision = prec,
         F1 = ifelse(is.na(prec) | prec + sens == 0, NA_real_,
                     2 * prec * sens / (prec + sens)),
         accuracy = (TP + TN) / (TP + TN + FP + FN),
         balanced_accuracy = (sens + spec) / 2)
}

# Metrics at ONE threshold
evaluate_at <- function(sim, label, thr) {
  pred <- sim > thr
  metrics_from_counts(thr,
                      TP = sum(pred & label == 1),  FP = sum(pred & label == 0),
                      TN = sum(!pred & label == 0), FN = sum(!pred & label == 1))
}

# Metrics at EVERY meaningful threshold (exact: midpoints between consecutive
# distinct similarity values, plus "predict all same" and "predict none")
threshold_table <- function(sim, label) {
  s   <- sort(unique(sim))
  thr <- c(-Inf, (s[-1] + s[-length(s)]) / 2, max(s))
  pos <- sort(sim[label == 1]); neg <- sort(sim[label == 0])
  P <- length(pos); N <- length(neg)
  # findInterval(thr, v) = number of values in v that are <= thr
  TP <- P - findInterval(thr, pos)      # positives with sim > thr
  FP <- N - findInterval(thr, neg)      # negatives with sim > thr
  metrics_from_counts(thr, TP, FP, TN = N - FP, FN = P - TP)
}

tt_ll <- threshold_table(ll_pairs$sim, ll_pairs$label)
tt_rl <- threshold_table(rl_pairs$sim, rl_pairs$label)

# Consistency check: the fast table agrees with the direct evaluation
chk <- tt_rl[round(nrow(tt_rl) / 2), ]
stopifnot(isTRUE(all.equal(
  chk$TP, evaluate_at(rl_pairs$sim, rl_pairs$label, chk$threshold)$TP)))

# Example thresholds (quantiles of all similarities, since the scale of
# your features is not known in advance)
example_thr <- unname(quantile(c(ll_pairs$sim, rl_pairs$sim),
                               c(0.5, 0.75, 0.9, 0.95, 0.99)))
for (thr in example_thr) {
  cat("\nT =", round(thr, 3), "\n")
  print(bind_rows(
    LL = evaluate_at(ll_pairs$sim, ll_pairs$label, thr),
    RL = evaluate_at(rl_pairs$sim, rl_pairs$label, thr),
    .id = "classifier"
  ))
}

# ---------------------------------------------------------------------
# 6. VISUAL CHECK AND SAVE (used in Q2)
# ---------------------------------------------------------------------
p_dens <- bind_rows(`Left-Left` = ll_pairs, `Right-Left` = rl_pairs,
                    .id = "classifier") %>%
  ggplot(aes(sim, fill = factor(label, levels = 0:1,
                                labels = c("different", "same")))) +
  geom_density(alpha = 0.5) +
  facet_wrap(~ classifier, scales = "free_y") +
  labs(x = "Cosine similarity", y = "Density", fill = "Pair type") +
  theme_minimal()
print(p_dens)

dir.create("outputs", showWarnings = FALSE)
ggsave("outputs/similarity_densities.png", p_dens, width = 8, height = 4, dpi = 200)
write_csv(ll_pairs, "outputs/ll_pairs.csv")
write_csv(rl_pairs, "outputs/rl_pairs.csv")
write_csv(tt_ll, "outputs/threshold_table_LL.csv")
write_csv(tt_rl, "outputs/threshold_table_RL.csv")
