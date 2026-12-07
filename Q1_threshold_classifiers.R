# =====================================================================
# Q1: threshold classifiers  s(x, y) > T
#   Classifier A: left-left pairs, different years
#   Classifier B: right-left pairs, different years
# No training stage: every eligible pair is evaluated.
#
# HOW TO RUN
#   1. Put annotations.csv, bbox.csv and ZakynthosTurtles_MegaDescriptor_features.csv in your working
#      directory (RStudio: Session > Set Working Directory > To Source
#      File Location), or edit the three file names in section 0.
#   2. Run the whole script. Read the printed output of sections 1 and 2:
#      it shows what the script found in each file and which column it
#      treats as the image id, identity, orientation and date.
#   3. If a column was detected wrongly, set it in the OVERRIDES block
#      (section 2) and rerun.
# =====================================================================
library(tidyverse)

# ---------------------------------------------------------------------
# 0. LOAD THE THREE DATASETS
# ---------------------------------------------------------------------
cat("Working directory:", getwd(), "\n")
for (f in c("annotations.csv", "bbox.csv", "ZakynthosTurtles_MegaDescriptor_features.csv")) {
  if (!file.exists(f)) stop("Cannot find '", f, "' in ", getwd(),
                            ". Set the working directory or fix the file name.")
}
annotations <- read.csv("annotations.csv")
bbox        <- read.csv("bbox.csv")
features    <- read.csv("ZakynthosTurtles_MegaDescriptor_features.csv")

# ---------------------------------------------------------------------
# 1. PROFILE EACH DATASET (read this output before trusting the rest)
# ---------------------------------------------------------------------
profile_cols <- function(df) {
  tibble(column     = names(df),
         class      = vapply(df, function(x) class(x)[1], character(1)),
         n_distinct = vapply(df, n_distinct, integer(1)),
         n_missing  = vapply(df, function(x) sum(is.na(x) | trimws(as.character(x)) == ""), integer(1)),
         examples   = vapply(df, function(x) paste(head(unique(as.character(x)), 3), collapse = " | "),
                             character(1)))
}

cat("\n--- annotations:", nrow(annotations), "rows x", ncol(annotations), "columns ---\n")
print(profile_cols(annotations), width = Inf)

cat("\n--- bbox:", nrow(bbox), "rows x", ncol(bbox), "columns (not used in Q1) ---\n")
print(profile_cols(bbox), width = Inf)

cat("\n--- features:", nrow(features), "rows x", ncol(features), "columns ---\n")
# Feature values are real numbers; id/metadata columns are text or whole numbers.
is_feature_col <- vapply(features, function(x)
  is.numeric(x) && any(abs(x - round(x)) > 1e-12, na.rm = TRUE), logical(1))
feat_cols <- names(features)[is_feature_col]
if (length(feat_cols) != 1536) {
  message("Found ", length(feat_cols), " real-valued columns, not 1536. ",
          "Falling back to the LAST 1536 columns as features.")
  feat_cols <- tail(names(features), 1536)
}
feat_meta_cols <- setdiff(names(features), feat_cols)
cat("Feature columns:", length(feat_cols), "(", feat_cols[1], "...", tail(feat_cols, 1), ")\n")
cat("Non-feature columns in 'features':\n")
print(profile_cols(features[feat_meta_cols]), width = Inf)

if (nrow(annotations) != nrow(features))
  stop("annotations has ", nrow(annotations), " rows but features has ", nrow(features), ".")

# ---------------------------------------------------------------------
# 2. DETECT WHICH COLUMN IS WHICH  (from the contents, not the position)
# ---------------------------------------------------------------------
# ---- OVERRIDES: set any of these by column name if detection is wrong ----
override <- list(
  id       = NULL,   # image id column in annotations,   e.g. "image_id"
  identity = NULL,   # turtle identity column,           e.g. "identity"
  side     = NULL,   # orientation column,               e.g. "orientation"
  date     = NULL,   # date or year column,              e.g. "date"
  feat_id  = NULL    # image id column in features,      e.g. "image_id"
)
# ---------------------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a
first_or_na <- function(x) if (length(x) > 0) x[[1]] else NA_character_

extract_year <- function(x) {
  x <- trimws(as.character(x))
  out <- rep(NA_integer_, length(x))
  e8 <- grepl("^[0-9]{8}$", x)                       # 20180622
  out[e8] <- as.integer(substr(x[e8], 1, 4))
  e4 <- is.na(out) & grepl("[0-9]{4}$", x)           # 22_06_2018, 22/06/2018
  out[e4] <- as.integer(substr(x[e4], nchar(x[e4]) - 3, nchar(x[e4])))
  s4 <- is.na(out) & grepl("^[0-9]{4}", x)           # 2018, 2018-06-22
  out[s4] <- as.integer(substr(x[s4], 1, 4))
  m  <- is.na(out)                                   # anything else containing a year
  out[m] <- as.integer(str_extract(x[m], "(19|20)[0-9]{2}"))
  out[!is.na(out) & (out < 1990 | out > 2100)] <- NA_integer_
  out
}

norm_id <- function(x) tools::file_path_sans_ext(basename(trimws(as.character(x))))

ann_cols <- names(annotations)
hint <- function(cols, pattern) cols[grepl(pattern, cols, ignore.case = TRUE)]

# --- orientation: every value is left/right (or L/R)
is_side_col <- vapply(annotations, function(x) {
  v <- tolower(trimws(as.character(x)))
  all(v %in% c("left", "right", "l", "r"))
}, logical(1))
ann_side <- override$side %||% first_or_na(names(annotations)[is_side_col])
if (is.na(ann_side)) stop("No orientation column found (a column whose values are all left/right). ",
                          "Look at the annotations profile above and set override$side.")

# --- date / year: every value yields a plausible year
is_date_col <- vapply(annotations, function(x) !anyNA(extract_year(x)), logical(1))
is_date_col[ann_side] <- FALSE
date_cands <- names(annotations)[is_date_col]
ann_date <- override$date %||% first_or_na(c(hint(date_cands, "date|year|time"), date_cands))
if (is.na(ann_date)) stop("No date/year column found (every value must contain a 4-digit year). ",
                          "Look at the annotations profile above and set override$date.")

# --- image id: unique per row AND found in a non-feature column of 'features'
find_id_pair <- function() {
  found <- list()
  for (ac in setdiff(ann_cols, c(ann_side, ann_date))) {
    a <- trimws(as.character(annotations[[ac]]))
    if (anyNA(a) || anyDuplicated(a)) next
    for (fc in feat_meta_cols) {
      f <- trimws(as.character(features[[fc]]))
      if (anyNA(f) || anyDuplicated(f)) next
      if (all(a %in% f)) {
        found[[length(found) + 1]] <- list(ann = ac, feat = fc, exact = TRUE)
      } else if (!anyDuplicated(norm_id(a)) && !anyDuplicated(norm_id(f)) &&
                 all(norm_id(a) %in% norm_id(f))) {
        found[[length(found) + 1]] <- list(ann = ac, feat = fc, exact = FALSE)  # e.g. path vs file name
      }
    }
  }
  if (length(found) == 0) return(NULL)
  score <- vapply(found, function(p)
    (p$ann == p$feat) * 2 + p$exact * 2 +
      (!is.numeric(annotations[[p$ann]])) * 3 + grepl("image|file|path|name", p$ann, ignore.case = TRUE),
    numeric(1))
  list(best = found[[which.max(score)]], n_candidates = length(found), all = found)
}
if (!is.null(override$id) && !is.null(override$feat_id)) {
  idp <- list(ann = override$id, feat = override$feat_id,
              exact = all(trimws(as.character(annotations[[override$id]])) %in%
                            trimws(as.character(features[[override$feat_id]]))))
  n_id_candidates <- 1
} else {
  tmp <- find_id_pair()
  if (is.null(tmp)) stop("Could not find an image-id column present in both annotations and features. ",
                         "Look at the profiles above and set override$id and override$feat_id.")
  idp <- tmp$best; n_id_candidates <- tmp$n_candidates
}
ann_id  <- override$id %||% idp$ann
feat_id <- override$feat_id %||% idp$feat

# --- identity: each value appears the same number of times (4 images per turtle)
ident_pool <- setdiff(ann_cols, c(ann_side, ann_date, ann_id))
is_ident_col <- vapply(ident_pool, function(cn) {
  tb <- table(annotations[[cn]]); length(tb) > 1 && length(tb) < nrow(annotations) &&
    length(unique(as.integer(tb))) == 1
}, logical(1))
ident_cands <- ident_pool[is_ident_col]
ann_identity <- override$identity %||% first_or_na(c(hint(ident_cands, "ident|turtle|individual"), ident_cands))

mapping <- tibble(role = c("image id (annotations)", "image id (features)",
                           "identity", "orientation", "date / year"),
                  column = c(ann_id, feat_id, ann_identity, ann_side, ann_date))
cat("\n--- DETECTED COLUMN MAPPING ---\n"); print(mapping)
if (n_id_candidates > 1)
  message("NOTE: ", n_id_candidates, " possible id column pairs matched; using ",
          ann_id, " <-> ", feat_id, ". Set override$id / override$feat_id if this is wrong.")
if (any(is.na(mapping$column)))
  stop("Could not detect: ", paste(mapping$role[is.na(mapping$column)], collapse = ", "),
       ". Look at the profiles above and set the matching entry in 'override'.")
if (idp$exact == FALSE)
  message("Image ids differ in format between files (e.g. path vs file name); ",
          "matching on file name without folder or extension.")

# ---------------------------------------------------------------------
# 3. BUILD METADATA AND FEATURE MATRIX, ALIGNED BY IMAGE ID
# ---------------------------------------------------------------------
side_raw <- tolower(trimws(as.character(annotations[[ann_side]])))
meta <- tibble(
  image_id = trimws(as.character(annotations[[ann_id]])),
  identity = as.character(annotations[[ann_identity]]),
  side     = ifelse(startsWith(side_raw, "l"), "left", "right"),
  year     = extract_year(annotations[[ann_date]])
)

feat_key <- trimws(as.character(features[[feat_id]]))
meta_key <- meta$image_id
if (!idp$exact && !all(meta_key %in% feat_key)) { feat_key <- norm_id(feat_key); meta_key <- norm_id(meta_key) }
m <- match(meta_key, feat_key)
if (anyNA(m)) stop("Some annotation image ids were not found in features: ",
                   paste(head(meta$image_id[is.na(m)]), collapse = ", "))
feat_mat <- as.matrix(features[m, feat_cols])          # row i = image i of meta
storage.mode(feat_mat) <- "double"
rownames(feat_mat) <- meta$image_id
if (anyNA(feat_mat)) stop("Missing values in the feature columns.")
meta$row <- seq_len(nrow(meta))

# ---- Structure checks (warn rather than stop: you can still proceed) ----
cat("\n--- DATA STRUCTURE CHECKS ---\n")
print(table(side = meta$side, year = meta$year))
per_id <- meta %>% group_by(identity) %>%
  summarise(n_images = n(), n_left = sum(side == "left"), n_right = sum(side == "right"),
            n_years = n_distinct(year), .groups = "drop")
cat("Identities:", nrow(per_id), "\n")
cat("Images per identity:\n");  print(table(per_id$n_images))
cat("Left photos per identity:\n"); print(table(per_id$n_left))
cat("Distinct years per identity:\n"); print(table(per_id$n_years))
if (!(nrow(per_id) == 40 && all(per_id$n_images == 4 & per_id$n_left == 2 &
                                 per_id$n_right == 2 & per_id$n_years == 2)))
  warning("Structure differs from the expected 40 identities x (2 left + 2 right) photos in 2 years. ",
          "Check the tables above and the DETECTED COLUMN MAPPING.")

# ---------------------------------------------------------------------
# 4. COSINE SIMILARITY MATRIX
# ---------------------------------------------------------------------
F_norm <- feat_mat / sqrt(rowSums(feat_mat^2))
S <- F_norm %*% t(F_norm)                 # S[i, j] = cosine similarity of images i, j
stopifnot(max(abs(diag(S) - 1)) < 1e-8)

# ---------------------------------------------------------------------
# 5. ELIGIBLE PAIRS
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

# Left-left: UNORDERED pairs (each pair once; cosine is symmetric), different years.
ll_idx <- t(combn(left_rows, 2))
ll_pairs <- tibble(a = ll_idx[, 1], b = ll_idx[, 2]) %>%
  add_info() %>%
  filter(year_a != year_b)

# Right-left: right image (a) vs left image (b), different years.
rl_pairs <- expand_grid(a = right_rows, b = left_rows) %>%
  add_info() %>%
  filter(year_a != year_b)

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
cat("\n--- ELIGIBLE PAIRS ---\n"); print(pair_summary)

# ---------------------------------------------------------------------
# 6. THRESHOLD CLASSIFIER: predict "same" (1) if s > T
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

# Metrics at EVERY meaningful threshold (midpoints between consecutive distinct
# similarity values, plus "predict all same" and "predict none")
threshold_table <- function(sim, label) {
  s   <- sort(unique(sim))
  thr <- c(-Inf, (s[-1] + s[-length(s)]) / 2, max(s))
  pos <- sort(sim[label == 1]); neg <- sort(sim[label == 0])
  P <- length(pos); N <- length(neg)
  TP <- P - findInterval(thr, pos)      # positives with sim > thr
  FP <- N - findInterval(thr, neg)      # negatives with sim > thr
  metrics_from_counts(thr, TP, FP, TN = N - FP, FN = P - TP)
}

tt_ll <- threshold_table(ll_pairs$sim, ll_pairs$label)
tt_rl <- threshold_table(rl_pairs$sim, rl_pairs$label)

# Consistency check: the fast table agrees with direct evaluation
chk <- tt_rl[round(nrow(tt_rl) / 2), ]
stopifnot(chk$TP == evaluate_at(rl_pairs$sim, rl_pairs$label, chk$threshold)$TP)

# Example thresholds (quantiles of all similarities, as the scale is data-dependent)
example_thr <- unname(quantile(c(ll_pairs$sim, rl_pairs$sim), c(0.5, 0.75, 0.9, 0.95, 0.99)))
for (thr in example_thr) {
  cat("\nT =", round(thr, 3), "\n")
  print(bind_rows(
    LL = evaluate_at(ll_pairs$sim, ll_pairs$label, thr),
    RL = evaluate_at(rl_pairs$sim, rl_pairs$label, thr),
    .id = "classifier"
  ))
}

# ---------------------------------------------------------------------
# 7. VISUAL CHECK AND SAVE (used in Q2)
# ---------------------------------------------------------------------
p_dens <- bind_rows(`Left-Left` = ll_pairs, `Right-Left` = rl_pairs, .id = "classifier") %>%
  ggplot(aes(sim, fill = factor(label, levels = 0:1, labels = c("different", "same")))) +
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
cat("\nDone. Pair tables and threshold tables saved in ./outputs\n")
