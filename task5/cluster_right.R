# Task 5(v): agglomerative clustering of right-profile images from MegaDescriptor vectors.
#
# Run from the group/ directory:
#   Rscript task5/cluster_right.R <features.csv|features.rds> [methods] [k]
#
#   features : 160 rows x 1536 columns, rows in the same order as archive/annotations.csv
#   methods  : comma-separated hclust linkages (default: single,complete,average)
#   k        : number of clusters to cut at (default: 40, the number of identities)

suppressPackageStartupMessages(library(mclust))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("usage: Rscript task5/cluster_right.R <features> [methods] [k]")
feat_path <- args[1]
methods <- if (length(args) >= 2) strsplit(args[2], ",")[[1]] else c("single", "complete", "average")
K <- if (length(args) >= 3) as.integer(args[3]) else 40L

out_dir <- "task5/out"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---- load labels and features ------------------------------------------------
ann <- read.csv("archive/annotations.csv", stringsAsFactors = FALSE)
X <- if (grepl("\\.rds$", feat_path)) readRDS(feat_path) else as.matrix(read.csv(feat_path, header = FALSE))
stopifnot(nrow(X) == nrow(ann), ncol(X) == 1536)

right <- ann$orientation == "right"
X <- X[right, , drop = FALSE]
sub <- ann[right, , drop = FALSE]
stopifnot(nrow(X) == 80, length(unique(sub$identity)) == 40)

# ---- distance matrix: d(x, y) = 1 - cosine similarity ----------------------
Xn <- X / sqrt(rowSums(X^2))          # unit-length rows, so x.y / (|x||y|) = x.y
S <- pmin(pmax(Xn %*% t(Xn), -1), 1)  # clip floating-point overshoot
D <- 1 - S
diag(D) <- 0
D <- (D + t(D)) / 2                   # enforce exact symmetry
d <- as.dist(D)

# Fraction of photos whose nearest neighbour (excluding itself) is the same identity.
nn_partner_acc <- function(D, ids) {
  Dn <- D
  diag(Dn) <- Inf
  nn <- apply(Dn, 1, which.min)
  mean(ids[nn] == ids)
}

# ---- cluster with each linkage and score it --------------------------------
rows <- list()
for (m in methods) {
  h <- hclust(d, method = m)
  cl <- cutree(h, k = K)

  # Largest gap between successive merge heights, as an unsupervised suggestion for k.
  gaps <- diff(h$height)
  j <- which.max(gaps)
  k_gap <- nrow(X) - j

  rows[[m]] <- data.frame(
    method = m,
    cophenetic_cor = cor(as.vector(cophenetic(h)), as.vector(d)),
    k = K,
    ARI = adjustedRandIndex(cl, sub$identity),
    nn_partner_acc = nn_partner_acc(D, sub$identity),
    k_largest_gap = k_gap,
    stringsAsFactors = FALSE
  )

  pdf(file.path(out_dir, paste0("dendrogram_", m, ".pdf")), width = 14, height = 6)
  plot(h, labels = sub$identity, cex = 0.6, main = paste("Right profiles,", m, "linkage"), xlab = "", sub = "")
  rect.hclust(h, k = K, border = "red")
  dev.off()
}

summary_tbl <- do.call(rbind, rows)
rownames(summary_tbl) <- NULL
print(summary_tbl, digits = 3)
write.csv(summary_tbl, file.path(out_dir, "summary.csv"), row.names = FALSE)
cat("\nwrote", file.path(out_dir, "summary.csv"), "and dendrogram_<method>.pdf files to", out_dir, "\n")
