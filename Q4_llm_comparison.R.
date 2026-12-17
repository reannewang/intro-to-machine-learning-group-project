# ---- Task (iv): ChatGPT vs cosine-similarity classifier ----

# 1. Load the photo features
feat <- read.csv("ZakynthosTurtles_MegaDescriptor_features.csv")
X <- as.matrix(feat[, 5:1540])   # just the 1536 numbers per photo

# 2. Cosine similarity between two photos (by row number)
cos_sim <- function(i, j) {
  x <- X[i, ]; y <- X[j, ]
  sum(x * y) / (sqrt(sum(x^2)) * sqrt(sum(y^2)))
}

# 3. Same thing, but using photo filenames
cos_sim_name <- function(name1, name2) {
  i <- grep(name1, feat$path, fixed = TRUE)
  j <- grep(name2, feat$path, fixed = TRUE)
  cos_sim(i, j)
}

# 4. Load the 15:25 experiment (FIRST pop-up: pick
#    turtle_15_25_answer_key_KEEP_PRIVATE.csv)
key2 <- read.csv(file.choose())

# ChatGPT's answers, in pair order (S = same, D = different)
gpt <- c("D","S","D","D","D","S","D","D","D","D",
         "D","D","D","D","D","D","D","D","D","D",
         "D","D","D","S","S","D","D","S","D","D",
         "D","D","D","D","D","S","D","D","D","D")
key2$gpt <- ifelse(gpt == "S", "SAME", "DIFFERENT")

# 5. Similarity for every pair
key2$sim <- mapply(cos_sim_name, key2$path_r, key2$path_l)

# 6. Classifier answers using a threshold T
#    (group's Table 1 uses 0.059, 0.132 and 0.354)
T <- 0.132
key2$classifier <- ifelse(key2$sim > T, "SAME", "DIFFERENT")

table(Actual = key2$actual_label, ChatGPT = key2$gpt)
table(Actual = key2$actual_label, Classifier = key2$classifier)

# 7. The 1:39 experiment (SECOND pop-up: pick
#    turtle_task3_answer_key_1.csv)
key1 <- read.csv(file.choose())

gpt1 <- c("D","D","D","S","S","D","D","D","D","D",
          "S","D","S","D","D","D","D","S","D","D",
          "S","S","D","D","D","D","D","D","S","D",
          "S","D","D","D","D","D","D","S","D","D")
key1$gpt <- ifelse(gpt1 == "S", "SAME", "DIFFERENT")

key1$sim <- mapply(cos_sim_name, key1$right_image, key1$left_image)
key1$classifier <- ifelse(key1$sim > T, "SAME", "DIFFERENT")

table(Actual = key1$actual_label, ChatGPT = key1$gpt)
table(Actual = key1$actual_label, Classifier = key1$classifier)

# 8. Sensitivity and specificity at the group's three thresholds
score <- function(key, t) {
  pred <- ifelse(key$sim > t, "SAME", "DIFFERENT")
  TP <- sum(pred == "SAME"      & key$actual_label == "SAME")
  FN <- sum(pred == "DIFFERENT" & key$actual_label == "SAME")
  TN <- sum(pred == "DIFFERENT" & key$actual_label == "DIFFERENT")
  FP <- sum(pred == "SAME"      & key$actual_label == "DIFFERENT")
  cat("T =", t, " sensitivity =", round(TP/(TP+FN), 3),
      " specificity =", round(TN/(TN+FP), 3), "\n")
}

cat("--- 15:25 experiment ---\n")
for (t in c(0.059, 0.132, 0.354)) score(key2, t)

cat("--- 1:39 experiment ---\n")
for (t in c(0.059, 0.132, 0.354)) score(key1, t)
