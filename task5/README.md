# Task 5(v): hierarchical clustering of right-profile turtles

Clusters the 80 right-profile photos (40 identities, 2 per identity, from different years)
using the distance d(x, y) = 1 - cosine similarity on the MegaDescriptor feature vectors.

## Setup

- R 4.6.1 (base R, plus `mclust` for the adjusted Rand index)
- Install once: `Rscript -e 'install.packages("mclust", repos = "https://cloud.r-project.org")'`

## Run

From the `group/` directory:

```
Rscript task5/cluster_right.R path/to/features.csv            # all three linkages, k = 40
Rscript task5/cluster_right.R path/to/features.rds average 40 # one linkage
```

## Input

The feature vectors are not in the repo (the image data in `archive/` is untracked too).
The script expects 160 rows x 1536 columns, in the same row order as `archive/annotations.csv`:

- `.csv` with no header, or
- `.rds` holding a numeric matrix.

## Output (`task5/out/`)

- `summary.csv`: per linkage, the cophenetic correlation, ARI at k = 40, nearest-neighbour
  partner accuracy, and the k suggested by the largest merge-height gap.
- `dendrogram_<method>.pdf`: dendrogram with leaves labelled by identity and the k-cluster cut in red.
