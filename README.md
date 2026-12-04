# Seeing Double: Scalable Product Duplicate Detection Using Weighted Hybrid MinHash LSH

## Project Overview

This repository contains the R implementation developed for the individual paper of the Text Mining and Recommender Systems course at Erasmus University Rotterdam.

The objective is to reduce the number of product comparisons while maintaining effective duplicate detection performance. The proposed method combines character trigrams, model words, technical specifications, and brand information in a weighted hybrid representation. MinHash and locality-sensitive hashing (LSH) are used to generate candidate pairs, followed by hybrid duplicate classification.

MinHash and LSH are implemented directly in R without external LSH libraries.

## Dataset

The dataset contains 1,624 television descriptions from four online shops. The `modelID` field is used exclusively for training and evaluation.

The dataset should be located at `data/TVs-all-merged.json`.

## Repository Structure

| File or directory | Description |
|---|---|
| `R/preprocessing.R` | Data cleaning, feature extraction, and weighted representation |
| `R/minhash.R` | MinHash signature construction |
| `R/lsh.R` | LSH candidate generation |
| `R/duplicate_detection.R` | Hybrid duplicate classification |
| `R/evaluation.R` | Bootstrap sampling and evaluation metrics |
| `run_experiments.R` | Main experimental pipeline |
| `plot_results.R` | Generation of the performance figure |
| `data/` | Input dataset |
| `results/weighted_hybrid_simplified/` | Experimental results and figures |

## How to Run

Download or clone the repository and open it in RStudio. Set the working directory to the repository root.

Install the required R packages:

```r
install.packages(c("jsonlite", "ggplot2"))
```

Run the experiments:

```r
source("run_experiments.R")
```

The script evaluates eight LSH configurations across five bootstrap samples and saves the results in `results/weighted_hybrid_simplified/`.

Generate the performance figure:

```r
source("plot_results.R")
```

The figure is saved as `results/weighted_hybrid_simplified/figures/lsh_tradeoffs_compact.pdf`.

## Main Output Files

- `lsh_test_results.csv`: Individual bootstrap test results.
- `lsh_test_summary.csv`: Mean test performance.
- `lsh_test_sd.csv`: Standard deviations of test performance.
- `selected_thresholds.csv`: Classification thresholds selected during training.
- `figures/lsh_tradeoffs_compact.pdf`: Performance figure used in the paper.
