# Seeing Double: Scalable Product Duplicate Detection Using Weighted Hybrid MinHash LSH

## Project Overview

This repository contains the R implementation developed for the individual paper of the Text Mining and Recommender Systems course at Erasmus University Rotterdam.

The objective is to investigate whether a weighted hybrid product representation combined with MinHash locality-sensitive hashing (LSH) can substantially reduce the number of candidate comparisons while maintaining effective duplicate detection performance.

## Methodology

The proposed method consists of five main steps:

1. **Preprocessing:** Cleaning product titles and extracting relevant product information.
2. **Weighted hybrid representation:** Combining character trigrams, model words, technical specifications, and brand information.
3. **MinHash:** Constructing signatures of length 120 from the weighted product representations.
4. **Locality-sensitive hashing:** Generating candidate duplicate pairs using different band configurations.
5. **Hybrid classification:** Identifying duplicates using exact model-word matching, complementary similarity measures, and product compatibility rules.

The feature weights used in the product representation are:

| Feature type | Weight |
|---|---:|
| Character trigrams | 1 |
| Model words | 20 |
| Technical specifications | 2 |
| Brand information | 5 |

MinHash and LSH are implemented directly in R without external LSH libraries.

## Pipeline Overview

```mermaid
%%{init: {"flowchart": {"nodeSpacing": 25, "rankSpacing": 25, "wrappingWidth": 400}}}%%
flowchart TD
    A(["Product descriptions"])
    B["<b>Data preprocessing</b><br/>Title cleaning and normalization"]
    C["<b>Feature extraction</b><br/>Character trigrams, model words,<br/>technical specifications and brands"]
    D["<b>Weighted hybrid representation</b><br/>Feature weights: 1, 20, 2, 5"]
    E["<b>MinHash signature construction</b><br/>120 hash functions"]
    F["<b>Locality-sensitive hashing</b><br/>Band matching and candidate generation"]
    G["<b>Hybrid duplicate classification</b><br/>Cross-shop and compatibility filtering<br/>Exact model-word matching or<br/>threshold-based fallback classification"]
    H(["Predicted duplicate pairs"])

    A --> B --> C --> D --> E --> F --> G --> H

    classDef process fill:#e7edf7,stroke:#64748b,color:#111827;
    classDef terminal fill:#eeeeee,stroke:#64748b,color:#111827;
    class B,C,D,E,F,G process;
    class A,H terminal;
```

Overview of the proposed weighted hybrid duplicate detection pipeline.

## Dataset

The supplied television dataset contains 1,624 product descriptions from four online shops: Amazon, Best Buy, Newegg, and TheNerds. It contains 1,262 distinct model identifiers and 399 true duplicate pairs.

The `modelID` field is used exclusively to establish ground-truth duplicates for training and evaluation. It is not used as an input feature during duplicate prediction.

The dataset file should be located at:

`data/TVs-all-merged.json`

## Repository Structure

| File or directory | Description |
|---|---|
| `R/preprocessing.R` | Data cleaning, feature extraction, and weighted product representation |
| `R/minhash.R` | MinHash signature construction |
| `R/lsh.R` | LSH candidate generation |
| `R/duplicate_detection.R` | Candidate scoring and hybrid duplicate classification |
| `R/evaluation.R` | Bootstrap sampling and performance metrics |
| `run_experiments.R` | Main experimental pipeline |
| `plot_results.R` | Generation of the performance figure |
| `data/` | Input dataset |
| `results/weighted_hybrid_simplified/` | Experimental results and figures |

## Requirements

The implementation was developed in R using RStudio.

Install the required packages by running:

```r
install.packages(c("jsonlite", "ggplot2"))
```

## Reproducing the Results

Download or clone this repository and open the project directory in RStudio. Ensure that the working directory is set to the repository root and that the dataset is located in the `data` directory.

### Run the experiments

Execute the following command:

```r
source("run_experiments.R")
```

The experimental pipeline evaluates eight LSH configurations across five bootstrap samples, using approximately 63% of the product descriptions for training and 37% for testing.

The evaluated numbers of bands are 10, 15, 20, 24, 30, 40, 60, and 120. Classification thresholds are optimized separately for each bootstrap and LSH configuration using the training data.

The full experiment took approximately 23 minutes on the machine used for development. Execution time may vary depending on hardware.

### Generate the performance figure

To regenerate the figure without rerunning the experiments, execute:

```r
source("plot_results.R")
```

The figure is saved as:

`results/weighted_hybrid_simplified/figures/lsh_tradeoffs_compact.pdf`

## Evaluation Metrics

Performance is evaluated using:

- Fraction of comparisons (FoC)
- Pair quality (PQ)
- Pair completeness (PC)
- Candidate-selection F1 measure (F1*)
- Final precision, recall, and F1 score

Reported results are averaged across five bootstrap test sets.

## Experimental Results

| Bands | Rows | FoC (%) | PQ | PC | F1* | Final F1 |
|---:|---:|---:|---:|---:|---:|---:|
| 10 | 12 | 0.042 | 0.03702 | 0.0446 | 0.03935 | 0.0431 |
| 15 | 8 | 0.329 | 0.02679 | 0.2802 | 0.04873 | 0.3761 |
| 20 | 6 | 1.143 | 0.01404 | 0.5205 | 0.02733 | 0.5618 |
| 24 | 5 | 2.316 | 0.00900 | 0.6838 | 0.01776 | 0.6488 |
| 30 | 4 | 14.155 | 0.00184 | 0.8637 | 0.00368 | 0.6912 |
| 40 | 3 | 30.797 | 0.00095 | 0.9776 | 0.00190 | 0.7106 |
| 60 | 2 | 88.322 | 0.00034 | 1.0000 | 0.00068 | 0.7211 |
| 120 | 1 | 98.735 | 0.00030 | 1.0000 | 0.00061 | 0.7211 |

The configuration with 24 bands of five rows provides a favourable trade-off between candidate reduction and duplicate detection performance:

- **Mean F1:** 0.649
- **Mean precision:** 0.746
- **Mean recall:** 0.575
- **Fraction of comparisons:** 2.32%
- **Candidate comparison reduction:** 97.68%

This configuration retains approximately 90% of the highest observed mean F1 score while considering only a small fraction of all possible product pairs.

## Output Files

The experimental results are stored in `results/weighted_hybrid_simplified/`.

The main output files are:

- `lsh_test_results.csv`: Individual test results for each bootstrap and LSH configuration.
- `lsh_test_summary.csv`: Mean test performance across bootstraps.
- `lsh_test_sd.csv`: Standard deviations of test performance.
- `selected_thresholds.csv`: Classification thresholds selected using the training data.
- `figures/lsh_tradeoffs_compact.pdf`: Visualization of the trade-off between candidate comparisons and detection performance.

## Limitations and Future Work

Incomplete recall remains a limitation, even when candidate generation retains all true duplicate pairs. Future research could investigate systematic feature-weight optimization, approximate model-word matching, and alternative classification rules.

Evaluation across additional datasets and hash seeds would provide further insight into generalizability. Configuration-specific runtime measurements would also help establish whether reductions in candidate comparisons translate into computational savings.
