# Sample Datasets

This directory contains sample G25 datasets for testing and demonstration purposes.

## Files

| File | Description | Rows | Use case |
|------|-------------|------|----------|
| `modern_reference_sample.csv` | Modern population samples | 100 | Reference dataset for PCA/kNN |
| `ancient_ba_sample.csv` | Bronze Age ancient samples | 50 | Ancient DNA reference |
| `pop_averages_sample.txt` | Population average coordinates | 50 | Population-level analysis |
| `target_sample.csv` | Simulated personal samples | 3 | Target samples for kNN/predict |
| `training_labeled_sample.csv` | Labeled training data | 120 | Classifier training (6 populations) |

## Data Sources

All sample data is derived from publicly available Global 25 datasets:
- Modern samples: Eurogenes G25 modern scaled dataset
- Ancient samples: Filtered by epoch (Bronze Age)
- Population averages: G25 population averages scaled

## Usage

1. Download any file from this directory
2. Upload it to one of the G25 Suite apps
3. For kNN/Predict apps, also upload `target_sample.csv` as your target

## Creating Your Own Datasets

See the [Getting Started guide](../about.qmd) for instructions on obtaining your own G25 coordinates.
