#!/usr/bin/env python3
"""
Build script for G25 Suite.
Generates self-contained .qmd files by inlining R source files
using the shinylive ## file: syntax.

Usage: python3 build.py
"""

import re
from pathlib import Path

PROJECT_ROOT = Path(__file__).parent
UTILS_FILE = PROJECT_ROOT / "R" / "g25_utils.R"
APPS_DIR = PROJECT_ROOT / "apps"
APP_R_DIR = APPS_DIR / "R"

# App configurations: (qmd_name, app_r_file, title, description)
APPS = [
    ("explore", "explore_app.R", "G25 Explore", "PCA and k-Nearest Neighbors"),
    ("cluster", "cluster_app.R", "G25 Cluster", "Hierarchical Clustering"),
    ("graph", "graph_app.R", "G25 Graph", "kNN Network Analysis"),
    ("predict", "predict_app.R", "G25 Predict", "Ancestry Classification (LDA + kNN)"),
]

# Template for app .qmd files
QMD_TEMPLATE = '''---
title: "{title}"
subtitle: "{subtitle}"
page-layout: full
sidebar: false
toc: false
filters:
  - shinylive
---

::: {{.app-header}}
# {icon} {title}

{description}
:::

## How to use

{how_to_use}

::: {{.note-box .info}}
{note}
:::

```{{.shinylive-r}}
#| standalone: true

{utils_code}

{app_code}
```

## About this analysis

{about}
'''


def read_file(path: Path) -> str:
    with open(path, "r") as f:
        return f.read()


def clean_utils_code(code: str) -> str:
    """Remove the header comment block from utils code."""
    lines = code.split("\n")
    # Find the first non-comment, non-empty line
    start = 0
    for i, line in enumerate(lines):
        if line.strip() and not line.strip().startswith("#"):
            start = i
            break
    return "\n".join(lines[start:])


def generate_app_qmd(app_name: str, app_r_file: str, title: str, subtitle: str):
    """Generate a single app .qmd file."""
    utils_code = clean_utils_code(read_file(UTILS_FILE))
    app_code = read_file(APP_R_DIR / app_r_file)
    
    # App-specific content
    content_map = {
        "explore": {
            "icon": "🔍",
            "description": "Explore your G25 coordinates using **Principal Component Analysis (PCA)** and **k-Nearest Neighbors (kNN)**. Upload your reference dataset and target samples to see where you fall among global populations.",
            "how_to_use": """1. **Upload a reference dataset** — G25 coordinates for populations you want to compare against
2. **Upload your target samples** — Your personal G25 coordinates (optional, for kNN)
3. **Choose analysis type** — PCA visualization or kNN distance table
4. **Customize** — Pick a color theme, adjust parameters
5. **Export** — Download plots as PNG using the camera icon""",
            "note": "**First time here?** [Read the Getting Started guide](../about.qmd) to learn how to obtain your G25 coordinates.",
            "about": """### Principal Component Analysis (PCA)

PCA reduces the 25-dimensional G25 data to 2 dimensions for visualization. Each point represents a sample, and samples that cluster together are genetically similar.

**Tips:**
- PC1 vs PC2 usually shows the broadest continental-level separation
- PC3+ often reveals finer regional structure
- Toggle labels to identify specific samples

### k-Nearest Neighbors (kNN)

kNN finds the most genetically similar samples in your reference dataset to each of your target samples. The distance metric is Euclidean distance across all 25 G25 dimensions.

**Tips:**
- Lower distances = more similar
- Look for consistent patterns across multiple neighbors
- Ancient samples often show higher distances to modern references"""
        },
        "cluster": {
            "icon": "🌳",
            "description": "Apply **hierarchical clustering** to your G25 data and visualize the results as an interactive **dendrogram**. Discover how populations group together at different genetic distance thresholds.",
            "how_to_use": """1. **Upload your dataset** — G25 coordinates for samples you want to cluster
2. **Choose parameters** — Linkage method, distance metric, number of clusters
3. **Explore** — Hover over the dendrogram, zoom into regions of interest
4. **Export** — Download the plot as PNG""",
            "note": "**Note:** This app uses the `cluster` package for robust hierarchical clustering.",
            "about": """### Linkage Methods

| Method | Description | Best for |
|--------|-------------|----------|
| **Ward's** | Minimizes variance within clusters | General purpose, balanced clusters |
| **Complete** | Maximum distance between clusters | Compact, well-separated clusters |
| **Average** | Mean distance between clusters | Robust to noise |
| **Single** | Minimum distance between clusters | Detecting gradients/chains |

### Reading the Dendrogram

- **Height** — Genetic distance at which clusters merge
- **Color** — Cluster assignment when k > 0

**Tip:** Lower merge heights = more similar samples. Look for long vertical branches — these indicate distinct groups."""
        },
        "graph": {
            "icon": "🕸️",
            "description": "Build an interactive **network graph** from k-nearest neighbors in your G25 data. Visualize genetic relationships as a force-directed network where closely related samples cluster together.",
            "how_to_use": """1. **Upload your dataset** — G25 coordinates for samples to analyze
2. **Set parameters** — Number of neighbors (k), layout algorithm
3. **Explore** — Drag nodes, hover for details, zoom and pan
4. **Export** — Download the network as PNG""",
            "note": "**Powered by:** `dbscan` (kNN), `igraph` (graph construction), and `plotly` (interactive visualization).",
            "about": """### Layout Algorithms

| Algorithm | Description | Best for |
|-----------|-------------|----------|
| **Fruchterman-Reingold** | Force-directed, simulates physical forces | General purpose, reveals clusters |
| **Stress** | Minimizes difference between graph and real distances | Accurate distance representation |
| **Kamada-Kawai** | Another force-directed method | Small to medium networks |
| **Circle** | Nodes arranged in a circle | Overview of all connections |

### Interpreting the Graph

- **Dense clusters** — Groups of genetically similar samples
- **Bridge nodes** — Samples connecting different clusters
- **Isolated nodes** — Samples with no close neighbors within the distance threshold
- **Edge thickness** — Thicker = more similar"""
        },
        "predict": {
            "icon": "🎯",
            "description": "Predict ancestral components of your target samples using **LDA** (Linear Discriminant Analysis) or **kNN** classification. Train on labeled reference populations, then classify your unknown samples with probability estimates.",
            "how_to_use": """1. **Upload training data** — Labeled G25 dataset (sample names include population labels)
2. **Upload target samples** — Your unlabeled G25 coordinates to predict
3. **Choose method** — LDA (default) or kNN classification
4. **Train & Predict** — Run the model and view probability estimates
5. **Export** — Download results as PNG or CSV""",
            "note": "**Note:** XGBoost is not available in WebAssembly. This app uses LDA (MASS package) and kNN classification, both of which run entirely in your browser.",
            "about": """### Classification Methods

| Method | Description | Best for |
|--------|-------------|----------|
| **LDA** | Linear Discriminant Analysis — finds linear combinations of PCs that best separate classes | Clear population structure, well-separated groups |
| **kNN** | k-Nearest Neighbors — class probabilities from weighted voting of nearest training samples | Local patterns, non-linear boundaries |

### LDA

LDA projects the 25-dimensional G25 data onto discriminant axes that maximize separation between population classes. Returns posterior probabilities for each class. Requires at least 2 samples per class.

### kNN Classification

For each target sample, finds the k nearest neighbors in the training set. Class probabilities are computed as inverse-distance-weighted fractions of neighbors belonging to each class. Adjust k to control smoothness — lower k = more local, higher k = smoother.

### Interpreting Results

- **High probability (>70%)** — Strong match to that population
- **Spread probabilities** — Admixed or intermediate sample
- **Low max probability (<30%)** — Sample doesn't match any training class well

### Label Format

Format your training data like:
```
Russian:Sample001,0.12,0.14,...
Yoruba:Sample001,0.05,-0.31,...
Han:Sample001,-0.02,-0.25,...
```"""
        }
    }
    
    c = content_map[app_name]
    
    qmd_content = QMD_TEMPLATE.format(
        title=title,
        subtitle=subtitle,
        icon=c["icon"],
        description=c["description"],
        how_to_use=c["how_to_use"],
        note=c["note"],
        utils_code=utils_code,
        app_code=app_code,
        about=c["about"]
    )
    
    output_path = APPS_DIR / f"{app_name}.qmd"
    with open(output_path, "w") as f:
        f.write(qmd_content)
    print(f"  Generated: {output_path.name}")


def main():
    print("G25 Suite Build Script")
    print("=" * 40)
    print()
    
    for app_name, app_r_file, title, subtitle in APPS:
        print(f"Building {title}...")
        generate_app_qmd(app_name, app_r_file, title, subtitle)
    
    print()
    print("Build complete!")


if __name__ == "__main__":
    main()
