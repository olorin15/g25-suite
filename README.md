# G25 Suite

Interactive, browser-based tools for analyzing genetic ancestry data using **Global 25 (G25)** coordinates. Built with [Quarto](https://quarto.org) and [Shinylive](https://posit-dev.github.io/r-shinylive/) — all computations run locally in your browser via WebAssembly.

## 🌐 Live Demo

**[https://timpiatenko.github.io/g25-suite](https://timpiatenko.github.io/g25-suite)**

## ✨ Features

- **🔍 G25 Explore** — PCA visualization + k-nearest neighbors analysis
- **🌳 G25 Cluster** — Hierarchical clustering with interactive dendrograms
- **🕸️ G25 Graph** — Network graphs from kNN relationships
- **🎯 G25 Predict** — LDA + kNN ancestry classification

All apps support:
- 📤 Upload your own G25 datasets (CSV/TXT)
- 🎨 5 color themes: Kanagawa, Nord, One Dark, Atom One, Material
- 🖱️ Interactive plots (hover, zoom, pan)
- 📥 PNG export
- 🔒 100% client-side — no data leaves your browser

## 🚀 Quick Start

### Prerequisites

1. **Raw DNA data** from your testing company (23andMe, AncestryDNA, MyHeritage, etc.)
2. **G25 coordinates** — Convert your raw data using [genoplot.com](https://genoplot.com) or [illustrativedna.com](https://illustrativedna.com)

### Usage

1. Visit the [live site](https://timpiatenko.github.io/g25-suite)
2. Choose an app from the navigation
3. Upload your G25 coordinates file
4. Explore interactively!

See the [Getting Started guide](https://timpiatenko.github.io/g25-suite/about.html) for detailed instructions.

## 📁 Project Structure

```
g25-suite/
├── _quarto.yml              # Quarto project configuration
├── index.qmd                # Landing page
├── about.qmd                # Getting started guide
├── apps/
│   ├── explore.qmd          # G25 Explore app (PCA + kNN)
│   ├── cluster.qmd          # G25 Cluster app (hierarchical)
│   ├── graph.qmd            # G25 Graph app (network)
│   └── predict.qmd          # G25 Predict app (LDA + kNN)
├── R/
│   └── g25_utils.R          # Shared R utilities (themes, parsing, plots)
├── styles/
│   ├── theme.scss           # Quarto SCSS theme
│   └── custom.css           # Custom CSS
├── data/
│   ├── modern_reference_sample.csv
│   ├── ancient_ba_sample.csv
│   ├── pop_averages_sample.txt
│   ├── target_sample.csv
│   └── training_labeled_sample.csv
└── .github/
    └── workflows/
        └── publish.yml      # GitHub Pages deployment
```

## 🛠️ Development

### Local setup

```bash
# Clone the repository
git clone https://github.com/timpiatenko/g25-suite.git
cd g25-suite

# Install Quarto (https://quarto.org/docs/get-started/)
# Install R (https://cran.r-project.org/)

# Install R dependencies
R -e "install.packages(c('shinylive', 'httpuv'))"

# Add Quarto extension
quarto add quarto-ext/shinylive

# Render locally
quarto preview
```

### Adding a new app

1. Create a new `.qmd` file in `apps/`
2. Add frontmatter with `filters: [shinylive]`
3. Embed your Shiny app in a `{shinylive-r}` code block
4. Add navigation entry in `_quarto.yml`

## 📊 Data Format

G25 files should have 26 columns:
- Column 1: Sample identifier (string)
- Columns 2-26: PC1 through PC25 (numeric)

Supported formats: CSV (`,`), TSV (`\t`), space-separated

Example:
```csv
sample,PC1,PC2,...,PC25
MySample:KIT001,0.124067,0.148267,...,-0.001197
Russian:Sample001,0.133034,0.124910,...,-0.000120
```

## 🎨 Color Themes

| Theme | Background | Accent Colors |
|-------|-----------|---------------|
| Kanagawa | `#1f1f28` | Warm, muted Japanese palette |
| Nord | `#2e3440` | Arctic, north-bluish |
| One Dark | `#282c34` | Atom's iconic palette |
| Atom One | `#282c34` | Similar to One Dark |
| Material | `#263238` | Material Design colors |

## 📄 License

MIT License — feel free to use, modify, and distribute.

## 🙏 Acknowledgments

- **Eurogenes** for the original Global 25 dataset
- **Vahaduo** for inspiration and G25 data distribution
- **Posit** for Shinylive and webR
- The genetic genealogy community

## 📬 Contact

- Blog: [timpiatenko.substack.com](https://timpiatenko.substack.com/s/genetic-genealogy)
- GitHub: [@timpiatenko](https://github.com/timpiatenko)

---

**Original notebooks:** See [genetic-genealogy](https://github.com/timpiatenko/genetic-genealogy) for the original Jupyter notebook versions.
