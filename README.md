# iMESc: Interactive Machine Learning App for Environmental Sciences

iMESc is a Shiny application for end-to-end machine learning workflows in environmental sciences, without writing code: data upload and pre-processing, descriptive, spatial and biodiversity analyses, unsupervised and supervised algorithms, model validation, interpretation and comparison, all in a single interface that runs in R and opens in your web browser.

**User manual:** <https://danilocvieira.github.io/iMESc_help/>, with step-by-step instructions, video tutorials and the description of every tool.

## What you can do with iMESc

-   **Organize your data** in *Datalists*: a numeric table with its factors, coordinates, dates and map layers kept together, row by row.
-   **Pre-process**: filter observations and variables, transform, impute missing values, aggregate, partition the data, exchange columns between attributes, handle outliers, create temporal and spatio-temporal features, balance classes with SMOTE, and run classic statistics (assumption tests, t tests, ANOVA, non-parametric tests, PERMANOVA, ANOSIM, Mantel).
-   **Describe**: summaries, box, ridge, pair, scatter and correlation plots, histograms, PCA, nMDS, RDA, segRDA (piecewise RDA) and temporal descriptives (trend, Mann-Kendall, STL).
-   **Biodiversity**: diversity indices, niche analysis (OMI), SIMPER and indicator species analysis.
-   **Map**: maps of points, factor proportions and rasters, 3D surfaces, interpolation (kriging, IDW and machine learning), spatial autocorrelation (Moran's I, Geary's C, LISA, correlogram, semivariogram) and shapefile layers.
-   **Unsupervised algorithms**: Self-Organizing Maps (including supervised SOM), hierarchical clustering, k-means and density-based clustering (DBSCAN / HDBSCAN).
-   **Supervised algorithms**: 19 classification and regression models trained with caret (random forest, boosting, SVM, Gaussian process, neural networks, k-nearest neighbours, naive Bayes, GLM, supervised SOM and others), feature selection with a genetic algorithm (rfGA), random, spatial, temporal and spatio-temporal block cross-validation, variable and permutation importance, partial dependence, and predictions on new data.
-   **Compare models** trained on the same response and resampling.
-   **Save your work**: a *Savepoint* stores all Datalists, models and settings in one `.rds` file, to continue later or to share.

## Requirements

-   [R](https://cran.r-project.org/) 4.1.0 or later and [RStudio](https://posit.co/download/rstudio-desktop/) (not needed with Docker).
-   An internet connection on the first launch, when the required R packages are installed, and at every launch with Option 1.
-   A screen resolution of at least 1377 x 768 pixels and a modern web browser (Chrome, Firefox or Edge).

## Installation

### Option 1: from GitHub (recommended)

In RStudio, install `shiny` (once) and start iMESc:

``` r
install.packages("shiny")
shiny::runGitHub("iMESc", "DaniloCVieira", ref = "main")
```

This always runs the latest version of iMESc.

### Option 2: local copy

To keep a fixed version or to work offline after the first launch: download this repository (**Code** → **Download ZIP**), unzip it, open `imesc_app.Rproj` in RStudio and run:

``` r
shiny::runApp()
```

### Option 3: Docker

The Docker image already contains R and all the packages iMESc needs:

``` bash
docker pull vieiradc/imesc
docker run -d -p 3838:3838 vieiradc/imesc
```

Then open <http://localhost:3838> in your browser.

### The first launch

With Options 1 and 2, the first launch checks the R packages iMESc needs and installs the missing or outdated ones. This can take several minutes; later launches start in a few seconds. On Linux (Debian/Ubuntu), if system libraries needed by the spatial packages are missing, iMESc stops and prints the `sudo apt install` command to run. See [Setup](https://danilocvieira.github.io/iMESc_help/#setup) in the user manual for troubleshooting.

## How to cite

If you use iMESc in your work, please cite:

Vieira, D. C., Paula, F. S., Yaginuma, L. E., & Fonseca, G. (2025). iMESc – an interactive machine learning app for environmental sciences. *Frontiers in Environmental Science*, *13*, 1533292. <https://doi.org/10.3389/fenvs.2025.1533292>

## Contact

Questions, bug reports and suggestions: [imescapp@gmail.com](mailto:imescapp@gmail.com). For a bug report, please include the iMESc version shown in the app footer, the steps that led to the problem and, if the app closed, the line starting with `Warning: Error in` printed in the R console.

## License

This project is licensed under the CC BY-NC-ND 4.0 license. To view a copy of this license, visit [CC BY-NC-ND 4.0](https://creativecommons.org/licenses/by-nc-nd/4.0/legalcode.txt).
