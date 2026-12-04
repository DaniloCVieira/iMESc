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

### Windows, macOS and Linux (Options 1 and 2)

iMESc runs on all three systems. With Options 1 and 2, R installs the packages on your computer, which on macOS and Linux may need extra tools; Option 3 (Docker) needs none of this.

-   **Windows**: nothing else is needed; the R packages are installed as ready-made binaries.
-   **macOS** (Intel or Apple silicon): install the R build for your processor from [CRAN](https://cran.r-project.org/bin/macosx/). If R asks to compile a package from source, install the Xcode Command Line Tools first (`xcode-select --install` in the Terminal).
-   **Linux**: some R packages (spatial, graphics and optimisation) are compiled from source and need system libraries. On Debian/Ubuntu, iMESc checks them on start-up and, if any is missing, stops and prints the `sudo apt install` command to run. To install them in advance:

    ``` bash
    sudo apt update && sudo apt install -y build-essential gfortran cmake pkg-config \
      libfontconfig1-dev libfreetype-dev libssl-dev libabsl-dev libnlopt-dev \
      libgdal-dev gdal-bin libgeos-dev libproj-dev libsqlite3-dev libudunits2-dev \
      libcurl4-openssl-dev libglpk-dev libmagick++-dev gsfonts libpng-dev zlib1g-dev pandoc
    ```

    On other distributions (Fedora, Arch, ...), install the equivalent packages (GDAL, GEOS, PROJ, udunits2, SQLite, GLPK, NLopt, ImageMagick, OpenSSL, curl, fontconfig and freetype development files).

### The first launch (Options 1 and 2)

With Options 1 and 2, the first launch checks the R packages iMESc needs and installs the missing or outdated ones. This can take several minutes (longer on Linux, where packages are compiled); later launches start in a few seconds. See [Setup](https://danilocvieira.github.io/iMESc_help/#setup) in the user manual for troubleshooting.

### Option 3: Docker

The Docker image contains R, all the packages iMESc needs and the app itself, so only Docker has to be installed. The first run downloads the image (about 2 GB); after that, iMESc starts in a few seconds, without installing any R package. A new image is published automatically whenever iMESc is updated.

1.  Install Docker: [Docker Desktop](https://www.docker.com/products/docker-desktop/) on Windows and macOS, or [Docker Engine](https://docs.docker.com/engine/install/) on Linux. A Docker account is not needed.
2.  Open Docker Desktop and leave it running (on Linux, the Docker service must be running).
3.  In a terminal (PowerShell on Windows, Terminal on macOS and Linux), run:

    ``` bash
    docker run --rm --pull always --name imesc -p 3838:3838 vieiradc/imesc
    ```

4.  When the terminal shows `Access iMESc in http://127.0.0.1:3838/`, open <http://localhost:3838> in your browser (not the `0.0.0.0` address).

Notes:

-   `--pull always` checks Docker Hub before starting and downloads only the parts of the image that changed, so you always run the latest version. After an app update this is usually a few MB; only when R packages are added is the package layer (about 1.5 GB) downloaded again. Without it, `docker run` keeps using the copy already on your computer.
-   To stop iMESc, press **Ctrl+C** in the terminal, or run `docker stop imesc` in another one. `--rm` removes the container when it stops.
-   If port 3838 is already in use (error "port is already allocated"), stop the other container (`docker ps` lists them) or use another port, e.g. `-p 3839:3838` and <http://localhost:3839>.
-   Docker Hub limits downloads without an account per network address. In a class where many computers share the same network, the download may be refused with "toomanyrequests"; create a free account at [Docker Hub](https://hub.docker.com/) and run `docker login` once on each computer.

### Usage statistics

Each run sends anonymous usage statistics (a random ID, the iMESc version, the operating system and the country/region of the connection) to measure how much iMESc is used. Your data and results are never sent, and the IP address is not stored. To turn them off: **Home** > **Version** > **Usage statistics** > **turn off**, or set the environment variable `IMESC_NO_STATS`. See [Usage statistics](https://danilocvieira.github.io/iMESc_help/#usage-statistics) in the user manual.

## How to cite

If you use iMESc in your work, please cite:

Vieira, D. C., Paula, F. S., Yaginuma, L. E., & Fonseca, G. (2025). iMESc – an interactive machine learning app for environmental sciences. *Frontiers in Environmental Science*, *13*, 1533292. <https://doi.org/10.3389/fenvs.2025.1533292>

## Contact

Questions, bug reports and suggestions: [imescapp@gmail.com](mailto:imescapp@gmail.com). For a bug report, please include the iMESc version shown in the app footer, the steps that led to the problem and, if the app closed, the line starting with `Warning: Error in` printed in the R console.

## License

This project is licensed under the CC BY-NC-ND 4.0 license. To view a copy of this license, visit [CC BY-NC-ND 4.0](https://creativecommons.org/licenses/by-nc-nd/4.0/legalcode.txt).
