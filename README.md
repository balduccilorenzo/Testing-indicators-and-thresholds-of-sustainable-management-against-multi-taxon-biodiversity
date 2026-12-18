# Testing structural attributes as indicators of multi-taxon biodiversity in Mediterranean forests

This README file provides instructions for setting up and running the
analyses for the manuscript (revised version, R1).

## 1. System Requirements

-   **Operating System:** The software has been tested on:
    -   Windows 11 Home
-   **R Version:** R version 4.5.2 or higher
-   **RStudio Version:** RStudio 2025.5.1.513 or higher
-   **Required R Packages:**
    -   `tidyverse` (version 2.0.0)
    -   `gbm` (version 2.3.1)
    -   `dismo` (version 1.3.16)
    -   `cowplot` (version 1.2.0)
    -   `readxl` (version 1.5.0)
    -   `svglite` (version 2.2.2; only to save the figures as SVG)
-   **Hardware Requirements:**
    -   At least 8 GB RAM

## 2. Installation Guide

### Instructions

1.  Install R from [CRAN](https://cran.r-project.org/).
2.  Install RStudio from
    [RStudio](https://www.rstudio.com/products/rstudio/download/).
3.  Download this repository to your local machine.
4.  Open the R project file (`BRTs.Rproj`).
5.  Install the required packages:
    `install.packages(c("tidyverse", "gbm", "dismo", "cowplot", "readxl", "svglite"))`.

### Typical Install Time

-   Installation of R, RStudio, and required packages on a typical
    desktop computer should take approximately 15-30 minutes, depending
    on internet speed.

## 3. Demo

### Instructions to Run the Demo

1.  Open the R project in RStudio.
2.  Run the script `scripts/BRTs.R`. It loads the data from the `data`
    folder, fits the boosted regression trees of the nine response
    variables, and saves the tables in the `results` folder and the
    figures in the `plots` folder.

### Expected Output

-   `results/Table_S5_final_models.csv`: parameters and performance of
    the nine models (Appendix S1: Table S5).
-   `results/predictors_relative_influence.csv`: relative influence of
    the predictors in the nine models (values of Figure 3).
-   `results/BRT_runs_per_seed.csv`: the five runs of each model.
-   `results/models/*.rds`: the fitted models.
-   `plots/Figures`: Figures 3-7 of the manuscript, PNG and SVG:
    relative influence of the predictors in the nine models (Figure 3)
    and partial dependence plots of the most influential structural
    predictors (Figures 4-7).
-   `plots/Appendix_S1`: relative influence of the predictors by group
    (Figures S1-S4) and complete partial dependence plots (Figures
    S5-S8).
-   Performance metrics of each model are displayed in the R console.

### Expected Run Time

-   The fitting of the models in `BRTs.R` takes about 20 minutes on a
    desktop computer when the models are fitted in parallel (one R
    process per model), and several hours when they are fitted one after
    the other. The slowest model (richness of understorey arthropods,
    about 6,300 trees) takes most of the time. The fitted models are
    saved in `results/models`: if they are present, the script reads
    them and only produces the tables and the figures (about 5 minutes).

## 4. Instructions for Use

### How to Run the Software on Your Data

1.  Place your data files in the `data` folder, ensuring they match the
    expected format.
2.  Update the file names, the response variables and the predictors in
    the section `1. BRTs` of `BRTs.R` (objects `x.plants`, `x.DA`,
    `x.UA` and the calls to `br.best`).
3.  Run the script in RStudio, and the analysis will proceed using your
    data.

### Reproduction Instructions (Optional)

To reproduce all quantitative results in the manuscript:

1.  Ensure that the dataset provided in the `data` folder is complete
    and unaltered.
2.  Run `scripts/BRTs.R`.
3.  Compare `results/Table_S5_final_models.csv` with Appendix S1: Table
    S5.

### Model fitting

-   Boosted regression trees were fitted with `gbm.step` (package
    `dismo`), with Gaussian error for Shannon diversity and cover and
    Poisson error for richness.
-   Five combinations of tree complexity (2, 3, 5), learning rate
    (0.001, 0.0025) and bag fraction (0.5, 0.75) were tested after
    resetting the random seed before each model, and the combination
    with the highest cross-validated correlation was kept.
-   The procedure was repeated with five random seeds (123, 45, 77, 200,
    999). The model reported is the run with the highest cross-validated
    correlation; a run that stopped at the maximum number of trees
    (10,000) was not used if a run below this limit was available.
-   Tree species richness and habitat type are included, with the other
    structural predictors, in all the models.
-   The results of `gbm.step` depend on the random seed and on the exact
    values of the data: the models are reproduced exactly with the
    package versions listed above, with other versions the number of
    trees may differ slightly.

### Additional Notes

-   Make sure that all paths in the scripts are correctly set to match
    the structure of the project on your local machine (the scripts use
    paths relative to the project folder).

## 5. Data Information

### Dataset 1: `data/dataLI.xlsx`

**Description:** This dataset includes information on Epiphytic Lichens
per sampling unit (n = 65).

| Variable Name | Description | Type | Unit |
|---------------|---------------------------------|-------------------|------|
| `plotID` | Sampling unit identifier | categorical | — |
| `shannon` | Shannon diversity index of epiphytic lichens | numeric (continuous) | — |
| `richness` | Species richness of epiphytic lichens | integer (count) | — |
| `siteID` | Site identifier | categorical | — |
| `CC` | Canopy cover | numeric (proportion, 0–1) | — |
| `IBP_TOT` | Index of Biodiversity Potential total score | numeric (index, 0–50) | — |
| `Trems_N_type` | Number of Tree-Related Microhabitat types | integer (count) | — |
| `Trems_Sum` | Total abundance of Tree-Related Microhabitats | integer (count) | — |
| `TBA` | Total basal area of the standing trees | numeric (continuous) | m² ha⁻¹ |
| `QMD` | Quadratic mean diameter of the standing trees | numeric (continuous) | cm |
| `GINI` | Gini coefficient of the diameters of the standing trees | numeric (index, 0–1) | — |
| `tree_richness_raw` | Number of tree species | integer (count) | — |
| `habitat` | Habitat type | categorical | — |

### Dataset 2: `data/dataVP.xlsx`

**Description:** This dataset includes information on the diagnostic
species of the Vascular Plants in the understorey (\< 1 m) per sampling
unit (n = 66).

| Variable Name | Description | Type | Unit |
|------------|---------------------------------------|----------------|------|
| `plotID` | Sampling unit identifier | categorical | — |
| `PCD` | Relative cover of diagnostic species in the understorey (\< 1 m) | numeric (percentage, 0–100; divided by 100 in `BRTs.R`) | \% |
| `richness_diag` | Richness of diagnostic species in the understorey (\< 1 m) | integer (count) | — |
| `shannon_diag` | Shannon diversity of diagnostic species in the understorey (\< 1 m) | numeric (continuous) | — |
| `siteID` | Site identifier | categorical | — |
| `CC` | Canopy cover | numeric (proportion, 0–1) | — |
| `IBP_TOT` | Index of Biodiversity Potential total score | numeric (index, 0–50) | — |
| `Trems_N_type` | Number of Tree-Related Microhabitat types | integer (count) | — |
| `Trems_Sum` | Total abundance of Tree-Related Microhabitats | integer (count) | — |
| `TBA` | Total basal area of the standing trees | numeric (continuous) | m² ha⁻¹ |
| `QMD` | Quadratic mean diameter of the standing trees | numeric (continuous) | cm |
| `GINI` | Gini coefficient of the diameters of the standing trees | numeric (index, 0–1) | — |
| `tree_richness_raw` | Number of tree species | integer (count) | — |
| `habitat` | Habitat type | categorical | — |

### Dataset 3: `data/dataDA.xlsx`

**Description:** This dataset includes information on Deadwood
Arthropods per sampling unit (n = 64); diameter and decay class are the
means of the deadwood fragments of the sampling unit.

| Variable Name | Description | Type / Scale | Unit |
|--------------|-----------------------------------------|---------------|----|
| `plotID` | Sampling unit identifier | categorical | — |
| `richness` | Richness of deadwood arthropod functional groups | integer (count) | — |
| `shannon` | Shannon diversity of deadwood arthropod functional groups | numeric (continuous) | — |
| `diam` | Mean diameter of the sampled deadwood fragments | numeric (continuous) | cm |
| `decay_class` | Mean deadwood decay class | numeric (1–5) | — |
| `IBP_TOT` | Index of Biodiversity Potential total score | numeric (index, 0–50) | — |
| `Trems_N_type` | Number of Tree-Related Microhabitat types | integer (count) | — |
| `Trems_Sum` | Total abundance of Tree-Related Microhabitats | integer (count) | — |
| `siteID` | Site identifier | categorical | — |
| `tree_richness_raw` | Number of tree species | integer (count) | — |
| `habitat` | Habitat type | categorical | — |

### Dataset 4: `data/dataUA.xlsx`

**Description:** This dataset includes information on Understory
Arthropods per sampling unit (n = 66).

| Variable Name | Description | Type / Scale | Unit |
|--------------|------------------------------------|-----------------|------|
| `plotID` | Sampling unit identifier | categorical | — |
| `richness` | Richness of understorey arthropod functional groups | integer (count) | — |
| `shannon` | Shannon diversity of understorey arthropod functional groups | numeric (continuous) | — |
| `siteID` | Site identifier | categorical | — |
| `TBA` | Total basal area of the standing trees | numeric (continuous) | m² ha⁻¹ |
| `QMD` | Quadratic mean diameter of the standing trees | numeric (continuous) | cm |
| `GINI` | Gini coefficient of the diameters of the standing trees | numeric (index, 0–1) | — |
| `IBP_TOT` | Index of Biodiversity Potential total score | numeric (index, 0–50) | — |
| `Trems_N_type` | Number of Tree-Related Microhabitat types | integer (count) | — |
| `Trems_Sum` | Total abundance of Tree-Related Microhabitats | integer (count) | — |
| `CC` | Canopy cover | numeric (proportion, 0–1) | — |
| `SC` | Shrub cover | numeric (proportion, 0–1) | — |
| `HC` | Herb cover | numeric (proportion, 0–1) | — |
| `tree_richness_raw` | Number of tree species | integer (count) | — |
| `habitat` | Habitat type | categorical | — |

## Contact Information

For any questions or issues, please contact Lorenzo Balducci -
<lorenzo.balducci@uniroma1.it>.
