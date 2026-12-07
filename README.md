## Can Centralized Irrigation Projects Enhance Farmers' Economic and Social Resilience? Evidence from Karnataka, India

Replication code for the paper. The scripts build the analysis datasets from the survey, interview and remote-sensing data, and reproduce the tables, figures and statistics reported in the paper.

### Authors and citation

**Authors:** [TO BE ADDED]

**Paper status / citation:** [TO BE ADDED]

### Repository contents

| File | Description |
|---|---|
| `article_data_preparation.R` | Loads the source data and builds the cleaned data frames used in the analysis. |
| `article_data_result.R` | Uses the data frames created by the preparation script to produce all results reported in the paper. |
| `ramthal_article.Rproj` | RStudio project file. |

### Data

The data are available at Harvard Dataverse: https://doi.org/10.7910/DVN/HCXNQL
(currently a private draft, accessible to co-authors only; it will become public upon publication)

**⚠️ Important – downloading the Stata files**

The repository converts `.dta` files to a tab-delimited format for online display.

When downloading `rmtl_baseline2016` and `rmtl_endline2022`, choose **Original File Format**.

The tab-delimited version:
- cannot be read by the R code (`haven::read_dta`)
- does not include the variable and value labels needed in Stata

The CSV files are not affected.


| Dataset | Format | Size | Description |
|---|---|---|---|
| `rmtl_baseline2016` | Stata (.dta) | 11 MB | Baseline household survey (2016) |
| `rmtl_endline2022` | Stata (.dta) | 36 MB | Endline household survey (2022) |
| `rmtl_midline2018_irrigation` | CSV | 27 KB | Midline survey (2018): irrigation methods |
| `ramthal_interviews_2024` | CSV | 14 KB | Follow-up interviews (2024) |
| `rmtl_16_18_22_sample` | CSV | 68 KB | Sample households across survey rounds (2016, 2018, 2022) |
| `list_crop` | CSV | 3 KB | Crop codes and crop classification |
| `ramthal_distance_boundary_outlets_plots` | CSV | 90 KB | Distances of plots from the project boundary and from water outlets |
| `ramthal_landsat_8_pixel_database` | CSV | 223,600 MB | Landsat 8 pixel-level vegetation indices (NDVI, GVF) |

**Note:** `ramthal_landsat_8_pixel_database` is a large file, but it is needed only for the NDVI regressions in the *Barriers to implementation* section. All other results can be reproduced without it.

Household identifiers are random codes, and plot and household locations are encoded. The data contain no directly identifying information.

### Requirements

- R 4.6.2
- R packages: `haven`, `readr`, `tidyverse` (`dplyr`, `tidyr`, `stringr`, `purrr`, `tibble`), `readxl`, `rstatix`, `broom`, `data.table`, `fixest`, `sjPlot`

### How to run
1. Download the data files from the repository listed above (Stata files in **Original File Format**, see *Data*).
2. Open `ramthal_article.Rproj` in RStudio.
3. In `article_data_preparation.R`, set the file paths in the `SOURCE DATA` section to the location of the downloaded files.
4. Run `article_data_preparation.R`.
5. Run `article_data_result.R` **in the same R session**. The results script does not read files; it uses the data frames created in step 4.

### Map of results

The sections of `article_data_result.R` follow the structure of the paper:

| Section in `article_data_result.R` | Results in the paper |
|---|---|
| Summary statistics | Section *Regional Agricultural Practices*; Figure *Drip irrigation and water source 2016–2022*; Appendix Table *Crop Cultivation Area and Adoption Rates* |
| Balance tests | t-tests of baseline characteristics by treatment group (full sample and southern boundary sample) |
| Impact estimation | Agricultural outcomes; income effects; ownership of assets; education and migration; socio-political views; drip irrigation utilization |
| Cost-benefit analysis | PVC, PVB, NPV, BCR and IRR under regression-based and adoption-simulation scenarios |
| Predictors of drip adoption | Baseline characteristics by adoption status; linear probability models |
| Barriers to implementation | Water supply, infrastructure damage, on-field pipe reconfiguration; proximity to water outlets; NDVI regressions |
| Information, extension and perception | Chapter 4.2.1 |

### License

[TO BE ADDED]
