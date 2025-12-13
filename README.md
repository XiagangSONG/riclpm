# RICLPM: Random Intercept Cross-Lagged Panel Models in R

[![CRAN status](https://www.r-pkg.org/badges/version/RICLPM)](https://CRAN.R-project.org/package=RICLPM)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
**RICLPM** is an R package designed to streamline the specification, estimation, and visualization of **Random Intercept Cross-Lagged Panel Models (RI-CLPM)** and traditional **CLPMs**. 

It serves as a user-friendly wrapper around the powerful `lavaan` package, automating the tedious process of writing complex syntax while retaining the flexibility to extend models with custom paths (e.g., time-invariant covariates).

## 📦 Key Features

* **Automated Syntax Generation**: Automatically writes `lavaan` syntax for RI-CLPM and CLPM based on your variable names.
* **Flexible Extensions**: Easily add covariates or custom constraints using the `add` argument without rewriting the whole model.
* **Publication-Ready Plots**: Generate clear path diagrams with `plot_riclpm()`, supporting custom labels and simplified views.
* **Tidy Results**: Extract clean, organized tables of coefficients (Autoregressive, Cross-lagged, etc.) using `riclpm_coefs()`.

## 🛠 Installation

You can install the development version of RICLPM from GitHub with:

```r
# install.packages("devtools")
devtools::install_github("XiagangSong/RICLPM")
```

## 🚀 Quick Start
### 1. Load Package and Data
The package comes with simulated datasets (riclpm_data and riclpm_z_data) to help you get started.
```r
library(RICLPM)
library(lavaan)
```
Load example data (5 waves of X and Y)
```r
data(riclpm_data)
head(riclpm_data)
```

### 2. Fit a Basic RI-CLPM
Specifying a model is simple. You just need to provide the column names for your X and Y variables across time.

**Define variable names**
```r
var_x <- paste0("X", 1:5)
var_y <- paste0("Y", 1:5)
```
**Fit the model**
```r
fit <- fit_riclpm(
  data = riclpm_data,
  var_x = var_x,
  var_y = var_y,
  random_intercept = TRUE  # Set to FALSE for traditional CLPM
)
```
**View summary**
```r
summary(fit, standardized = TRUE)
```
### 3. Extract Clean Coefficients
Instead of sifting through lavaan’s massive output, use 'riclpm_coefs()' to get a tidy table of the most important paths.

**Get tidy results**
```r
results <- riclpm_coefs(fit)
print(results)
```

| Type | Relation | Est | SE | Std | p | Sig |
|------|----------|-----|----|-----|----|-----|
| RI Covariance | RI_x <-> RI_y | 0.259 | 0.011 | 0.415 | 0.000 | *** |
| RI Variance | RI_x <-> RI_x | 1.522 | 0.032 | 1.000 | 0.000 | *** |
| RI Variance | RI_y <-> RI_y | 0.257 | 0.007 | 1.000 | 0.000 | *** |
| Cross-Lagged (X->Y) | x1 -> y2 | -0.011 | 0.007 | -0.022 | 0.142 | |
| Cross-Lagged (X->Y) | x2 -> y3 | 0.006 | 0.009 | 0.011 | 0.482 | |
| Cross-Lagged (X->Y) | x3 -> y4 | 0.021 | 0.009 | 0.031 | 0.026 | * |
| Cross-Lagged (X->Y) | x4 -> y5 | 0.032 | 0.008 | 0.052 | 0.000 | *** |
| Cross-Lagged (Y->X) | y1 -> x2 | -0.031 | 0.025 | -0.018 | 0.215 | |
| Cross-Lagged (Y->X) | y2 -> x3 | -0.044 | 0.030 | -0.023 | 0.138 | |
| Cross-Lagged (Y->X) | y3 -> x4 | 0.048 | 0.025 | 0.027 | 0.055 | |
| Cross-Lagged (Y->X) | y4 -> x5 | 0.064 | 0.020 | 0.042 | 0.002 | ** |
| Autoregressive (X) | x1 -> x2 | 0.074 | 0.015 | 0.078 | 0.000 | *** |
| Autoregressive (X) | x2 -> x3 | 0.065 | 0.016 | 0.064 | 0.000 | *** |
| Autoregressive (X) | x3 -> x4 | 0.111 | 0.016 | 0.105 | 0.000 | *** |
| Autoregressive (X) | x4 -> x5 | 0.173 | 0.014 | 0.179 | 0.000 | *** |
| Autoregressive (Y) | y1 -> y2 | 0.030 | 0.014 | 0.034 | 0.027 | * |
| Autoregressive (Y) | y2 -> y3 | 0.035 | 0.018 | 0.030 | 0.052 | |
| Autoregressive (Y) | y3 -> y4 | 0.135 | 0.015 | 0.119 | 0.000 | *** |
| Autoregressive (Y) | y4 -> y5 | 0.141 | 0.013 | 0.143 | 0.000 | *** |
| Concurrent Covariance | x1 <-> y1 | 0.116 | 0.015 | 0.109 | 0.000 | *** |
| Concurrent Covariance | x2 <-> y2 | 0.096 | 0.014 | 0.107 | 0.000 | *** |
| Concurrent Covariance | x3 <-> y3 | 0.175 | 0.016 | 0.165 | 0.000 | *** |
| Concurrent Covariance | x4 <-> y4 | 0.249 | 0.017 | 0.199 | 0.000 | *** |
| Concurrent Covariance | x5 <-> y5 | 0.232 | 0.015 | 0.198 | 0.000 | *** |


### 4. Visualize the Model
Generate a path diagram to visualize the dynamics.

**Basic plot with custom labels**
```r
plot_riclpm(
  fit, 
  lab_x = "Depression", 
  lab_y = "Anxiety", 
  standardized = TRUE
)
```

![alt text](image.png)

**Simplified view (hides observed variables to focus on latent dynamics)**
```r
plot_riclpm(fit, plot_type = "simplified")
```
![alt text](image-1.png)


## 💡 Advanced Usage: Adding Covariates
One of the most powerful features of RICLPM is the ability to include time-invariant covariates (e.g., Gender, Age) predicting random intercepts or initial levels.

### Workflow:

Use the covariates argument to preserve the column in the dataset.

Use the add argument to specify the regression paths using standard lavaan syntax.

Note: Internal variable names are standardized:

Random Intercepts: RI_x, RI_y

Latent Within-Person Factors: lx1, ly1...

### Load data with covariates (z1)
```r
data(riclpm_z_data)
```
### Define custom syntax: Z1 predicts Random Intercepts
```r
my_syntax <- "
            RI_x ~ z1
            RI_y ~ z1
            "
```
### Fit model with covariates
```r
fit_cov <- fit_riclpm(
  data = riclpm_z_data,
  var_x = paste0("x", 1:5),
  var_y = paste0("y", 1:5),
  covariates = "z1",   # Key step: Keeps 'z1' in the data
  add = my_syntax      # Key step: Adds the regression paths
)
```
### Check results for Z1
```r
riclpm_coefs(fit_cov)
```

## 📚 Function Reference
### `fit_riclpm()`
Main function for fitting RI-CLPM/CLPM models.

### fit_riclpm() Function Arguments

| Argument | Type | Description |
|----------|------|-------------|
| `data` | data frame | A data frame in wide format (one row per participant) |
| `var_x` | character vector | Column names for variable X (ordered by time) |
| `var_y` | character vector | Column names for variable Y (ordered by time) |
| `random_intercept` | logical | **TRUE** (default): Fits RI-CLPM (separates stable between-person variance)<br>**FALSE**: Fits traditional CLPM |
| `constrain_ar_x` | logical | If TRUE, constrains autoregressive paths for X to be equal across time |
| `constrain_ar_y` | logical | If TRUE, constrains autoregressive paths for Y to be equal across time |
| `constrain_cl_xy` | logical | If TRUE, constrains cross-lagged paths (X → Y) to be equal across time |
| `constrain_cl_yx` | logical | If TRUE, constrains cross-lagged paths (Y → X) to be equal across time |
| `constrain_cov` | logical | If TRUE, constrains residual covariances to be equal across time |
| `covariates` | character vector | Names of control variables (e.g., `c("gender", "age")`)<br>*Note: This only preserves the data. Use `add` to specify paths* |
| `add` | character string | Additional lavaan syntax to be appended to the model<br>Use internal names (e.g., `RI_x`) for model variables and original names for covariates |
| `missing` | character | Missing data handling (e.g., `"listwise"`, `"fiml"`)<br>Default is `"listwise"` |
| `estimator` | character | Estimator to use (e.g., `"ML"`, `"MLR"`)<br>Default is `"ML"` |
| `return_lavaan_syntax` | logical | If TRUE, returns the generated syntax string instead of running the model |
| `...` | - | Additional arguments passed to `lavaan` |

### Internal Variable Names for Custom Syntax

When using the `add` argument, refer to these internal variable names:

- **Random Intercepts**: `RI_x`, `RI_y`
- **Latent within-person factors**: `lx1`, `lx2`, ... and `ly1`, `ly2`, ... (for RI-CLPM)
- **Observed variables**: Use original column names from your dataset
- **Covariates**: Use original column names as specified in `covariates`

### `riclpm_coefs()`
Extracts and organizes model coefficients in a tidy format.

| Argument | Description |
|----------|-------------|
| `object` | A `lavaan` object returned by the `fit_riclpm` function.|
| `digits` | Integer. Number of decimal places for rounding results. Default is 3. |

### `plot_riclpm()`
Generates path diagrams for model visualization.

| Argument | Description |
|----------|-------------|
| `object` | A `lavaan` object returned by `fit_riclpm`. |
| `plot_type` | Character.<br>- `"basic"` (Default): Shows all variables (Observed + Latent)<br>- `"simplified"`: Hides observed variables to focus on between/within latent dynamics |
| `standardized` | Logical. If `TRUE`, plots standardized coefficients (`std.all`). Default is `FALSE`. |
| `edge_black` | Logical. If `TRUE`, converts all edges to black (for B/W publication). |
| `digits` | Integer. Number of decimal places for coefficients. Default is `2`. |
| `label_cex` | Numeric. Scaling factor for edge labels (coefficients). Default is `1`. |
| `lab_x` | Character. Custom label to replace generic 'x'/'lx' (e.g., `"Dep"`). |
| `lab_y` | Character. Custom label to replace generic 'y'/'ly' (e.g., `"Sleep"`). |
| `...` | Additional arguments passed to `semPaths`. |


## 🤝 Contributing

Contributions are welcome! Please feel free to:
- Submit bug reports and feature requests via GitHub Issues
- Fork the repository and submit pull requests
- Share examples of how you're using the package

## 📄 License

This project is licensed under the MIT License.

## 👤 Author
**Xiagang Song**  
📚 Shihezi University | East China University of Science and Technology, Department of Sociology  
📧 18859197076@163.com