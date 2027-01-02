
<!-- README.md is generated from README.Rmd. Please edit that file -->

# bespatial

[![CRAN status](https://www.r-pkg.org/badges/version/bespatial)](https://CRAN.R-project.org/package=bespatial)
[![R-CMD-check](https://github.com/Nowosad/bespatial/workflows/R-CMD-check/badge.svg)](https://github.com/Nowosad/bespatial/actions)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![Codecov test coverage](https://codecov.io/gh/Nowosad/bespatial/branch/main/graph/badge.svg)](https://app.codecov.io/gh/Nowosad/bespatial?branch=main)

The goal of **bespatial** is to calculate several entropy metrics for spatial data inspired by Boltzmann’s entropy formula.
It includes methods for landscape mosaics (Cushman 2016, 2018; Zhao and Zhang 2019), landscape gradients (Gao, Zhang, and Li 2017, 2018; Gao and Li 2019; Cushman 2021), and point patterns (Cushman 2021).

## Installation

You can install the released version of **bespatial** from [CRAN](https://CRAN.R-project.org/package=bespatial).

``` r
install.packages("bespatial")
```

You can also install **bespatial** from [R-universe](https://nowosad.r-universe.dev/bespatial).

<!-- ``` r -->

<!-- # install.packages("remotes") -->

<!-- remotes::install_github("Nowosad/bespatial") -->

<!-- ``` -->

``` r
install.packages("bespatial",
                 repos = c("https://nowosad.r-universe.dev", "https://cloud.r-project.org"))
```

## Example

Let’s start by attaching relevant packages and reading example data `mosaic`.
Each of the 12 layers in `mosaic` contains 128 cells of class 1 and 128 cells of class 2.
The layers have the same composition but different spatial configurations.

``` r
library(terra)
library(bespatial)
mosaic = rast(system.file("raster/mosaic.tif", package = "bespatial"))
```

Now, we can calculate a selected metric, for example, Cushman’s configurational entropy for landscape mosaics with `bes_m_cushman()`.
Since all layers have the same composition, we can use the default `independent = FALSE`.
This tells `bes_m_cushman()` to use permutations of the first layer to score all 12 layers.

``` r
set.seed(1804)
ce1 = bes_m_cushman(mosaic, nr_of_permutations = 1000)
plot(mosaic, main = round(ce1$value, 2))
```

<img src="man/figures/README-unnamed-chunk-3-1.png" alt="" width="100%" />

The farther a layer’s total edge length is from the mean across permutations, the lower its score.

## Functions

Each function in this package has a similar name:

- it starts with `bes_`
- next, it is either `m_` for mosaics (categorical rasters), `g_` for gradients (continuous rasters), or `p_` for point patterns (rasters with one value and NAs)
- it ends with the name of the main author of the metric, for example, `cushman`, `zhao`, or `gao`

| Function | Description |
|:---|:---|
| `bes_m_cushman()` | Cushman’s configurational entropy for landscape mosaics (2016, 2018) |
| `bes_m_zhao()` | Zhao’s entropy for landscape mosaics based on the Wasserstein metric (2019) |
| `bes_g_cushman()` | Cushman’s configurational entropy for surfaces (2021) |
| `bes_g_gao()` | Gao’s methods for calculating the Boltzmann entropy of landscape gradients (2017, 2018; 2019) |
| `bes_p_cushman()` | Cushman’s configurational entropy for point patterns (2021) |

`bes_g_gao()` uses the **belg** package (Nowosad and Gao 2020).

<!-- ## Documentation -->

## References

<div id="refs" class="references csl-bib-body hanging-indent" entry-spacing="0">

<div id="ref-cushmanCalculatingConfigurationalEntropy2016a" class="csl-entry">

Cushman, Samuel A. 2016. “Calculating the Configurational Entropy of a Landscape Mosaic.” *Landscape Ecology* 31 (3): 481–89. <https://doi.org/10.1007/s10980-015-0305-2>.

</div>

<div id="ref-cushmanCalculationConfigurationalEntropy2018a" class="csl-entry">

———. 2018. “Calculation of Configurational Entropy in Complex Landscapes.” *Entropy* 20 (4): 298. <https://doi.org/10.3390/e20040298>.

</div>

<div id="ref-cushmanGeneralizingBoltzmannConfigurational2021a" class="csl-entry">

———. 2021. “Generalizing Boltzmann Configurational Entropy to Surfaces, Point Patterns and Landscape Mosaics.” *Entropy* 23 (12): 1616. <https://doi.org/10.3390/e23121616>.

</div>

<div id="ref-gaoAggregationbasedMethodComputing2019b" class="csl-entry">

Gao, Peichao, and Zhilin Li. 2019. “Aggregation-Based Method for Computing Absolute Boltzmann Entropy of Landscape Gradient with Full Thermodynamic Consistency.” *Landscape Ecology* 34 (8): 1837–47. <https://doi.org/10.1007/s10980-019-00854-3>.

</div>

<div id="ref-gaoHierarchybasedSolutionCalculate2017a" class="csl-entry">

Gao, Peichao, Hong Zhang, and Zhilin Li. 2017. “A Hierarchy-Based Solution to Calculate the Configurational Entropy of Landscape Gradients.” *Landscape Ecology* 32 (6): 1133–46. <https://doi.org/10.1007/s10980-017-0515-x>.

</div>

<div id="ref-Gao2018" class="csl-entry">

———. 2018. “An Efficient Analytical Method for Computing the Boltzmann Entropy of a Landscape Gradient.” *Transactions in GIS* 22 (5): 1046–63. <https://doi.org/10.1111/tgis.12315>.

</div>

<div id="ref-nowosadBelgToolCalculating2020" class="csl-entry">

Nowosad, Jakub, and Peichao Gao. 2020. “Belg: A Tool for Calculating Boltzmann Entropy of Landscape Gradients.” *Entropy* 22 (9): 937. <https://doi.org/10.3390/E22090937>.

</div>

<div id="ref-zhaoCalculatingSpatialConfigurational2019a" class="csl-entry">

Zhao, Yuan, and Xinchang Zhang. 2019. “Calculating Spatial Configurational Entropy of a Landscape Mosaic Based on the Wasserstein Metric.” *Landscape Ecology* 34 (8): 1849–58. <https://doi.org/10.1007/s10980-019-00876-x>.

</div>

</div>

## Contribution

Contributions to this package are welcome - let us know if you have any suggestions or spotted a bug.
The preferred method of contribution is through a GitHub pull request.
Feel also free to contact us by creating [an issue](https://github.com/nowosad/bespatial/issues).
