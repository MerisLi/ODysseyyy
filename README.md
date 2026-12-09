
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ODysseyyy

<!-- badges: start -->

<!-- badges: end -->

The goal of ODysseyyy is to take the raw outputs of the TECAN Spark®
(NEW) and TECAN Infinite® M1000 (OLD) Plate Reader, clean up the
dataset, and plot the OD over time of each well or replicate.

## Installation

You can install the development version of dataEditor from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("MerisLi/ODysseyyy")
```

<figure>
<img src="example/ODysseyyy_flow_chart.png" alt="Package Overview" />
<figcaption aria-hidden="true">Package Overview</figcaption>
</figure>

## Example

``` r
library(ODysseyyy)

data("NewTECAN_rawOutput_List")
df_cleaned <- cleaner_T(NewTECAN_rawOutput_List) 
```

<figure>
<img src="example/data_raw.png" alt="Raw Data" />
<figcaption aria-hidden="true">Raw Data</figcaption>
</figure>

<figure>
<img src="example/data_cleaned.png" alt="Clean Data" />
<figcaption aria-hidden="true">Clean Data</figcaption>
</figure>

<figure>
<img src="example/data_analyzable.png" alt="Analyzable Data" />
<figcaption aria-hidden="true">Analyzable Data</figcaption>
</figure>
