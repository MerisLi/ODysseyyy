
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

\### Raw Data

``` r
data("NewTECAN_rawOutput_List") ##This is a list of data frames from every kinetic cycle.
```

<figure>
<img src="example/data_raw.png" alt="Raw output sample" />
<figcaption aria-hidden="true">Raw output sample</figcaption>
</figure>

\### Clean Data with `cleaner_T`

``` r
df_cleaned <- cleaner_T(NewTECAN_rawOutput_List) 
```

<figure>
<img src="example/data_cleaned.png"
alt="All cycles are combined to a single data fram" />
<figcaption aria-hidden="true">All cycles are combined to a single data
fram</figcaption>
</figure>

\### Add keys, pivot it longer, and generate a rough plot with
`pivot_and_plot`

``` r
data("well_reference") #Make your key in Excel
df_with_key<-pivot_and_plot(df_cleaned, well_reference) #Now your data is in an analyzable format!!  
```

<img src="man/figures/README-unnamed-chunk-4-1.png" alt="" width="100%" />

<figure>
<img src="example/data_analyzable.png" alt="Analyzable data" />
<figcaption aria-hidden="true">Analyzable data</figcaption>
</figure>
