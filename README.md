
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

## Example

This is an example workflow:

``` r
library(ODysseyyy)

#Step1: Copy and paste the area containing data (ie. only the well columns, excluding the plate maps, method, etc.) in the raw output into a new Excel worksheet.

##If you're using the NEW TECAN and having multiple measurements (=kinetic loops), each measurement should be saved in a seperate Excel worksheet, as they are displayed in separate tables in the raw output. 

#Step2: Use readxl::read_xlsx(path, sheet="_") to import the dataframe. If there are multiple measurements, save the sheets into a list using list(first_1.5h, second_15h).

data("NewTECAN_rawOutput_List") ##This is a list for demonstration.

#Step3: Clean the dataframe with `cleaner_T. No matter how many measurements you have, this function will return a single dataframe containing the all measurements with standardized time stamps and data format.
df_cleaned <- cleaner_T(NewTECAN_rawOutput_List) 

#Step4: Create your well reference in Excel and import it with readxl::read_xlsx().
data("well_reference") ##This is a dataframe for demonstration.

#Step5: Call `pivot_and_plot` to join the key to the cleaned dataframe and turn it to a easy-to-plot style. It will also generate rough plots of each experimental group (trial).
df_with_key<-pivot_and_plot(df_cleaned, well_reference) 
```

<img src="man/figures/README-example-1.png" alt="" width="100%" />

``` r
##The function has a built-in `makekey()` function. You can also call it to save the key separately. Run: key<-makekey(well_reference).

#Step6: Summarize the average OD across replicates with `summarize_replicates`.
df_summ<-summarize_replicates(df_with_key)

#Step7: Use `plot_summary` to visualize the average OD across replicates. You may at least define the experimental group (trial) and the title of the plot. 
plot_summary(df_summ, trials = "F", title = "date_strain_treatment_Kiling Curve_SAMPLE")
```

<img src="man/figures/README-example-2.png" alt="" width="100%" />

``` r

#Step8: Save your plot with `save_plot`. The dimensions and resolution are all set.
##If you want to save the plot to your current working directory, you don't need to add file path to the file name, just using "plot_name.png".
sample_p<- plot_summary(df_summ, trials = "F", title = "date_strain_treatment_Kiling Curve_SAMPLE")
save_plot("./plot/date_strain_name_SAMPLE.png", plot=sample_p)
```
