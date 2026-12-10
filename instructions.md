# Instructions

This repository contains the study package code for the DARWIN EU study.

## Set up R

1. Install R and RStudio following the OHDSI HADES setup guidance: <https://ohdsi.github.io/Hades/rSetup.html>.
2. Clone this repository.
3. Open the `EUPAS106685.Rproj` file in RStudio.
4. Install `renv` if needed:

```r
install.packages("renv")
```

5. Restore the package library:

```r
renv::restore()
```

6. Install the package from the RStudio Build pane.

## Run the Study

The public run script is [extras/codeToRun.R](extras/codeToRun.R). Update the database connection, CDM schema, write schema, CDM name, output directory, and minimum cell count values for your local environment before running the script.

The script writes study output to the configured local output directory. Do not commit generated results, logs, database credentials, or local environment files to this repository.
