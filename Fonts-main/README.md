# Install locally & Run

## Directly from GitHub

Install directly from github with the following code:

``` r
devtools::install_github("https://github.com/bruigtp/Fonts.git")
library(Fonts) 
run_app() 
```

## Clone it from GitHub

To clone the repository as an RStudio project on your local machine:

1. In RStudio, click New Project.

2. Select Version Control, then choose Git.

3. In Clone Git Repository, enter the repository URL:
   https://github.com/bruigtp/Fonts.git


Once the project is created, install the app using:

``` r
remotes::install_local()
library(Fonts) 
run_app() 
```

To publish the app:

``` r
options(rsconnect.packrat = TRUE)
rsconnect::deployApp()
```

### Run Without Installation

Alternatively, you can run the app without installing it:

``` r
golem::detach_all_attached()
golem::document_and_reload()
run_app()
```

# Folder structure

This repository follows the folder structure provided by the <a href = "https://engineering-shiny.org/golem.html">golem</a> R package. The main folders are:

- `R/` contains the R code for the app

- `data/` contains the already processed data that is loaded into the app

- `dev/` contains the information for starting, developing, deploying and running the app

- `inst/` contains all the external files such as the images and the book of styles 

