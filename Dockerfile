FROM rocker/verse:4.4

RUN install2.r --error \\
    devtools roxygen2 testthat covr pkgdown rcmdcheck here \\
    dplyr ggplot2 stringr DBI RSQLite httr2 tidyRSS digest arrow \\
    knitr rmarkdown cli fs jsonlite lubridate purrr readr rlang rvest scales tibble tidyr

COPY . /pkg
WORKDIR /pkg

RUN R -e "roxygen2::roxygenise()" && \\
    R -e "rcmdcheck::rcmdcheck(args = '--no-manual', error_on = 'warning')"
