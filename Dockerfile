FROM rocker/verse:4.4

RUN apt-get update && apt-get install -y --no-install-recommends \
    libcurl4-openssl-dev libssl-dev libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

RUN R -e "install.packages(c('DBI', 'RSQLite', 'arrow', 'fs', 'jsonlite', 'digest', 'httr2', 'tidyRSS', 'rvest', 'cli', 'scales', 'pkgdown', 'covr', 'rcmdcheck'), repos='https://cloud.r-project.org')"

COPY . /pkg
WORKDIR /pkg

# Установить пакет в системную библиотеку
RUN R -e "roxygen2::roxygenise('/pkg'); devtools::install('/pkg')"

CMD ["Rscript", "-e", "library(spacecyberincidents); data(incidents_verified); plot_eda()"]