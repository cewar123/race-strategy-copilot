FROM rocker/shiny:4.4.2

ENV DEBIAN_FRONTEND=noninteractive \
    RENV_CONFIG_AUTOLOADER_ENABLED=FALSE

RUN apt-get update && apt-get install -y --no-install-recommends \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /srv/race-strategy-copilot

RUN Rscript -e "install.packages(c('shiny','bslib','plotly','fontawesome','readxl','callr'), repos='https://cloud.r-project.org')"

COPY DESCRIPTION NAMESPACE LICENSE ./
COPY R ./R
COPY app ./app
COPY data ./data
COPY reports ./reports

RUN R CMD INSTALL --no-multiarch .

EXPOSE 7860

CMD ["Rscript", "-e", "shiny::runApp('app', host = '0.0.0.0', port = as.integer(Sys.getenv('PORT', '7860')))"]
