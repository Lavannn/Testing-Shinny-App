FROM rocker/shiny:latest

# Install system dependencies
RUN apt-get update && apt-get install -y \
    libssl-dev \
    libcurl4-openssl-dev \
    libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

# Install required R packages
RUN Rscript -e "install.packages(c( \
    'shiny', \
    'DT', \
    'lubridate', \
    'dplyr', \
    'readr', \
    'shinydashboard', \
    'shinyjs' \
), repos='https://cloud.r-project.org')"

# Copy your Shiny app into the container
COPY app.R /srv/shiny-server/

EXPOSE 3838

CMD ["/usr/bin/shiny-server"]
