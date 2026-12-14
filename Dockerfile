FROM rocker/shiny:4.5.3

# Install nginx, supervisor, and additional system dependencies for spatial packages
RUN apt-get update && apt-get install -y \
    nginx \
    supervisor \
    libcurl4-gnutls-dev \
    libxml2-dev \
    libgdal-dev \
    libproj-dev \
    libgeos-dev \
    libudunits2-dev \
    libnetcdf-dev \
    libsqlite3-dev \
    libssl-dev \
    libfontconfig1-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    libfreetype6-dev \
    libpng-dev \
    libtiff5-dev \
    libjpeg-dev \
    # Additional dependencies for terra and geodata
    libgeos++-dev \
    libgeos-c1v5 \
    gdal-bin \
    proj-bin \
    libproj-dev \
    cmake \
    build-essential \
    # Rust dependencies for gifski package
    curl \
    && rm -rf /var/lib/apt/lists/*

# Install Rust (required for gifski package used by climateR)
RUN curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y
ENV PATH="/root/.cargo/bin:${PATH}"

# Set environment variables for spatial libraries
ENV GDAL_CONFIG=/usr/bin/gdal-config
ENV PROJ_LIB=/usr/share/proj

# Packages install from the base image's default repo (Posit Package Manager pre-built
# Ubuntu binaries), which is far faster than compiling from cran.rstudio.com sources.
# Install basic CRAN packages first (excluding problematic spatial ones)
RUN R -e "install.packages(c('shiny', 'tidyverse', 'shinyWidgets', 'DT', 'stringr', 'readxl', 'shinyjs', 'rrapply', 'data.table', 'shinydashboard', 'bslib', 'dplyr', 'ggplot2', 'remotes','DBI','duckdb'), dependencies=TRUE)"

# Install sf package separately (terra dependency)
RUN R -e "install.packages('sf', configure.args='--with-proj-lib=/usr/lib/x86_64-linux-gnu/ --with-proj-include=/usr/include/')"

# Install terra package with specific configuration
RUN R -e "install.packages('terra')"

# Install geodata package
RUN R -e "install.packages('geodata', dependencies=TRUE)"

# Install gifski package (requires Rust)
RUN R -e "install.packages('gifski')"

# Install remaining spatial packages
RUN R -e "install.packages(c('leaflet', 'leafpop'), dependencies=TRUE)"

# Install GitHub packages using remotes
RUN R -e "remotes::install_github('mikejohnson51/AOI')"
RUN R -e "remotes::install_github('mikejohnson51/climateR')"

# Copy configurations first
COPY shiny-server.conf /etc/shiny-server/shiny-server.conf
COPY nginx/conf.d/default.conf /etc/nginx/nginx.conf
COPY supervisor.conf /etc/supervisor/conf.d/supervisord.conf

# Remove the demo apps rocker/shiny ships (01_hello, sample-apps, ...) so they aren't public
RUN rm -rf /srv/shiny-server/*

# Copy HTML and CSS
COPY nginx/html/ /usr/share/nginx/html/
COPY nginx/html/www/css/shared-colors.css /srv/shiny-server/plant-selection/www/shared-colors.css
# Provenancing unpublished 2026-10-13
# COPY nginx/html/www/css/shared-colors.css /srv/shiny-server/provenancing/www/shared-colors.css

# Copy apps LAST
COPY shiny-apps/plant-selection/ /srv/shiny-server/plant-selection/
# Provenancing unpublished 2026-10-13
# COPY shiny-apps/provenancing/ /srv/shiny-server/provenancing/

# Set proper permissions
RUN chown -R shiny:shiny /srv/shiny-server/ && \
    chown -R www-data:www-data /usr/share/nginx/html && \
    mkdir -p /var/log/nginx && \
    touch /var/log/nginx/access.log /var/log/nginx/error.log && \
    chown www-data:www-data /var/log/nginx/*

EXPOSE 80
CMD ["/usr/bin/supervisord", "-c", "/etc/supervisor/conf.d/supervisord.conf"]