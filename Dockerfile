# iMESc in Docker: the app and all its packages are inside the image (nothing is downloaded when it starts)
#   docker build -t vieiradc/imesc .
#   docker run --rm -p 3838:3838 vieiradc/imesc      then open http://127.0.0.1:3838/
ARG R_VERSION=4.5.1
FROM rocker/shiny:${R_VERSION}

# System libraries required by the R packages (the list checked by inst/R/install.R)
RUN apt-get update && \
    apt-get install -y --no-install-recommends \
    build-essential gfortran cmake pkg-config \
    libfontconfig1-dev libfreetype-dev libharfbuzz-dev libfribidi-dev libpng-dev zlib1g-dev \
    libssl-dev libcurl4-openssl-dev libxml2-dev libabsl-dev libnlopt-dev libglpk-dev \
    libgdal-dev gdal-bin libgeos-dev libproj-dev libsqlite3-dev libudunits2-dev \
    libmagick++-dev gsfonts pandoc \
    && rm -rf /var/lib/apt/lists/*

# R packages: the same list and minimum versions as the app (install_imesc), as Ubuntu binaries from
# the latest snapshot of the Posit Package Manager (the rocker image pins an older date, which may lack
# the minimum versions); the build fails if any is missing
ARG CRAN=https://p3m.dev/cran/__linux__/noble/latest
COPY inst/R/install.R /tmp/install.R
RUN Rscript -e "source('/tmp/install.R'); r <- install_imesc(repo = '${CRAN}'); bad <- r[['package']][!r[['installed']] | !r[['version_ok']]]; if (length(bad)) { message('Missing: ', paste(bad, collapse = ', ')); quit(status = 1) }"

# The app
WORKDIR /home/shiny-app
COPY app.R ./
COPY inst ./inst
COPY www ./www

EXPOSE 3838
CMD ["Rscript", "-e", "message('Access iMESc in http://127.0.0.1:3838/'); shiny::runApp('/home/shiny-app', port = 3838, host = '0.0.0.0', launch.browser = FALSE)"]
