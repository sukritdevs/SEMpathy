# Hosting image for Hugging Face Spaces (free CPU tier: 2 vCPU / 16 GB RAM).
#
# Layers are ordered slowest-to-fastest-changing so that day-to-day edits to
# app.R / R/ only rebuild the last COPY layer (seconds), while the package
# install layer is reused as long as install_dependencies.R is unchanged.
FROM rocker/r-ver:4.5.1

RUN apt-get update && apt-get install -y --no-install-recommends \
      gfortran libblas-dev liblapack-dev \
      libcurl4-openssl-dev libssl-dev libxml2-dev libgit2-dev \
      libcairo2-dev libxt-dev libfontconfig1-dev libfreetype6-dev \
      libharfbuzz-dev libfribidi-dev libpng-dev libjpeg-dev libtiff-dev \
      libglpk-dev libgmp-dev libnlopt-dev libicu-dev \
      pandoc zip unzip \
    && rm -rf /var/lib/apt/lists/*

RUN echo 'options(Ncpus = 4)' >> "$(R RHOME)/etc/Rprofile.site"

WORKDIR /app

# 1) Packages: single source of truth is the project's own install script.
COPY install_dependencies.R .
RUN Rscript install_dependencies.R

# 2) Fail the build (not the running app) if an Import is missing.
COPY DESCRIPTION .
COPY deploy/check_deps.R deploy/check_deps.R
RUN Rscript deploy/check_deps.R

# 3) The app itself -- the only layer that changes on a normal commit.
RUN useradd -m -u 1000 user
COPY --chown=user . /app
USER user
ENV HOME=/home/user

EXPOSE 7860
CMD ["R", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = 7860)"]
