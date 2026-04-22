# syntax=docker/dockerfile:1.7
# =========================================================
# Stage 1: Builder — install R packages with full toolchain
# =========================================================
FROM rocker/r-ver:4.4.1 AS builder

ENV DEBIAN_FRONTEND=noninteractive \
    R_REPOS=https://packagemanager.posit.co/cran/__linux__/jammy/latest

RUN apt-get update && apt-get install -y --no-install-recommends \
      libcurl4-openssl-dev \
      libssl-dev \
      libxml2-dev \
      libfontconfig1-dev \
      libharfbuzz-dev \
      libfribidi-dev \
      libfreetype6-dev \
      libpng-dev \
      libtiff5-dev \
      libjpeg-dev \
      libcairo2-dev \
      libxt-dev \
      zlib1g-dev \
      libicu-dev \
  && rm -rf /var/lib/apt/lists/*

RUN mkdir -p /opt/R/library
ENV R_LIBS_SITE=/opt/R/library

RUN R -e "options(repos = c(CRAN = Sys.getenv('R_REPOS')), Ncpus = parallel::detectCores()); \
          install.packages(c( \
            'plumber', \
            'httr', \
            'jsonlite', \
            'data.table', \
            'openair', \
            'memoise', \
            'cachem' \
          ), lib = '/opt/R/library')"

# Sanity check — fails the build early if any package is missing
RUN R -e ".libPaths('/opt/R/library'); \
          pkgs <- c('plumber','httr','jsonlite','data.table','openair','memoise','cachem'); \
          invisible(lapply(pkgs, function(p) library(p, character.only = TRUE)))"

# =========================================================
# Stage 2: Runtime — minimal image, no compilers
# =========================================================
FROM rocker/r-ver:4.4.1 AS runtime

ENV DEBIAN_FRONTEND=noninteractive \
    R_LIBS_SITE=/opt/R/library \
    PORT=10000

# Runtime-only libs — no -dev packages, no compiler
RUN apt-get update && apt-get install -y --no-install-recommends \
      libcurl4 \
      libssl3 \
      libxml2 \
      libfontconfig1 \
      libharfbuzz0b \
      libfribidi0 \
      libfreetype6 \
      libpng16-16 \
      libtiff5 \
      libjpeg-turbo8 \
      libcairo2 \
      libxt6 \
      zlib1g \
      curl \
      ca-certificates \
  && apt-get clean \
  && rm -rf /var/lib/apt/lists/*

# Copy compiled packages from builder
COPY --from=builder /opt/R/library /opt/R/library

# Non-root user
RUN useradd --create-home --shell /bin/bash --uid 1001 plumber

WORKDIR /app
COPY --chown=plumber:plumber . /app

# Ensure cache dir is writable
RUN mkdir -p /app/api_cache && chown -R plumber:plumber /app/api_cache

USER plumber

EXPOSE 10000

HEALTHCHECK --interval=30s --timeout=5s --start-period=30s --retries=3 \
  CMD curl -fsS "http://127.0.0.1:${PORT}/health" > /dev/null || exit 1

ENTRYPOINT ["R", "-e", \
  "pr <- plumber::plumb('gocems_advanced.R'); pr$run(host='0.0.0.0', port=as.integer(Sys.getenv('PORT', 10000)))"]