# Use the official Plumber base image (includes R + Plumber pre-installed)
FROM rstudio/plumber

# Install system dependencies needed by openair and tidyverse
RUN apt-get update && apt-get install -y \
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
    && apt-get clean

# Install all required R packages
RUN R -e 'install.packages(c( \
    "httr", \
    "jsonlite", \
    "data.table", \
    "openair", \
    "memoise", \
    "cachem" \
), repos="https://cloud.r-project.org")'

# Copy all your project files into the container
COPY . /app

# Set the working directory inside the container
WORKDIR /app

# Expose port 10000 (this is what Render uses)
EXPOSE 10000

# Start the Plumber API when the container runs
# Reads PORT from environment (Render sets this automatically)
ENTRYPOINT ["R", "-e", \
    "pr <- plumber::plumb('gocems_advanced.R'); pr$run(host='0.0.0.0', port=as.integer(Sys.getenv('PORT', 10000)))"]
