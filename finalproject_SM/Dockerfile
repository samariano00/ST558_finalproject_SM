FROM rstudio/plumber

RUN apt-get update -qq && apt-get install -y libssl-dev libcurl4-gnutls-dev libpng-dev libpng-dev pandoc

RUN R -e "install.packages(c('tidyverse', 'lubridate', 'tidymodels', 'readxl', 'ranger'))"

COPY plumber.R myAPI.R

COPY US_Superstore_data.xls /US_Superstore_data.xls

EXPOSE 8000

ENTRYPOINT ["R", "-e", \
"pr <- plumber::plumb('myAPI.R'); pr$run(host='0.0.0.0', port=8000)"]