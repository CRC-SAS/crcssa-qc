
##################################################################
##                           README                             ##
##################################################################
## Este Dockerfile permite crear un contendor que ...           ##
## OBS: el contenedor creado con este Dockerfile, utiliza cron  ##
## para correr scripts R que redireccionan su salida a stdout.  ##
##################################################################



###########################
## Set GLOBAL BUILD ARGS ##
###########################

# Set R version
ARG R_VERSION="4.3"

# Set CRC-SAS QC HOME
ARG QCD_HOME="/opt/crcssa-qc"

# Set configuration files
ARG CONFIG_QC="configuracion_control_calidad_convencionales.yml"
ARG CONFIG_AP="configuracion_estadisticas_anomalias_predicciones_espaciales.yml"

# Set Git Commit HASH
ARG GIT_COMMIT_HASH="unspecified"



#################################
## Stage 1: Install R packages ##
#################################

# Create image
FROM rocker/r-ver:${R_VERSION} AS r_builder

# Set environment variables
ARG DEBIAN_FRONTEND=noninteractive

# Install OS packages
RUN apt-get --quiet --assume-yes update && \
    apt-get --quiet --assume-yes upgrade && \
    apt-get --quiet --assume-yes --no-install-recommends install \
        build-essential \
        # to install RPostgres (R)
        # to install RPostgreSQL (R)
        libpq-dev \
        # to install httr (R)
        # to install anomalize (R)
        libcurl4-openssl-dev \
        # to install anomalize (R)
        libssl-dev \
        # to install sf (R)
        # to install terra, a dependency of sf (R)
        libgdal-dev libgeos-dev libproj-dev \
        # to install classInt, a dependency of sf (R)
        gfortran \
        # to install units, a dependency of sf (R)
        libudunits2-dev \
        # to install redux (R)
        libhiredis-dev && \
    rm -rf /var/lib/apt/lists/*

# Install R packages
RUN R -e "options(warn=2); install.packages('anomalize', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('dplyr', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('dbplyr', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('DBI', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('fields', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('fitdistrplus', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('fs', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('futile.logger', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('furrr', verbose=T, quiet=T, keep_outputs='/tmp/')"
RUN R -e "options(warn=2); install.packages('glue', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('ggplot2', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('gstat', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('here', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('httr', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('iterators', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('jsonlite', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('KScorrect', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('logspline', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('lubridate', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('lmomco', verbose=T, quiet=T, keep_outputs='/tmp/')"
RUN R -e "options(warn=2); install.packages('magrittr', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('mgcv', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('pool', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('purrr', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('R.utils', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('R6', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('redux', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('rlang', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('RPostgres', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('RPostgreSQL', verbose=T, quiet=T, keep_outputs='/tmp/')"
RUN R -e "options(warn=2); install.packages('sf', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('sp', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('stlplus', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('stringr', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('tbl2xts', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('testthat', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('tibble', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('tibbletime', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('tidyr', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('xts', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('yaml', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('zoo', verbose=T, quiet=T, keep_outputs='/tmp/')"
# Paquetes archivos el 2023, pero que no tienen un reemplazo!! Se los instalada desde archive!!
RUN R -e "options(warn=2); install.packages('devtools', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); devtools::install_version('insol', version = '1.2.2', verbose=T, quiet=T, keep_outputs='/tmp/')"
# Paquetes relaciones con la paralelización de tareas
RUN R -e "options(warn=2); install.packages('cluster', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('foreach', verbose=T, quiet=T, keep_outputs='/tmp/')" \
#&& R -e "options(warn=2); install.packages('parallel', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('doParallel', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('snow', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('doSNOW', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('future', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('doFuture', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('progress', verbose=T, quiet=T, keep_outputs='/tmp/')" \
 && R -e "options(warn=2); install.packages('progressr', verbose=T, quiet=T, keep_outputs='/tmp/')"



##############################################
## Stage 2: Copy the R installation folders ##
##############################################

# Create image
FROM rocker/r-ver:${R_VERSION} AS r_final

# Set environment variables
ARG DEBIAN_FRONTEND=noninteractive

# Install OS packages
RUN apt-get --quiet --assume-yes update && \
    apt-get --quiet --assume-yes upgrade && \
    apt-get --quiet --assume-yes --no-install-recommends install \
        # to be able to use utils::download.file with method="wget" (R)
        wget \
        # to be able to use RPostgres (R)
        # to be able to use RPostgreSQL (R)
        libpq-dev \
        # to be able to use httr (R)
        # to be able to use anomalize (R)
        libcurl4-openssl-dev \
        # to be able to use anomalize (R)
        libssl-dev \
        # to be able to use sf (R)
        libgdal-dev libgeos-dev libproj-dev \
        # to be able to import and use units (R)
        libudunits2-dev \
        # to be able to use redux (R)
        libhiredis-dev && \
    rm -rf /var/lib/apt/lists/*

# Install R packages from r_builder
# https://forums.docker.com/t/using-multi-stage-docker-build-for-slimming-down-images-with-r-dependency/67967
RUN mkdir -p /usr/local/lib/R \
             /usr/local/lib/R/site-library
COPY --from=r_builder /usr/local/bin/R /usr/local/bin/R
COPY --from=r_builder /usr/local/bin/Rscript /usr/local/bin/Rscript
COPY --from=r_builder /usr/local/lib/R /usr/local/lib/R
COPY --from=r_builder /usr/local/lib/R/site-library /usr/local/lib/R/site-library
COPY --from=r_builder /tmp /tmp

# Set R libs paths (see: https://stat.ethz.ch/R-manual/R-devel/library/base/html/libPaths.html)
ENV R_LIBS="/usr/local/lib/R/library"
ENV R_LIBS_USER="/usr/local/lib/R/site-library"
ENV R_LIBS_SITE="/usr/local/lib/R/site-library"



##########################################
## Stage 3: Install management packages ##
##########################################

# Create image
FROM r_final AS base_image

# Set environment variables
ARG DEBIAN_FRONTEND=noninteractive

# Install OS packages
RUN apt-get --quiet --assume-yes update && \
    apt-get --quiet --assume-yes --no-install-recommends install \
        # install Tini (https://github.com/krallin/tini#using-tini)
        tini \
        # to see process with pid 1
        htop procps \
        # to allow edit files
        vim \
        # to run process with cron
        cron && \
    rm -rf /var/lib/apt/lists/*

# Create utils directory
RUN mkdir -p /opt/utils

# Create script to load environment variables
RUN printf "#!/bin/bash \n\
export \$(cat /proc/1/environ | tr '\0' '\n' | xargs -0 -I {} echo \"{}\") \n\
\n" > /opt/utils/load-envvars

# Create startup/entrypoint script
RUN printf "#!/bin/bash \n\
set -e \n\
\043 https://docs.docker.com/reference/dockerfile/#entrypoint \n\
exec \"\$@\" \n\
\n" > /opt/utils/entrypoint

# Create script to check the container's health
RUN printf "#!/bin/bash \n\
exit 0 \n\
\n" > /opt/utils/check-healthy

# Set minimal permissions to the utils scripts
RUN chmod --recursive u=rx,g=rx,o=rx /opt/utils

# Allows utils scripts to run as a non-root user
RUN chmod u+s /opt/utils/load-envvars

# Setup cron to allow it to run as a non-root user
RUN chmod u+s $(which cron)

# Add Tini (https://github.com/krallin/tini#using-tini)
ENTRYPOINT ["/usr/bin/tini", "-g", "--"]



###########################################
## Stage 4: Create CRC-SAS QC core image ##
###########################################

# Create image
FROM base_image AS crcsas_builder

# Set environment variables
ARG DEBIAN_FRONTEND=noninteractive

# Install OS packages
RUN apt-get --quiet --assume-yes update && \
    apt-get --quiet --assume-yes --no-install-recommends install \
        # to save scripts PID
        # to check container health
        redis-tools && \
    rm -rf /var/lib/apt/lists/*

# Renew ARGs
ARG QCD_HOME
ARG CONFIG_QC
ARG CONFIG_AP
ARG GIT_COMMIT_HASH

# Create work directory
RUN mkdir -p ${QCD_HOME}

# Copy source code files
COPY ./01_control_calidad_convencionales.R ${QCD_HOME}
COPY ./configuracion_control_calidad_convencionales.yml.tmpl ${QCD_HOME}
COPY ./02_estadisticas_anomalias_predicciones_espaciales.R ${QCD_HOME}
COPY ./configuracion_estadisticas_anomalias_predicciones_espaciales.yml.tmpl ${QCD_HOME}
COPY ./parametros_control_calidad_convencionales.yml ${QCD_HOME}

# Copy source code folders
COPY ./lib ${QCD_HOME}/lib
COPY ./tests ${QCD_HOME}/tests

# Create folder to save PIDs
RUN mkdir -p ${QCD_HOME}/run

 # Create folders where to check dependencies
RUN mkdir -p /opt/dependencies/run

# Create folders where to save logs
RUN mkdir -p /opt/logs

# Setup 01_control_calidad_convencionales.R
RUN cp ${QCD_HOME}/${CONFIG_QC}.tmpl ${QCD_HOME}/${CONFIG_QC}
RUN sed -i "s|\${base}/scripts/R/ControlCalidadDatosDiarios|${QCD_HOME}|g" ${QCD_HOME}/${CONFIG_QC} \
 && sed -i "s|\${base}/scripts/R/ActualizacionDatos|/opt/dependencies|g" ${QCD_HOME}/${CONFIG_QC} \
 && sed -i "/lib:/ s|\${base}/|${QCD_HOME}/|g" ${QCD_HOME}/${CONFIG_QC}
RUN sed -i "s|\${db.name}    |\${DB_NAME} |g" ${QCD_HOME}/${CONFIG_QC} \
 && sed -i "s|\${db.user}    |\${DB_USER} |g" ${QCD_HOME}/${CONFIG_QC} \
 && sed -i "s|\${db.password}|\${DB_PASS} |g" ${QCD_HOME}/${CONFIG_QC} \
 && sed -i "s|\${db.host}    |\${DB_HOST} |g" ${QCD_HOME}/${CONFIG_QC} \
 && sed -i "s|\${db.port}    |\${DB_PORT} |g" ${QCD_HOME}/${CONFIG_QC}
RUN sed -i "s|\${max_procesos}|\${MAX_PROCESOS}|g" ${QCD_HOME}/${CONFIG_QC}

# Setup 02_estadisticas_anomalias_predicciones_espaciales.R
RUN cp ${QCD_HOME}/${CONFIG_AP}.tmpl ${QCD_HOME}/${CONFIG_AP}
RUN sed -i "s|\${base}/scripts/R/ControlCalidadDatosDiarios|${QCD_HOME}|g" ${QCD_HOME}/${CONFIG_AP} \
 && sed -i "s|\${base}/scripts/R/ActualizacionDatos|/opt/dependencies|g" ${QCD_HOME}/${CONFIG_AP} \
 && sed -i "/lib:/ s|\${base}/|${QCD_HOME}/|g" ${QCD_HOME}/${CONFIG_AP}
RUN sed -i "s|\${db.name}    |\${DB_NAME} |g" ${QCD_HOME}/${CONFIG_AP} \
 && sed -i "s|\${db.user}    |\${DB_USER} |g" ${QCD_HOME}/${CONFIG_AP} \
 && sed -i "s|\${db.password}|\${DB_PASS} |g" ${QCD_HOME}/${CONFIG_AP} \
 && sed -i "s|\${db.host}    |\${DB_HOST} |g" ${QCD_HOME}/${CONFIG_AP} \
 && sed -i "s|\${db.port}    |\${DB_PORT} |g" ${QCD_HOME}/${CONFIG_AP}
RUN sed -i "s|\${max_procesos}|\${MAX_PROCESOS}|g" ${QCD_HOME}/${CONFIG_AP}

# Save Git Commit HASH of this build into ${QCD_HOME}/repo_version.
RUN echo "${GIT_COMMIT_HASH}" > ${QCD_HOME}/repo_version

# Set minimum required permissions for files and folders
RUN find ${QCD_HOME} -type f -exec chmod -R u=rw,g=r,o=r -- {} + && \
    find ${QCD_HOME} -type d -exec chmod -R u=rwx,g=rx,o=rx -- {} +

# Add more permissions to configuration files
RUN chmod a+w ${QCD_HOME}/${CONFIG_QC} ${QCD_HOME}/${CONFIG_AP}

# Embed Git Commit HASH as an ENV variable and a LABEL (for runtime access)
ENV GIT_COMMIT_HASH=${GIT_COMMIT_HASH}
LABEL org.opencontainers.image.revision=${GIT_COMMIT_HASH}



##########################################
## Stage 5: Setup CRC-SAS QC core image ##
##########################################

# Create image
FROM crcsas_builder AS crcsas_core

# Set environment variables
ARG DEBIAN_FRONTEND=noninteractive

# Install OS packages
RUN apt-get --quiet --assume-yes update && \
    apt-get --quiet --assume-yes --no-install-recommends install \
        # to use envsubst
        gettext-base \
        # to monitoring logs
        xtail && \
    rm -rf /var/lib/apt/lists/*

# Renew ARGs
ARG QCD_HOME
ARG CONFIG_QC
ARG CONFIG_AP

# Create script to monitor logs
RUN printf "#!/bin/bash \n\
xtail /opt/logs \n\
\n" > /opt/utils/logs-monitor

# Create CRON configuration file
RUN printf "\n\
SHELL=/bin/bash \n\
BASH_ENV=/opt/utils/load-envvars \n\
\n\
\043## Estaciones convencionales y automaticas agregadas a nivel diario \n\
\043 Control de calidad de datos diarios (Sabados a las 4am) \n\
0 4 * * 6  \
${QCD_HOME}/scripts/run_script.sh \
${QCD_HOME}/scripts/R/ControlCalidadDatosDiarios/01_control_calidad_convencionales.R \
${QCD_HOME}/log/ControlCalidad/convencionales.log \
${QCD_HOME}/scripts/R/ControlCalidadDatosDiarios/configuracion_control_calidad_convencionales.yml \
${QCD_HOME}/scripts/R/ControlCalidadDatosDiarios/parametros_control_calidad_convencionales.yml \n\
\n" > ${QCD_HOME}/crontab.conf

# Create startup/entrypoint script
# This script will replace previously defined environment variables
RUN printf "#!/bin/bash \n\
set -e \n\
\n\
\043 Leer info en variables de entorno *_FILE (docker secrets) \n\
\043 (https://docs.docker.com/compose/use-secrets/#advanced) \n\
if [ \${DB_USER_FILE:-'unset'} != 'unset' ]; then \n\
  FILE_VALUE=\$(cat \${DB_USER_FILE} | tr -d '[:space:]') \n\
  sed -i \"/^ *user: '.{DB_USER}'/ s|'.*'|'\${FILE_VALUE}'|g\" ${QCD_HOME}/${CONFIG_QC} \n\
  sed -i \"/^ *user: '.{DB_USER}'/ s|'.*'|'\${FILE_VALUE}'|g\" ${QCD_HOME}/${CONFIG_AP} \n\
fi \n\
if [ \${DB_PASS_FILE:-'unset'} != 'unset' ]; then \n\
  FILE_VALUE=\$(cat \${DB_PASS_FILE} | tr -d '[:space:]') \n\
  sed -i \"/^ *password: '.{DB_PASS}'/ s|'.*'|'\${FILE_VALUE}'|g\" ${QCD_HOME}/${CONFIG_QC} \n\
  sed -i \"/^ *password: '.{DB_PASS}'/ s|'.*'|'\${FILE_VALUE}'|g\" ${QCD_HOME}/${CONFIG_AP} \n\
fi \n\
\n\
\043 Sustituir variables de entorno \n\
cat ${QCD_HOME}/${CONFIG_QC} | envsubst > /tmp/${CONFIG_QC} \n\
cat /tmp/${CONFIG_QC} > ${QCD_HOME}/${CONFIG_QC} \n\
cat ${QCD_HOME}/${CONFIG_AP} | envsubst > /tmp/${CONFIG_AP} \n\
cat /tmp/${CONFIG_AP} > ${QCD_HOME}/${CONFIG_AP} \n\
\n\
\043 Escuchar logs (redirigir salida a stdout) \n\
nohup /opt/utils/logs-monitor > /proc/1/fd/1 2>&1 & \n\
\n\
exec \"\$@\" \n\
\n" > /opt/utils/entrypoint

# Create script to check the container's health
RUN printf "#!/bin/bash \n\
readonly TRGT='ControlCalidadDatosDiarios' \n\
if [ \$(find ${QCD_HOME}/run -type f -name '*.pid' 2>/dev/null | wc -l) != 0 ] || \n\
   [ \$(echo 'KEYS *' | redis-cli -h \${REDIS_HOST} 2>/dev/null | grep \${TRGT} | wc -l) != 0 ] && \n\
   [ \$(ps -ef | grep -E 'Rscript|R' | grep -v 'grep' | wc -l) == 0 ] \n\
then \n\
  exit 1 \n\
else \n\
  exit 0 \n\
fi \n\
\n" > /opt/utils/check-healthy

# Set minimal permissions to the new scripts and files
RUN chmod u=rx,g=rx,o=rx /opt/utils/logs-monitor && \
    chmod u=rw,g=r,o=r ${QCD_HOME}/crontab.conf

# Set read-only environment variables
ENV QCD_HOME=${QCD_HOME}

# Set user-definable environment variables
ENV MAX_PROCESOS=8

# Set mandatory environment variables
ENV DB_HOST=
ENV DB_PORT=
ENV DB_USER=
ENV DB_PASS=
ENV DB_USER_FILE=
ENV DB_PASS_FILE=
ENV DB_NAME=

# Declare optional environment variables
ENV REDIS_HOST=localhost

# Add some useful labels
LABEL org.opencontainers.image.authors="danielbonhaure@gmail.com"
LABEL org.opencontainers.image.url="https://github.com/CRC-SAS/crcssa-qc"
LABEL org.opencontainers.image.source="https://github.com/CRC-SAS/crcssa-qc.git"
LABEL org.opencontainers.image.vendor="CRC-SAS (https://www.crc-sas.org/)"
LABEL org.opencontainers.image.title="CRC-SSA Quality Controls"
LABEL org.opencontainers.image.description="This image contains the \
quality controls performed by the CRC-SSA on the daily meteorological \
data it receives from its member countries."



################################################
## Stage 6: Setup CRC-SAS QC final core image ##
################################################

# Create image
FROM crcsas_core AS crcsas-root

# Set environment variables
ARG DEBIAN_FRONTEND=noninteractive

# Renew ARGs
ARG QCD_HOME

# Setup CRON for root user
RUN (cat ${QCD_HOME}/crontab.conf) | crontab -

# Create standard directories used for specific types of user-specific
# data, as defined by the XDG Base Directory Specification. This is
# mandatory to avoid permission issues when running the image with the
# --user parameter. E.g.: "podman/docker run --user uid:gid".
# OBS: don't forget to add --env HOME=/home when running the container.
RUN mkdir -p /home/.local/share && \
    mkdir -p /home/.cache && \
    mkdir -p /home/.config
# Set permissions accordingly. Without a+rwx, --user will fail.
RUN chmod -R a+rwx /home/.local /home/.cache /home/.config

# Add Tini (https://github.com/krallin/tini#using-tini)
ENTRYPOINT [ "/usr/bin/tini", "-g", "--", "/opt/utils/entrypoint" ]

# Run your program under Tini (https://github.com/krallin/tini#using-tini)
CMD [ "cron", "-fL", "15" ]
# or docker run your-image /your/program ...

# Configurar verificación de la salud del contenedor
HEALTHCHECK --interval=3s --timeout=3s --retries=3 \
    CMD ["bash", "/opt/utils/check-healthy"]

# Set work directory
WORKDIR ${QCD_HOME}



#####################################################
## Usage: Commands to Build and Run this container ##
#####################################################


# CONSTRUIR CONTENEDOR (root)
# docker build --pull \
# --target crcsas-root \
# --tag crcsas-qcd:core \
# --file Dockerfile .

# CORRER TESTS
# docker run \
# --name crcsas-qcd \
# --env QCD_CFP=/opt/crcssa-qc \
# --workdir /opt/crcssa-qc \
# --user 1000:1000 --env HOME=/home \
# --rm crcsas-qcd:core \
# R -e "testthat::test_dir('tests')"

# CORRER OPERACIONALMENTE CON CRON
# docker run \
# --name crcsas-qcd \
# --env DB_HOST=<db.host> \
# --env DB_PORT=<db.port> \
# --env DB_USER=<db.user> \
# --env DB_PASS=<db.pass> \
# --env DB_NAME=<db.name> \
# --env REDIS_HOST=crcsas-redis \
# --link crcsas-database \
# --restart unless-stopped \
# --user 1000:1000 --env HOME=/home \
# --detach crcsas-qcd:core
