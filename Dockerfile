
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

# Set CRC-SAS QC RUNTIME
ARG QCD_RUNTIME="/opt/runtime"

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

# Renew ARGs to update labels
ARG R_VERSION

# Embed base image as an OCI image LABEL (for runtime access)
LABEL org.opencontainers.image.base.name="\
docker.io/rocker/r-ver:${R_VERSION}"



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
COPY --chmod=755 <<-'EOF' /opt/utils/load-envvars
#!/usr/bin/env bash
while IFS= read -r -d "" assignment || [ -n "${assignment}" ]; do
    case "${assignment}" in
        [A-Za-z_]*=*) ;;
        *) continue ;;
    esac
    name="${assignment%%=*}"
    case "${name}" in
        *[!A-Za-z0-9_]*) continue ;;
    esac
    export "${assignment}"
done < /proc/1/environ
EOF

# Create startup/entrypoint script
COPY --chmod=755 <<-'EOF' /opt/utils/entrypoint
#!/usr/bin/env bash
set -o errexit -o nounset -o pipefail
# https://docs.docker.com/reference/dockerfile/#entrypoint
exec -- "$@"
EOF

# Create script to check the container's health
COPY --chmod=755 <<-'EOF' /opt/utils/check-healthy
#!/usr/bin/env bash
set -o errexit -o nounset -o pipefail
exit 0
EOF

# Create script to check if container is idle
COPY --chmod=755 <<-'EOF' /opt/utils/check-idle
#!/usr/bin/env bash
set -o errexit -o nounset -o pipefail
pgrep -f "python" > /dev/null 2>&1 && exit 1
exit 0
EOF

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
ARG QCD_RUNTIME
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

# Set minimum required permissions for files and folders
RUN find ${QCD_HOME} -type f -exec chmod u=rw,g=r,o=r -- {} + && \
    find ${QCD_HOME} -type d -exec chmod u=rwx,g=rx,o=rx -- {} +

# Renew ARGs
ARG QCD_RUNTIME

# Create QCD_RUNTIME folder
RUN mkdir -p ${QCD_RUNTIME} && \
    chmod -R u=rwx,g=rwx,o=rwx ${QCD_RUNTIME}

# Renew Git Commit HASH
ARG GIT_COMMIT_HASH

# Embed Git Commit HASH as an ENV variable (for runtime access)
ENV GIT_COMMIT_HASH=${GIT_COMMIT_HASH}

# Embed Git Commit HASH as an OCI image LABEL (for runtime access)
LABEL org.opencontainers.image.revision=${GIT_COMMIT_HASH}

# Embed authors as an OCI image LABEL (for runtime access)
LABEL org.opencontainers.image.authors="\
CRC-SAS Staff <proyecto.crcsas@gmail.com>"

# Embed title as an OCI image LABEL (for runtime access)
LABEL org.opencontainers.image.title="\
CRC-SSA Quality Controls"

# Embed description as an OCI image LABEL (for runtime access)
LABEL org.opencontainers.image.description="\
This image contains the quality controls performed by the \
CRC-SSA on the daily meteorological data it receives from \
its member countries."

# Embed url as an OCI image LABEL (for runtime access)
LABEL org.opencontainers.image.url="\
https://github.com/CRC-SAS/crcssa-qc"

# Embed source as an OCI image LABEL (for runtime access)
LABEL org.opencontainers.image.source="\
https://github.com/CRC-SAS/crcssa-qc.git"

# Embed vendor as an OCI image LABEL (for runtime access)
LABEL org.opencontainers.image.vendor="\
CRC-SAS (https://www.crc-sas.org/)"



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
ARG QCD_RUNTIME

# Create CRON configuration file
COPY --chmod=644 <<-EOF /opt/utils/main-crontab
SHELL=/bin/bash
BASH_ENV=/opt/utils/load-envvars
# Declarar variables
SCRIPT=${QCD_HOME}/01_control_calidad_convencionales.R
LOG=${QCD_RUNTIME}/logs/control-calidad-convencionales.log
CONFIG=${QCD_HOME}/configuracion_control_calidad_convencionales.yml
PARAMS=${QCD_HOME}/parametros_control_calidad_convencionales.yml
# Ejecutar control de calidad de datos diarios los sábados a las 4am
0 4 * * 6  RScript \${SCRIPT} \${LOG} \${CONFIG} \${PARAMS}
EOF

# Create script to monitor logs
COPY --chmod=644 <<-'EOF' /opt/utils/logs-monitor
#!/usr/bin/env bash
xtail ${QCD_RUNTIME}/logs
EOF

# Create config directory
RUN mkdir -p ${QCD_RUNTIME}/conf
# Create symlink to config files
RUN ln -s \
  ${QCD_RUNTIME}/conf/configuracion_control_calidad_convencionales.yml \
  ${QCD_HOME}/configuracion_control_calidad_convencionales.yml
RUN ln -s \
  ${QCD_RUNTIME}/conf/configuracion_estadisticas_anomalias_predicciones_espaciales.yml \
  ${QCD_HOME}/configuracion_estadisticas_anomalias_predicciones_espaciales.yml

# Create startup/entrypoint script
# This script will replace previously defined environment variables
COPY --chmod=755 <<-'EOF' /opt/utils/entrypoint
#!/usr/bin/env bash
set -o errexit -o nounset -o pipefail
# Copiar templates al directorio temporal
cp ${QCD_HOME}/*.yml.tmpl ${QCD_RUNTIME}/conf/
# Declarar variables temporales
CONFIG_QC='configuracion_control_calidad_convencionales.yml'
CONFIG_AP='configuracion_estadisticas_anomalias_predicciones_espaciales.yml'
# Leer info en variables de entorno *_FILE (docker secrets)
# (https://docs.docker.com/compose/use-secrets/#advanced)
if [ ${DB_USER_FILE:-'unset'} != 'unset' ]; then
  FILE_VALUE=$(cat ${DB_USER_FILE} | tr -d '[:space:]')
  sed -i "/^ *user: '.{DB_USER}'/ s|'.*'|'${FILE_VALUE}'|g" \
    ${QCD_RUNTIME}/conf/${CONFIG_QC}.tmpl
  sed -i "/^ *user: '.{DB_USER}'/ s|'.*'|'${FILE_VALUE}'|g" \
    ${QCD_RUNTIME}/conf/${CONFIG_AP}.tmpl
fi
if [ ${DB_PASS_FILE:-'unset'} != 'unset' ]; then
  FILE_VALUE=$(cat ${DB_PASS_FILE} | tr -d '[:space:]')
  sed -i "/^ *password: '.{DB_PASS}'/ s|'.*'|'${FILE_VALUE}'|g" \
    ${QCD_RUNTIME}/conf/${CONFIG_QC}.tmpl
  sed -i "/^ *password: '.{DB_PASS}'/ s|'.*'|'${FILE_VALUE}'|g" \
    ${QCD_RUNTIME}/conf/${CONFIG_AP}.tmpl
fi
# Sustituir variables de entorno
cat ${QCD_RUNTIME}/conf/${CONFIG_QC}.tmpl | \
  envsubst > ${QCD_RUNTIME}/conf/${CONFIG_QC}
cat ${QCD_RUNTIME}/conf/${CONFIG_AP}.tmpl | \
  envsubst > ${QCD_RUNTIME}/conf/${CONFIG_AP}
# Escuchar logs (redirigir salida a stdout)
nohup /opt/utils/logs-monitor > /proc/1/fd/1 2>&1 &
exec "$@"
EOF

# Create script to check the container's health
COPY --chmod=755 <<-'EOF' /opt/utils/check-healthy
#!/usr/bin/env bash
set -o errexit -o nounset -o pipefail
readonly TRGT="ControlCalidadDatosDiarios"
if [ $(find ${QCD_RUNTIME}/pids -type f -name "*.pid" 2>/dev/null \
       | wc -l) != 0 ] || \
   [ $(echo "KEYS *" | redis-cli -h ${REDIS_HOST} 2>/dev/null \
       | grep -c ${TRGT}) != 0 ] && \
   [ $(ps -ef | grep -v "grep" | grep -c "Rscript|R") == 0 ]
then
  exit 1
else
  exit 0
fi
EOF

# Set minimal permissions to the new scripts and files
RUN chmod u=rx,g=rx,o=rx /opt/utils/logs-monitor && \
    chmod u=rw,g=r,o=r /opt/utils/main-crontab

# Set read-only environment variables
ENV QCD_HOME=${QCD_HOME}
ENV QCD_RUNTIME=${QCD_RUNTIME}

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

# Set test-specific environment variables
ENV QCD_CFP=${QCD_HOME}

# Declare optional environment variables
ENV REDIS_HOST=localhost
ENV REDIS_PORT=6379



################################################
## Stage 6: Setup CRC-SAS QC final core image ##
################################################

# Create image
FROM crcsas_core AS crcsas-root

# Set environment variables
ARG DEBIAN_FRONTEND=noninteractive

# Renew ARGs
ARG QCD_HOME

# Create standard directories used for some user-specific
#   data, as defined by the XDG Base Directory Spec. This
#   is mandatory to avoid permission issues when running
#   the image with the --user param. E.g.: "podman/docker
#   run --user uid:gid".
# OBS: don't forget to add --env HOME=/home when running
#   the container.
RUN mkdir -p /home/.local/share /home/.cache /home/.config
# Set permissions accordingly. Without a+rwx, --user fails
RUN chmod -R a+rwx /home/.local /home/.cache /home/.config

# Setup CRON for root user
RUN crontab -u root /opt/utils/main-crontab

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
# --workdir /opt/crcssa-qc \
# --tmpfs /opt/runtime/conf:rw,noexec,nosuid,nodev,uid=1000,gid=1000,mode=0700,size=1m \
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
# --tmpfs /opt/runtime/conf:rw,noexec,nosuid,nodev,uid=1000,gid=1000,mode=0700,size=1m \
# --user 1000:1000 --env HOME=/home \
# --restart unless-stopped \
# --detach crcsas-qcd:core
