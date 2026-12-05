# CRC-SSA Quality Controls

This repository contains the quality controls performed by the CRC-SSA on the daily meteorological data it receives from its member countries. The documented way to run them is in a container, without root privileges.

## Run as a non-root user

Start from a core image. Pull the published image or build it locally, then run it as a non-root user in either of two ways.

### Published image

Pushing a version tag such as `v1.2.0` builds the `crcsas-root` image and publishes it to GHCR. Each version tag is also published as `latest`, which moves with every new version tag.

If the package is private, log in first with a token that has `read:packages`:

```bash
docker login ghcr.io
```

Pull the image:

```bash
docker pull ghcr.io/crc-sas/crcssa-qc:latest
```

### Build the core image

```bash
docker build --pull \
--target crcsas-root \
--tag crcsas-qcd:core \
--file Dockerfile .
```

Choose one of the following. In the examples below, replace `ghcr.io/crc-sas/crcssa-qc:latest` with `crcsas-qcd:core` when using the image you built locally.

### Option 1: Pass a non-root user at runtime

Use the core image as-is. Docker applies `--user` and `HOME` on each `docker run`, so you do not build a second image.

The example below runs the unit tests:

```bash
docker run \
--name crcsas-qcd \
--workdir /opt/crcssa-qc \
--tmpfs /opt/runtime/conf:rw,noexec,nosuid,nodev,uid=1000,gid=1000,mode=0700,size=1m \
--user 1000:1000 --env HOME=/home \
--rm ghcr.io/crc-sas/crcssa-qc:latest \
R -e "testthat::test_dir('tests')"
```

The example below runs the quality control once. The container exits when the script finishes:

```bash
docker run \
--name crcsas-qcd \
--env DB_HOST=<db.host> \
--env DB_PORT=<db.port> \
--env DB_NAME=<db.name> \
--env DB_USER_FILE=/run/secrets/db_username \
--env DB_PASS_FILE=/run/secrets/db_password \
--mount type=bind,src=<db.user.file>,dst=/run/secrets/db_username,readonly \
--mount type=bind,src=<db.pass.file>,dst=/run/secrets/db_password,readonly \
--network <db.network> \
--tmpfs /opt/runtime/conf:rw,noexec,nosuid,nodev,uid=1000,gid=1000,mode=0700,size=1m \
--user 1000:1000 --env HOME=/home \
--rm ghcr.io/crc-sas/crcssa-qc:latest \
Rscript 01_control_calidad_convencionales.R \
  configuracion_control_calidad_convencionales.yml \
  parametros_control_calidad_convencionales.yml
```

The example below runs the quality control on a schedule. Cron inside the container starts it:

```bash
docker run \
--name crcsas-qcd \
--env DB_HOST=<db.host> \
--env DB_PORT=<db.port> \
--env DB_NAME=<db.name> \
--env DB_USER_FILE=/run/secrets/db_username \
--env DB_PASS_FILE=/run/secrets/db_password \
--mount type=bind,src=<db.user.file>,dst=/run/secrets/db_username,readonly \
--mount type=bind,src=<db.pass.file>,dst=/run/secrets/db_password,readonly \
--network <db.network> \
--tmpfs /opt/runtime/conf:rw,noexec,nosuid,nodev,uid=1000,gid=1000,mode=0700,size=1m \
--user 1000:1000 --env HOME=/home \
--restart unless-stopped \
--detach ghcr.io/crc-sas/crcssa-qc:latest
```

### Option 2: Build an image that already runs as non-root

Derive a new image from the core image. The build sets the user and group ids to those of the working directory. The resulting container starts as that user, so later runs do not need `--user`.

```bash
docker build \
--tag crcsas-qcd:nonroot \
--build-arg BASE_IMAGE="ghcr.io/crc-sas/crcssa-qc:latest" \
--build-arg USR_DIRS="/opt/crcssa-qc" \
--build-arg USER_UID=$(stat -c "%u" .) \
--build-arg USER_GID=$(stat -c "%g" .) \
--file dev/Dockerfile.nonroot .
```

The example below runs the unit tests:

```bash
docker run \
--name crcsas-qcd \
--workdir /opt/crcssa-qc \
--rm crcsas-qcd:nonroot \
R -e "testthat::test_dir('tests')"
```

The example below runs the quality control once. The container exits when the script finishes:

```bash
docker run \
--name crcsas-qcd \
--env DB_HOST=<db.host> \
--env DB_PORT=<db.port> \
--env DB_NAME=<db.name> \
--env DB_USER_FILE=/run/secrets/db_username \
--env DB_PASS_FILE=/run/secrets/db_password \
--mount type=bind,src=<db.user.file>,dst=/run/secrets/db_username,readonly \
--mount type=bind,src=<db.pass.file>,dst=/run/secrets/db_password,readonly \
--network <db.network> \
--tmpfs /opt/runtime/conf:rw,noexec,nosuid,nodev,uid=$(stat -c "%u" .),gid=$(stat -c "%g" .),mode=0700,size=1m \
--rm crcsas-qcd:nonroot \
Rscript 01_control_calidad_convencionales.R \
  configuracion_control_calidad_convencionales.yml \
  parametros_control_calidad_convencionales.yml
```

The example below runs the quality control on a schedule. Cron inside the container starts it:

```bash
docker run \
--name crcsas-qcd \
--env DB_HOST=<db.host> \
--env DB_PORT=<db.port> \
--env DB_NAME=<db.name> \
--env DB_USER_FILE=/run/secrets/db_username \
--env DB_PASS_FILE=/run/secrets/db_password \
--mount type=bind,src=<db.user.file>,dst=/run/secrets/db_username,readonly \
--mount type=bind,src=<db.pass.file>,dst=/run/secrets/db_password,readonly \
--network <db.network> \
--tmpfs /opt/runtime/conf:rw,noexec,nosuid,nodev,uid=$(stat -c "%u" .),gid=$(stat -c "%g" .),mode=0700,size=1m \
--restart unless-stopped \
--detach crcsas-qcd:nonroot
```
