# CRC-SSA Quality Controls

This repository contains the quality controls performed by the CRC-SSA on the daily meteorological data it receives from its member countries. The documented way to run them is in a container, without root privileges.

## Run as a non-root user

Build the core image first. You can then run it as a non-root user in either of two ways.

### Build the core image

This step is shared by both options below.

```bash
docker build --pull \
--target crcsas-root \
--tag crcsas-qcd:core \
--file Dockerfile .
```

Choose one of the following.

### Option 1: Pass a non-root user at runtime

Use the core image as-is. Docker applies `--user` and `HOME` on each `docker run`, so you do not build a second image.

The example below runs the unit tests:

```bash
docker run \
--name crcsas-qcd \
--workdir /opt/crcssa-qc \
--tmpfs /opt/runtime/conf:rw,noexec,nosuid,nodev,uid=1000,gid=1000,mode=0700,size=1m \
--user 1000:1000 --env HOME=/home \
--rm crcsas-qcd:core \
R -e "testthat::test_dir('tests')"
```

### Option 2: Build an image that already runs as non-root

Derive a new image from `crcsas-qcd:core`. The build sets the user and group ids to those of the working directory. The resulting container starts as that user, so later runs do not need `--user`.

```bash
docker build \
--tag crcsas-qcd:nonroot \
--build-arg BASE_IMAGE="crcsas-qcd:core" \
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
