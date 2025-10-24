
# CRC-SSA Quality Controls

This repository contains the quality controls performed by the CRC-SSA on the daily meteorological data it receives from its member countries.

## Usage

First, you must create the root image:

```bash
docker build --pull \
--target crcsas-root \
--tag crcsas-qcd:core \
--file Dockerfile .
```

Then, the non-root image:

```bash
docker build \
--tag crcsas-qcd:nonroot \
--build-arg BASE_IMAGE="crcsas-qcd:core" \
--build-arg USR_DIRS="/opt/crcssa-qc" \
--build-arg USER_UID=$(stat -c "%u" .) \
--build-arg USER_GID=$(stat -c "%g" .) \
--file Dockerfile.nonroot .
```

And, finally, you can run some unit tests:

```bash
docker run \
--name crcsas-qcd \
--env QCD_CFP="/opt/crcssa-qc" \
--workdir /opt/crcssa-qc \
--rm crcsas-qcd:nonroot \
R -e "testthat::test_dir('tests')"
```
