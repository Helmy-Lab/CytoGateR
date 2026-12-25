# CytoGateR in a container. Build from the CytoGateR folder:
#   docker build -t cytogater .
# Run it with deploy/docker/run.sh (see docs/aws-vm.md).
#
# Bonsai's code (CC-BY-NC-4.0) is not in the image, only its Python environment:
# mount the code at /opt/bonsai to use it. The other four methods need nothing.

# Ubuntu 24.04 with R and r2u: R packages install as prebuilt binaries (x86_64).
FROM rocker/r2u:24.04 AS base

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      curl pandoc tini build-essential gfortran \
      python3-venv python3-dev openmpi-bin libopenmpi-dev \
 && rm -rf /var/lib/apt/lists/*

COPY deploy/docker/bonsai-requirements.txt /tmp/
RUN python3 -m venv /opt/bonsai-env \
 && /opt/bonsai-env/bin/pip install --no-cache-dir -r /tmp/bonsai-requirements.txt

# Only the package list, so changing app code does not reinstall packages.
WORKDIR /opt/cytogater
COPY dependencies.R install_packages.R ./
RUN apt-get update && Rscript install_packages.R && rm -rf /var/lib/apt/lists/* /tmp/*

# Bonsai creates a "data" folder next to its code, so /opt/data must be writable.
RUN useradd --create-home --uid 10001 cytogater && install -d -o cytogater /opt/data
COPY app.R global.R ./
COPY R ./R
COPY python ./python
COPY www ./www
COPY deploy/docker/entrypoint.sh /usr/local/bin/cytogater-entrypoint

# Open MPI: containers block the kernel call its shared-memory transport prefers.
ENV CYTOGATER_BONSAI_PYTHON=/opt/bonsai-env/bin/python \
    PYTHONDONTWRITEBYTECODE=1 \
    MPLCONFIGDIR=/tmp/matplotlib \
    OMPI_MCA_btl_vader_single_copy_mechanism=none

# docker build --target test -t cytogater-test . && docker run --rm cytogater-test
FROM base AS test
RUN apt-get update && Rscript install_packages.R --tests && rm -rf /var/lib/apt/lists/*
COPY tests ./tests
RUN chown -R cytogater /opt/cytogater
USER cytogater
CMD ["Rscript", "-e", "testthat::test_dir('tests/testthat', stop_on_failure = TRUE)"]

FROM base AS app
# bspm (installs R packages through apt) is only for building; it warns at every start.
RUN sed -i "/bspm/d" /etc/R/Rprofile.site
USER cytogater
EXPOSE 3838
HEALTHCHECK --interval=30s --timeout=10s --start-period=120s \
  CMD curl -fsS http://127.0.0.1:3838/ >/dev/null || exit 1
ENTRYPOINT ["tini", "--", "bash", "/usr/local/bin/cytogater-entrypoint"]
