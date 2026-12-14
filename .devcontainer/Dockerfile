# Same base image as veins and the pool tool's devcontainer (RHEL 9 UBI, OCaml 5.5.2, opam 2.6),
# see https://github.com/uzh/z-pool-tool/blob/main/docker/Dockerfile.build
FROM ghcr.io/uzh/z-pool-tool/ocaml:9-5.5-2.6
# Fully qualified and pinned: Podman does not resolve short names, and `latest` is not reproducible.
COPY --from=docker.io/hadolint/hadolint:v2.16.1-alpine /bin/hadolint /bin/hadolint

USER root

SHELL ["/bin/bash", "-o", "pipefail", "-c"]

# The base image only ships the MariaDB client library; caqti-driver-postgresql needs libpq.
# hadolint ignore=DL3041
RUN dnf install -y libpq-devel && dnf clean all

# Pre-create the folders that become named volumes, so Docker and Podman copy this ownership into them.
RUN mkdir -p /workspace/_build /home/opam/.cache \
  && chown -R opam:opam /workspace/_build /home/opam/.cache

# The base image defines `opam`; its uid is the image's business, so keep the name.
# hadolint ignore=DL3066
USER opam

# GitButler CLI (`but`), installed to ~/.local/bin (the installer verifies the binary's signature)
RUN curl -fsSL https://gitbutler.com/install.sh | sh > /dev/null
