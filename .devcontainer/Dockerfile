# OCaml development image for ask (Debian 13, OCaml 5.5.2, opam 2.6).
#
# The opam image has minor-version tags only, so the patch release is pinned below and checked
# at build time. Keep OCAML_VERSION in step with .github/workflows/ci.yml.
FROM docker.io/ocaml/opam:debian-13-ocaml-5.5
# Fully qualified and pinned: Podman does not resolve short names, and `latest` is not reproducible.
COPY --from=docker.io/hadolint/hadolint:v2.16.1-alpine /bin/hadolint /bin/hadolint

ARG OPAM_VERSION=2.6
ARG OCAML_VERSION=5.5.2

LABEL org.opencontainers.image.title="ask development environment"
LABEL org.opencontainers.image.description="OCaml ${OCAML_VERSION} with opam ${OPAM_VERSION} on Debian 13, for the ask devcontainer"
LABEL org.opencontainers.image.source="https://github.com/uzh/ask"
LABEL org.opencontainers.image.base.name="docker.io/ocaml/opam:debian-13-ocaml-5.5"

USER root

SHELL ["/bin/bash", "-o", "pipefail", "-c"]

# UTF-8 file names and test strings
ENV LANG=C.UTF-8 LC_ALL=C.UTF-8

# C libraries of the caqti drivers and their dependencies, at the base image's Debian 13
# versions.
# hadolint ignore=DL3008
RUN apt-get update -q \
  && apt-get -y install --no-install-recommends \
  libgmp-dev \
  libmariadb-dev \
  libpq-dev \
  libssl-dev \
  m4 \
  pkg-config \
  tzdata \
  && apt-get autoremove -y \
  && apt-get clean -y \
  && rm -rf /var/lib/apt/lists/*

# Timezone as in the database containers. The image ships several opam binaries; the link
# picks the pinned one. _build and .cache become named volumes, which copy this ownership.
# Created here, ~/.claude (for docker-compose.yml's host mounts) belongs to opam, not root.
RUN ln -fs /usr/share/zoneinfo/Europe/Zurich /etc/localtime \
  && echo "Europe/Zurich" > /etc/timezone \
  && ln -fs "/usr/bin/opam-${OPAM_VERSION}" /usr/bin/opam \
  && mkdir -p /workspace/_build /home/opam/.cache /home/opam/.claude \
  && chown -R opam:opam /workspace/_build /home/opam/.cache /home/opam/.claude

# The base image defines `opam` (uid 1000), which owns the opam root; keep the name.
# hadolint ignore=DL3066
USER opam
WORKDIR /workspace

# Migrate the opam root to the pinned opam, without the sandbox (it fails unprivileged), and use
# the live repository, not the image's snapshot. Then ensure the pinned compiler: the 5.5 tag
# moves with each patch release.
RUN opam init --reinit -ni --disable-sandboxing \
  && opam repository remove --all default \
  && opam repository add default --all-switches --set-default https://opam.ocaml.org \
  && if [ "$(opam exec -- ocamlc -version)" != "${OCAML_VERSION}" ]; then \
  opam install -y --update-invariant "ocaml-base-compiler.${OCAML_VERSION}"; \
  fi \
  && test "$(opam exec -- ocamlc -version)" = "${OCAML_VERSION}" \
  && opam clean -a -c -s --logs

# GitButler CLI (`but`) in ~/.local/bin; the installer verifies its signature. PATH is set
# here because the common-utils feature rewrites ~/.zshrc.
RUN curl -fsSL https://gitbutler.com/install.sh | sh > /dev/null
ENV PATH="/home/opam/.local/bin:${PATH}"

CMD ["/bin/bash"]
