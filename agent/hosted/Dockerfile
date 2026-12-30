# The FLARE tools that only read, over HTTP, as a container.
#
# Built from a folder that agent/hosted/build_folder.sh has put together:
#   pipeline/   the part of the FLARE pipeline the tool server needs
#   atlas/      the published analyses it serves
# What runs is gateway.py on port 8080, in front of `flare-tools serve --read-only`.
#
# The image holds R with three packages (jsonlite, yaml, digest) and Python with its
# standard library, all from the package archive of the distribution, so nothing is
# compiled and nothing is fetched from anywhere else. FLARE itself, LD score regression,
# PLINK 2 and reference data are not in it: the three tools that are served read tables
# that exist and compute nothing.
#
# The build checks the image twice and stops when a check fails, so that an image whose
# server cannot start is never deployed: after the packages are installed, R and Python
# must load what the server needs; at the end, the server must answer one call from the
# atlas in the image.
#
# If a build service cannot pull the base image because the registry it comes from limits
# anonymous downloads, the same image is mirrored elsewhere, for example as
# public.ecr.aws/docker/library/debian:trixie-slim.
FROM debian:trixie-slim

# The distribution installs its R packages in /usr/lib/R/site-library. The server starts R
# with --vanilla, which leaves out the site file that would otherwise say so; the variable
# says it here.
ENV LANG=C.UTF-8 \
    R_LIBS_SITE=/usr/lib/R/site-library

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      r-base-core r-cran-jsonlite r-cran-yaml r-cran-digest python3 \
 && rm -rf /var/lib/apt/lists/* \
 && Rscript --vanilla -e 'library(jsonlite); library(yaml); library(digest)' \
 && python3 -c 'import http.server, json, queue, subprocess, threading'

WORKDIR /srv/flare
COPY --chown=1000:1000 pipeline/ pipeline/
COPY --chown=1000:1000 atlas/ atlas/

# An ordinary user, not root. The only thing the server writes is an empty session
# folder, which goes to /tmp.
USER 1000:1000
ENV HOME=/tmp \
    FLARE_GATEWAY_HOST=0.0.0.0 \
    FLARE_GATEWAY_PORT=8080 \
    FLARE_GATEWAY_WORKERS=2

# One call of list_fits, as the user the server runs as: the answer must be a success
# that names at least one analysis of the atlas.
RUN echo '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"list_fits","arguments":{}}}' \
  | pipeline/bin/flare-tools serve --read-only --session /tmp/flare-build-check --atlas /srv/flare/atlas \
  | grep -q 'ok[^a-z]*true.*fit[^a-z]*atlas/'

EXPOSE 8080

CMD ["python3", "pipeline/agent/hosted/gateway.py", "--", \
     "pipeline/bin/flare-tools", "serve", "--read-only", \
     "--session", "/tmp/flare-session", "--atlas", "/srv/flare/atlas"]
