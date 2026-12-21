#!/bin/bash
# Installs what test-all needs on amazonlinux:2023. The CI image
# ghcr.io/<owner>/opensourcecobol4j-ci:amazonlinux-2023-<hash> is this script
# run on amazonlinux:2023 (see ../README.md); the jobs run it themselves when
# there is no image.
set -euo pipefail
# tar and gzip are also what actions/setup-java and the Gradle cache need.
# perl runs the NIST COBOL85 test driver (tests/cobol85/report.pl).
dnf install -y gcc make autoconf diffutils gettext bison flex git \
  unzip glibc-gconv-extra glibc-langpack-en perl python3 procps-ng util-linux \
  findutils tar gzip nkf postgresql15 postgresql15-server
