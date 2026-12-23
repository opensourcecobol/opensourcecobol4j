#!/bin/bash
# Installs what test-all needs on ubuntu:24.04. The CI image
# ghcr.io/<owner>/opensourcecobol4j-ci:ubuntu-24.04-<hash> is this script run
# on ubuntu:24.04 (see ../README.md); the jobs run it themselves when there is
# no image.
set -euo pipefail
export DEBIAN_FRONTEND=noninteractive
apt-get update -y
# test-all starts its own PostgreSQL server. Keep the package from creating
# a default cluster: esql-sqlca expects nothing on 5432.
apt-get install -y --no-install-recommends postgresql-common
echo 'create_main_cluster = false' >> /etc/postgresql-common/createcluster.conf
# perl runs the NIST COBOL85 test driver (tests/cobol85/report.pl)
apt-get install -y --no-install-recommends build-essential gettext \
  autoconf bison flex git ca-certificates unzip nkf curl perl python3 procps \
  locales postgresql
# test-all initializes the database with en_US.utf8 if it exists, the locale
# of the postgres images
locale-gen en_US.UTF-8
