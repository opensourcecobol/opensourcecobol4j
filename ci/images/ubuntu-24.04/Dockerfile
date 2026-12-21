# The image the Linux CI jobs run in on Ubuntu: ubuntu:24.04 with the
# packages of install-deps.sh. See ../README.md.
FROM ubuntu:24.04
COPY install-deps.sh /tmp/install-deps.sh
RUN bash /tmp/install-deps.sh && rm -rf /var/lib/apt/lists/* /tmp/install-deps.sh
