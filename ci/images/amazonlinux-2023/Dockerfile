# The image the Linux CI jobs run in on Amazon Linux: amazonlinux:2023 with
# the packages of install-deps.sh. See ../README.md.
FROM amazonlinux:2023
COPY install-deps.sh /tmp/install-deps.sh
RUN bash /tmp/install-deps.sh && dnf clean all && rm -f /tmp/install-deps.sh
