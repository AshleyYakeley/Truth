ARG SNAPSHOT
ARG STACKVERSION

FROM debian:forky
# FROM fpco/stack-build-small:${SNAPSHOT}
ARG SNAPSHOT
RUN : "${SNAPSHOT:?SNAPSHOT is required}"
ARG STACKVERSION
RUN : "${STACKVERSION:?STACKVERSION is required}"
RUN echo 2026-12-14 > /container.date

# Debian upgrade
ENV DEBIAN_FRONTEND=noninteractive
RUN apt-get update
RUN apt-get full-upgrade -y
RUN apt autoremove --purge -y

# workdir
RUN mkdir /extra
WORKDIR /extra

# entrypoint & cmd
RUN apt-get install -y pid1
ENTRYPOINT ["/usr/bin/pid1"]
CMD ["bash"]

# basics
RUN apt-get install -y sudo curl

# environment
ENV LANG=C.UTF-8
ENV LC_ALL=C.UTF-8

# make sudo work
RUN echo "root ALL=(ALL) NOPASSWD: ALL" >> /etc/sudoers
RUN echo "ubuntu ALL=(ALL) NOPASSWD: ALL" >> /etc/sudoers

# stack
RUN apt-get install -y build-essential git gnupg libffi-dev libgmp-dev netbase xz-utils zlib1g-dev
RUN set -eu; \
    release="stack-${STACKVERSION}-linux-$(uname -m)"; \
    curl -fsSL "https://github.com/commercialhaskell/stack/releases/download/v${STACKVERSION}/${release}.tar.gz" -o /tmp/stack.tar.gz; \
    tar -xzf /tmp/stack.tar.gz -C /usr/local/bin --strip-components=1 "${release}/stack"; \
    rm /tmp/stack.tar.gz; \
    test "$(stack --numeric-version)" = "${STACKVERSION}"
RUN stack setup --snapshot "${SNAPSHOT}"

# GNOME stuff
RUN apt-get install -y \
    pkg-config \
    libsoup-3.0-dev \
    gobject-introspection \
    libgirepository1.0-dev \
    libglib2.0-dev               gir1.2-glib-2.0 \
    libatk1.0-dev                gir1.2-atk-1.0 \
    libgdk-pixbuf-2.0-dev        gir1.2-gdkpixbuf-2.0 \
    libpango1.0-dev              gir1.2-pango-1.0 \
    libcairo2-dev                gir1.2-cairo-1.0 \
    libgtk-4-dev                 gir1.2-gtk-4.0 \
    libjavascriptcoregtk-6.0-dev gir1.2-javascriptcoregtk-6.0 \
    libwebkitgtk-6.0-dev         gir1.2-webkit-6.0

# various
RUN apt-get install -y m4 imagemagick librsvg2-bin moreutils lintian

# Python stuff
RUN apt-get install -y \
    python3 \
    python3-venv \
    python3-dev

# Node.js & VScode
RUN apt-get install -y nodejs npm
RUN npm --global install @vscode/vsce

# jq & yq
RUN apt-get install -y jq
RUN curl -fsSLo /usr/local/bin/yq https://github.com/mikefarah/yq/releases/download/v4.47.1/yq_linux_amd64
RUN chmod +x /usr/local/bin/yq

# jinja2
RUN apt-get install -y j2cli
