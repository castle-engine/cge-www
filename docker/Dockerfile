# Debian 13 (trixie), with Apache, PHP and MariaDB from Debian packages,
# to match our production server.
FROM debian:trixie

# Install:
# - Apache with PHP module, and PHP extensions (same as on production).
#   Extensions are enabled automatically by Debian packages.
# - AsciiDoctor, CodeRay, Rouge: to process AsciiDoctor pages.
# - make, ImageMagick: to regenerate thumbnails, by htdocs/images/Makefile.
# - Default MariaDB: database for WordPress.
#
# Also make Apache logs go to container output (visible by "docker compose logs").
#
# DEBIAN_FRONTEND=noninteractive is useful just to avoid logs about it
# (apt would fallback to noninteractive anyway but make messages
# "... falling back to frontend: Noninteractive"").
RUN apt-get update \
    && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
       apache2 libapache2-mod-php \
       php-cli php-mysql php-gd php-curl php-intl php-mbstring php-xml php-zip php-imagick php-opcache \
       asciidoctor coderay ruby-rouge \
       make imagemagick \
       default-mysql-server \
    && rm -rf /var/lib/apt/lists/* \
    && a2enmod rewrite \
    && ln -sfT /dev/stderr /var/log/apache2/error.log \
    && ln -sfT /dev/stdout /var/log/apache2/access.log \
    && ln -sfT /dev/stdout /var/log/apache2/other_vhosts_access.log

# WP-CLI, to initialize WordPress database, see wordpress-init.sh.
# Copied from the official WordPress CLI Docker image,
# which downloads a specific WP-CLI release and verifies its signature and checksum.
COPY --from=wordpress:cli-2 /usr/local/bin/wp /usr/local/bin/wp
COPY wp-cli.yml /etc/wp-cli.yml
ENV WP_CLI_CONFIG_PATH=/etc/wp-cli.yml

COPY apache-site.conf /etc/apache2/sites-available/000-default.conf
COPY wordpress-init.sh /usr/local/bin/cge-wordpress-init
COPY sample-posts/ /usr/local/share/cge-sample-posts/
COPY start.sh /usr/local/bin/cge-start

CMD ["cge-start"]
