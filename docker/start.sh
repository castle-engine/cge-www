#!/bin/bash
set -euo pipefail

# ----------------------------------------------------------------------------
# Container startup (runs inside the Docker container):
# - adjust www-data user,
# - start MariaDB, create WordPress database (if needed),
# - initialize WordPress (if needed),
# - then run Apache.
# ----------------------------------------------------------------------------

# Make www-data user (that runs Apache, PHP, WP-CLI) have the same uid/gid
# as the owner of htdocs/ (mounted from host), to allow PHP to write there
# (e.g. regenerate thumbnails in htdocs/images/, upload WordPress media),
# and to make new files (uploaded by WordPress) owned by the host user.
#
# Do nothing if htdocs/ is owned by root,
# which may happen e.g. with Docker Desktop on Windows.
# Also do nothing if already adjusted (when container is restarted).
#
# Note: Use "--home /nonexistent", otherwise usermod would change ownership
# of files in www-data home directory, /var/www, which includes htdocs/.
HTDOCS_UID=$(stat -c %u /var/www/html)
HTDOCS_GID=$(stat -c %g /var/www/html)
if [ "$HTDOCS_UID" != 0 ] && [ "$HTDOCS_UID" != "$(id -u www-data)" ]; then
  groupmod --non-unique --gid "$HTDOCS_GID" www-data
  usermod --non-unique --uid "$HTDOCS_UID" --gid "$HTDOCS_GID" --home /nonexistent www-data
fi

service mariadb start

# Create database and user, consistent with htdocs/wp/wp-config.php
# and scripts/wp/ scripts. Does nothing if they already exist.
mariadb <<'EOF'
CREATE DATABASE IF NOT EXISTS cgewp;
CREATE USER IF NOT EXISTS 'cgewp'@'localhost' IDENTIFIED BY 'devpassword';
GRANT ALL PRIVILEGES ON cgewp.* TO 'cgewp'@'localhost';
EOF

runuser -u www-data -- env HOME=/tmp cge-wordpress-init

# Run Apache in the foreground.
# Use "exec apache2" (not apache2ctl, which is a shell script),
# so that Apache is the main container process and gets signals (like Ctrl+C).
# Remove PID file, which may remain after the container was stopped.
# Note: Debian envvars uses unset variables, so disable "set -u" around it.
set +u
. /etc/apache2/envvars
set -u
mkdir -p "$APACHE_RUN_DIR" "$APACHE_LOCK_DIR"
rm -f "$APACHE_PID_FILE"
exec apache2 -D FOREGROUND
