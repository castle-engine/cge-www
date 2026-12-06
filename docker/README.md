# Testing the website with Docker

This is an optional way to preview PHP pages locally. From this directory, run:

```sh
docker compose up --build
```

Or just run `./build-and-run.sh` (from any directory), which does the same.

And now you can open:

- Pages using PHP, like http://localhost:8777/ or http://localhost:8777/additional_components.php .

- Pages using PHP + AsciiDoctor, like http://localhost:8777/build_tool or http://localhost:8777/install

- WordPress news, like http://localhost:8777/wp/ . Log in to http://localhost:8777/wp/wp-admin/ as `admin` with password `wppassword`.

How it works:

- The repository's `htdocs/` directory is mounted into the container, so PHP and content changes
are available after refreshing the page.

- Stop the server with `Ctrl+C`.

- The default port where it listens is `8777`, but you can simply change it in the `docker-compose.yml` file if needed. If you change the port, also adjust it in:
    - `WP_HOME` in `htdocs/wp/wp-config.php` (it also contains the port).
    - `wp-cli.yml`
    - echo at the end of `docker/wordpress-init.sh` (or just ignore that line being wrong).

- The container is based on Debian stable, with Apache, PHP and AsciiDoctor (and friends) installed from Debian packages. This matches our production server.

- The container also includes `make` and ImageMagick, so thumbnails are regenerated when previewed (when missing), and you can run `make` in `htdocs/images/`, e.g. by

    ```sh
    docker compose exec -u www-data website make -C /var/www/html/images/
    ```

- Apache, PHP and WP-CLI run as a user with the same uid/gid as the owner of `htdocs/` (detected automatically at container start, see `start.sh`). This allows them to write to `htdocs/` (e.g. thumbnails, WordPress media uploads), and new files are owned by your host user.

## WordPress database

The container also runs MariaDB (installed like on production, by Debian `default-mysql-server` package), with sample names for database/user/password, visible in `htdocs/wp/wp-config.php` and `scripts/wp/` scripts.

The database is a throwaway one, kept only inside the container. It survives stopping and starting the container (`Ctrl+C`, `docker compose stop`, then again `docker compose up`), but it is lost when the container is recreated (e.g. by `docker compose down`, or when `docker compose up --build` rebuilt a changed image).

When the database is empty, at container start `wordpress-init.sh` initializes it automatically, using [WP-CLI](https://wp-cli.org/):

- installs WordPress,
- activates our _"Castle Game Engine Theme"_ and plugins we use to write posts,
- creates 5 sample posts (from `sample-posts/*.md`), using Markdown, our shortcodes and code blocks. A few images from `htdocs/images/original_size/` are imported as media (to `htdocs/wp/wp-content/uploads/`) and used as featured images and in galleries.

To start again from scratch (the database will be initialized again on next `docker compose up`):

```sh
docker compose down
```

To restore a real database backup (e.g. made by `scripts/wp/db_backup_dev.sh`):

```sh
gunzip -c latest-db-backup.sql.gz | docker compose exec --no-tty website mysql cgewp -u cgewp --password=devpassword
```

To make a database backup (`website` below matches the service name in `docker-compose.yml`):

```sh
docker compose exec --no-tty website mysqldump --events cgewp -u cgewp --password=devpassword | gzip -c > backup.sql.gz
```

Run WP-CLI commands like this:

```sh
docker compose exec -u www-data website wp post list
```

WP-CLI is configured by `wp-cli.yml` to use our WordPress with development settings from `htdocs/wp/wp-config.php`. Run it as `www-data` user (inside Docker) (as shown above), so that files it creates are owned by your host user (and WP-CLI refuses to run as `root` by default anyway).
