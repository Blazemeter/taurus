FROM php:8.5.14-apache
# Pinned to an exact patch version on purpose: the site image is only rebuilt on release, so a floating
# tag would stay frozen on whatever PHP it last pulled (it sat on 8.5.13). Bump on PHP security releases.

# Composer binary from the image published by the Composer project, pinned to the tested version
COPY --from=composer/composer:2.10.3-bin /composer /usr/bin/composer

# apt-get upgrade applies Debian security updates published after the base image was built
RUN a2enmod rewrite && \
    apt-get update && \
    apt-get upgrade -y && \
    apt-get install -y --no-install-recommends git unzip libyaml-dev libpq-dev && \
    docker-php-ext-install pgsql && \
    pecl install yaml-2.3.0 && \
    docker-php-ext-enable yaml && \
    rm -rf /var/lib/apt/lists/*

ADD php.ini /usr/local/etc/php/

# exact dependency versions from the committed lock file
ADD composer.json composer.lock ./
RUN composer install --no-dev --no-interaction
# fail the build if a locked dependency has a published security advisory or is abandoned
RUN composer audit --locked --no-dev

RUN cp vendor/blazemeter/pwe/.htaccess ./
ADD Taurus ./Taurus
ADD dat ./dat
ADD img ./img
ADD builds ./builds
ADD learn ./learn

COPY bzt-usage-stats ./bzt-usage-stats
RUN chmod 777 -R bzt-usage-stats/
ADD *.php ./
