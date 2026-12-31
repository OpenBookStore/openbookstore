# Changelog

## Devel

### Added

- import books from a CSV file.
  - mandatory columns: title, price, quantity.
  - optional: isbn, publisher, authors.
- the book model now has a `quantity` field (the quantity isn't stored in a `Place` anymore).

### Removed

- no more Places, there's only one global stock for books.
  - clasess were transformed as point of sells.


## [0.3] - 2026-12-12

### Added

- in the history of a month, we can click the day to see the history of that day.
- in both history views, we see the total revenue (the sum of all sells).

### Fixed

- the versions of Vue and Buefy, so that the Sell page works again.
- the CI builds `openbookstore` on Debian 12 (glibc 2.36).
- the projects loads with Quicklisp 2026-11.
  - updated the `defroute` decorators argument orders.

### Removed

- the CI doesn't build the binary with gettext translations, they are buggy.
- the `parse-float` (and `parse-number`) libraries are not needed, there's the equivalent in Serapeum (besides, parse-float has (had?) an issue).
