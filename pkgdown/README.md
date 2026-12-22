# Maintaining the website

Build the site locally from the package root:

```r
pkgdown::build_site()
```

The site is written to `docs/`. To serve the existing output locally, install
the optional `nanonext` package and run `pkgdown::preview_site()`. Stop the
server with `pkgdown::stop_preview()`.

The site uses pkgdown's release mode and serves one version. A push to
`master` or a published GitHub release rebuilds the site. CI builds it with
read-only permissions, then publishes the result to the `gh-pages` branch.
