## Update

This is an update of BrazilCrime 0.3.0 (CRAN, 2025-09-05). The main changes
are listed in NEWS.md. There are no reverse dependencies.

## R CMD check results

0 errors | 0 warnings | 0 notes

Local: Linux, R 4.6.1, `R CMD check --as-cran`.

## Internet resources

The SINESP VDE crime database is no longer shipped with the package, which
reduces the tarball from about 4 MB to under 0.5 MB and lets the data be
updated every month without new package releases.

* The data is published as dated releases of the package's GitHub repository
  (<https://github.com/GiovanniVargette/BrazilCrime/releases>) and downloaded
  on first use, only for the years requested.
* Downloaded files are checked against an md5 manifest and kept in
  `tools::R_user_dir("BrazilCrime", "cache")`. The cache is managed by the
  package: only the three most recent versions are kept, and
  `sinesp_vde_cache(clear = TRUE)` deletes it.
* If the download fails, the functions use the most recent copy already in the
  cache or return `NULL` with an informative message. They do not throw errors
  or warnings.
* A small sample (one state) is bundled in `R/sysdata.rda` and used, through
  `data_version = "amostra"`, in all examples that run during checks. Examples
  that need the internet are wrapped in `\donttest{}` and `interactive()`.
* Tests that need the full database are skipped on CRAN. Vignettes evaluate
  their code only when the database can be downloaded and show a notice
  otherwise.
