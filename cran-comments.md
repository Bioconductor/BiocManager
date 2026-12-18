## Test environments

* local Ubuntu 26.04.1 LTS (linux): R 4.5.3 patched, R 4.6.2 patched, R devel (r91109)
* GitHub Actions (macOS Tahoe 26.7.3): R 4.6.2
* GitHub Actions (Windows Server 2022 x64 (build 26100)): R 4.6.2 ucrt
* GitHub Actions (Ubuntu 26.04.1 LTS): R 4.5.3, R 4.6.2, R devel (r91103)

## R CMD check results

0 errors | 0 warnings | 0 notes

On local R 4.5.3 only, the maintainers' ORCID URLs in
`man/BiocManager-package.Rd` return 403 to automated requests. This does not
appear on R 4.6.2, R devel, or the GitHub Actions R 4.5.3 check.

## Reverse dependencies

There are 74 reverse dependencies on CRAN: 22 list BiocManager in Imports and
52 in Suggests. Their sources call only exported functions: `install()`,
`repositories()`, `version()`, `available()` and `valid()`; none use `:::`.
The NAMESPACE and the interfaces of exported functions are unchanged in this
release, which fixes bugs and adds an environment variable. Reverse
dependency checks were not run.
