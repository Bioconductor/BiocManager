context("install()")

test_that("Arguments are validated", {
    expect_error(
        install("foo", "bar"),
        "all '...' arguments to 'install\\(\\)' must be named"
    )
    expect_error(install(TRUE), "is.character\\(pkgs\\) is not TRUE")
    expect_error(install(ask="foo"), "is.logical\\(ask\\) is not TRUE")
})

test_that("Helpers filter the right packages", {
    .install_filter_r_repos <- BiocManager:::.install_filter_r_repos
    .install_filter_github_repos <- BiocManager:::.install_filter_github_repos

    r <- "foo"
    http <- c("http://foo.bar/baz", "https://foo.bar/baz")
    github <- c("foo/bar", "foo/bar@baz")
    all <- c(r, http, github)

    expect_identical(c(r, http), .install_filter_r_repos(all))
    expect_identical(github, .install_filter_github_repos(all))
})

test_that(".install_repos() works", {
    .skip_if_misconfigured()
    skip_if_offline()
    repos <- repositories()
    old_pkgs <- matrix(
        c("pkgB", "/home/user/dir"), 1, 2,
        dimnames=list("pkgB", c("Package", "LibPath")))
    inst_pkgs <- matrix(
        c("pkgA", "/home/user/dir"), 1, 2,
        dimnames=list("pkgA", c("Package", "LibPath")))
    expect_identical(
        character(0),
        .install_repos(
            character(), old_pkgs, inst_pkgs, repos = repos, force = FALSE
        )
    )
})

test_that(".install_github() works", {
    .skip_if_misconfigured()
    skip_if_offline()
    repos <- repositories()
    expect_identical(
        character(0),
        .install_github(character(), repos = repos, update = FALSE, ask = TRUE)
    )
})

test_that("Versions are checked in install", {
    expect_error(install(version = "0.1"))
    expect_error(install(1:3))
    expect_error(install(NA))
    expect_error(install(c("BioStrings", "S4Vectors", NA)))
    expect_error(install(site_repository = c("string1", "string2")))
    expect_error(install(TRUE))
    expect_error(install(ask = "No"))
    expect_error(install(ask = c("No", "Yes", NA)))
    expect_error(install(version = c("3.7", "3.6")))
    expect_error(install(version = character()))
    expect_error(install(version = ""))
    expect_error(install(version = "3.4.2"))
})

test_that("pkgs are not re-downloaded when force=FALSE", {
    .filter <- BiocManager:::.install_filter_up_to_date

    old_pkgs <- matrix(
        c("pkgB", "/home/user/dir"), 1, 2,
        dimnames=list("pkgB", c("Package", "LibPath")))
    inst_pkgs <- matrix(
        c("pkgA", "pkgB", "/home/user/dir", "/home/user/dir"), 2, 2,
        dimnames=list(c("pkgA", "pkgB"), c("Package", "LibPath")))

    # installed and not old
    expect_warning(.filter("pkgA", inst_pkgs, old_pkgs, FALSE))
    # installed and not old but force
    expect_identical(.filter("pkgA", inst_pkgs, old_pkgs, TRUE), "pkgA")

    # installed and old
    expect_identical(.filter("pkgB", inst_pkgs, old_pkgs, FALSE), "pkgB")
    expect_identical(.filter("pkgB", inst_pkgs, old_pkgs, TRUE), "pkgB")

    # not installed and no info on old
    expect_identical(.filter("pkgC", inst_pkgs, old_pkgs, FALSE), "pkgC")
})

context("install(update = TRUE) filters un-updatable packages")

test_that("masked packages are filtered", {
    .filter <- BiocManager:::.package_filter_masked

    pkgs0 <- matrix(
        character(), 0, 2,
        dimnames=list(NULL, c("Package", "LibPath")))

    expect_identical(pkgs0, .filter(pkgs0))

    paths <- c(tempfile(), tempfile())
    for (path in paths) dir.create(path)
    oLibPaths <- .libPaths()
    on.exit(.libPaths(oLibPaths))
    .libPaths(paths)

    pkgs <- matrix(
        c("Foo", "Bar", "Baz", "Bim", paths, paths), 4, 2,
        dimnames=list(c("Foo", "Bar", "Baz", "Bim"), c("Package", "LibPath")))
    expect_identical(pkgs, .filter(pkgs))
    expect_identical(pkgs[c(1, 3, 2),], .filter(pkgs[c(1, 3, 2),]))

    pkgs <- matrix(
        c("Foo", "Bar", "Foo", paths, paths[2]), 3, 2,
        dimnames=list(c("Foo", "Bar", "Foo"), c("Package", "LibPath")))
    expect_identical(pkgs[1:2,], .filter(pkgs))
    pkgs <- pkgs[3:1,]
    expect_identical(pkgs[2:3,], .filter(pkgs))
})

test_that("unwriteable packages are not considered", {
    .filter <- BiocManager:::.package_filter_unwriteable
    ## setup
    dir.create(p0 <- tempfile())
    on.exit(unlink(p0, recursive=TRUE))

    pkgs0 <- matrix(
        character(), 0, 2,
        dimnames=list(NULL, c("Package", "LibPath")))

    pkgs <- pkgs0
    expect_identical(pkgs, .filter(pkgs, NULL))
    expect_identical(pkgs, .filter(pkgs, character()))
    expect_identical(pkgs, .filter(pkgs, tempdir()))

    pkgs <- matrix(c("Foo", p0), 1, byrow=TRUE,
                   dimnames=list("Foo", c("Package", "LibPath")))
    expect_identical(pkgs, .filter(pkgs, NULL))
    expect_identical(pkgs, .filter(pkgs, p0))

    p1 <- tempfile()
    pkgs <- matrix(c("Foo", p1), 1, byrow=TRUE,
                   dimnames=list("Foo", c("Package", "LibPath")))
    expect_identical(pkgs[FALSE,, drop=FALSE], .filter(pkgs, NULL))
    expect_identical(pkgs[FALSE,, drop=FALSE], .filter(pkgs, p1))
    expect_identical(pkgs, .filter(pkgs, p0))

    pkgs <- matrix(
        c("Foo", p0, "Bar", p1, "Baz", p0), 3, 2, byrow=TRUE,
        dimnames=list(c("Foo", "Bar", "Baz"), c("Package", "LibPath")))
    expect_identical(pkgs[c(1, 3),], .filter(pkgs, NULL))
    expect_identical(pkgs, .filter(pkgs, p0))
    expect_identical(pkgs0, .filter(pkgs, p1))

    expect_message(.filter(pkgs, NULL), "^Installation paths not writeable")

    ## many packages produce a string > 8192 chars; should not error (#211)
    many_pkgs <- paste0("package", seq_len(1000))
    pkgs_many <- matrix(
        c(many_pkgs, rep(p1, 1000)), 1000, 2,
        dimnames=list(many_pkgs, c("Package", "LibPath")))
    expect_message(
        .filter(pkgs_many, NULL),
        "^Installation paths not writeable"
    )

    if (.Platform$OS.type == "windows")
        ## how to create a read-only directory?
        return(TRUE)

    isDirRnW <- dir.create(p2 <- tempfile(), mode="0400") # read but not write
    skip_if_not(isDirRnW)
    pkgs <- matrix(c("Foo", p2), 1, byrow=TRUE,
                   dimnames=list("Foo", c("Package", "LibPath")))
    expect_identical(pkgs0, .filter(pkgs, NULL))

    pkgs <- matrix(
        c("Foo", p0, "Bar", p2, "Baz", p0), 3, 2, byrow=TRUE,
        dimnames=list(c("Foo", "Bar", "Baz"), c("Package", "LibPath")))
    expect_identical(pkgs[c(1, 3),], .filter(pkgs, NULL))
    expect_identical(pkgs0, .filter(pkgs, p2))

    Sys.chmod(p2, mode="0700")
    unlink(p2, recursive=TRUE)
})

test_that("packages can be written", {
    skip("too idiosyncratic for standardized testing")

    lib <- system.file(package="BiocManager", "tests", "cases",
        "lib", "Biobase")
    dir.create(locked <- tempfile())
    file.copy(lib, locked, recursive=TRUE)

    oLibPaths <- .libPaths()
    on.exit(.libPaths(oLibPaths))
    .libPaths(c(locked, .libPaths()))

    Sys.chmod(locked, mode="0500")
    install()
    Sys.chmod(locked, mode="0700")
})

context("install(version =, ask=...) works")

test_that(".install_ask_up_or_down_grade() works non-interactively", {
    skip_if(interactive())
    expect_equal(
        FALSE,
        .install_ask_up_or_down_grade("xx", npkgs = 1L, cmp = 1L, ask = TRUE)
    )
    expect_equal(
        TRUE,
        .install_ask_up_or_down_grade("xx", npkgs = 1L, cmp = 1L, ask = FALSE)
    )
})

test_that("install() fails with different version (non-interactive)", {
    map <- BiocManager:::.version_map()
    incr <- 1L
    version <-
        package_version(paste(version()$major, version()$minor + incr, sep="."))
    expect_error(install(version = version))
})

test_that("install() passes the force argument to .install", {
    .skip_if_misconfigured()
    skip_if_offline()
    expect_true(
        with_mocked_bindings(
            .install = function(...) {
                list(...)[['force']]
            },
            .version_compare = function(...) {
                0L
            },
            suppressMessages(
                install(force = TRUE, update = FALSE)
            )
        )
    )
    expect_false(
        with_mocked_bindings(
            .install = function(...) {
                list(...)[['force']]
            },
            .version_compare = function(...) {
                0L
            },
            suppressMessages(
                install(force = FALSE, update = FALSE)
            )
        )
    )
    expect_true(
        with_mocked_bindings(
            .install = function(...) {
                list(...)[['force']]
            },
            .version_compare = function(...) {
                1L
            },
            .install_n_invalid_pkgs = function(...) {
                0L
            },
            .install_updated_version = function(...) {
                pkgs <<- list(...)[['force']]
            },
            suppressMessages(
                install(force = TRUE, update = FALSE, ask = FALSE)
            )
        )
    )
    expect_false(
        with_mocked_bindings(
            .install = function(...) {
                list(...)[['force']]
            },
            .version_compare = function(...) {
                1L
            },
            .install_n_invalid_pkgs = function(...) {
                0L
            },
            .install_updated_version = function(...) {
                pkgs <<- list(...)[['force']]
            },
            suppressMessages(
                install(force = FALSE, update = FALSE, ask = FALSE)
            )
        )
    )
    expect_false(
        with_mocked_bindings(
            .install = function(...) {
                list(...)[['update']]
            },
            .version_compare = function(...) {
                1L
            },
            .install_n_invalid_pkgs = function(...) {
                0L
            },
            .install_updated_version = function(...) {
                pkgs <<- list(...)[['update']]
            },
            suppressMessages(
                install(force = FALSE, update = FALSE, ask = FALSE)
            )
        )
    )    
    expect_false(
        with_mocked_bindings(
            .install = function(...) {
                list(...)[['ask']]
            },
            .version_compare = function(...) {
                1L
            },
            .install_n_invalid_pkgs = function(...) {
                0L
            },
            .install_updated_version = function(...) {
                pkgs <<- list(...)[['ask']]
            },
            suppressMessages(
                install(force = FALSE, update = FALSE, ask = FALSE)
            )
        )
    )    
    expect_null(
        with_mocked_bindings(
            .install = function(...) {
                list(...)[['checkBuilt']]
            },
            .version_compare = function(...) {
                1L
            },
            .install_n_invalid_pkgs = function(...) {
                0L
            },
            .install_updated_version = function(...) {
                pkgs <<- list(...)[['checkBuilt']]
            },
            suppressMessages(
                install(
                    force = FALSE, checkBuilt = TRUE,
                    update = FALSE, ask = FALSE
                )
            )
        )
    )
})

context("install() respects dependencies for up-to-date packages")

test_that(".install_repos() installs missing dependencies of up-to-date pkgs", {
    capture_warns <- function(expr) {
        warns <- character()
        withCallingHandlers(
            expr,
            warning = function(w) {
                warns <<- c(warns, conditionMessage(w))
                invokeRestart("muffleWarning")
            }
        )
        warns
    }
    make_tbl <- function(rows) {
        cols <- c(
            "Package", "LibPath", "Version",
            "Depends", "Imports", "LinkingTo", "Suggests", "Enhances"
        )
        mat <- matrix(
            NA_character_, nrow = length(rows), ncol = length(cols),
            dimnames = list(names(rows), cols)
        )
        for (nm in names(rows)) {
            mat[nm, names(rows[[nm]])] <- rows[[nm]]
        }
        mat
    }

    inst_pkgs <- make_tbl(list(
        pkgA = c(
            Package = "pkgA", LibPath = "/lib", Version = "1.0.0",
            Depends = "R (>= 4.0.0)", Imports = "pkgB",
            Suggests = "pkgC, pkgMissing"
        ),
        pkgB = c(Package = "pkgB", LibPath = "/lib", Version = "1.0.0")
    ))
    old_pkgs <- matrix(
        character(), 0, 2,
        dimnames = list(NULL, c("Package", "LibPath"))
    )
    avail_pkgs <- make_tbl(list(
        pkgA = c(
            Package = "pkgA", Version = "1.0.0",
            Depends = "R (>= 4.0.0)", Imports = "pkgB",
            Suggests = "pkgC, pkgMissing"
        ),
        pkgB = c(Package = "pkgB", Version = "1.0.0"),
        pkgC = c(Package = "pkgC", Version = "1.0.0", Imports = "pkgD"),
        pkgD = c(Package = "pkgD", Version = "1.0.0"),
        pkgX = c(Package = "pkgX", Version = "1.0.0")
    ))

    ## dependencies = TRUE installs available Suggests (pkgC) with dep_arg = NA
    ## and warns about unavailable Suggests (pkgMissing) without re-installing pkgA
    calls <- list()
    warns <- with_mocked_bindings(
        .inet_install.packages = function(...) {
            calls[[length(calls) + 1L]] <<- list(...)
        },
        capture_warns(suppressMessages(
            .install_repos(
                "pkgA", old_pkgs, inst_pkgs,
                lib = .libPaths()[1], repos = "https://example.org",
                force = FALSE, availPkgs = avail_pkgs,
                dependencies = TRUE
            )
        ))
    )
    expect_true(any(grepl("not installed when version\\(s\\)", warns)))
    expect_true(any(grepl("dependency 'pkgMissing' is not available", warns)))
    expect_length(calls, 1L)
    expect_identical(calls[[1L]]$pkgs, "pkgC")
    expect_true(is.na(calls[[1L]]$dependencies))

    ## dependencies = FALSE and NULL do not install Suggests
    for (dep_val in list(FALSE, NULL)) {
        calls <- list()
        with_mocked_bindings(
            .inet_install.packages = function(...) {
                calls[[length(calls) + 1L]] <<- list(...)
            },
            expect_warning(
                suppressMessages(
                    .install_repos(
                        "pkgA", old_pkgs, inst_pkgs,
                        lib = .libPaths()[1], repos = "https://example.org",
                        force = FALSE, availPkgs = avail_pkgs,
                        dependencies = dep_val
                    )
                ),
                "not installed when version\\(s\\) same as or greater"
            )
        )
        expect_length(calls, 0L)
    }

    ## character dependencies are forwarded as-is
    calls <- list()
    warns <- with_mocked_bindings(
        .inet_install.packages = function(...) {
            calls[[length(calls) + 1L]] <<- list(...)
        },
        capture_warns(suppressMessages(
            .install_repos(
                "pkgA", old_pkgs, inst_pkgs,
                lib = .libPaths()[1], repos = "https://example.org",
                force = FALSE, availPkgs = avail_pkgs,
                dependencies = c("Depends", "Imports", "Suggests")
            )
        ))
    )
    expect_true(any(grepl("not installed when version\\(s\\)", warns)))
    expect_true(any(grepl("dependency 'pkgMissing' is not available", warns)))
    expect_length(calls, 1L)
    expect_identical(calls[[1L]]$pkgs, "pkgC")
    expect_identical(
        calls[[1L]]$dependencies,
        c("Depends", "Imports", "Suggests")
    )

    ## version constraints on already-installed Suggests are respected
    inst_ver <- make_tbl(list(
        pkgA = c(
            Package = "pkgA", LibPath = "/lib", Version = "1.0.0",
            Suggests = "pkgC (>= 2.0.0)"
        ),
        pkgC = c(Package = "pkgC", LibPath = "/lib", Version = "1.0.0")
    ))
    avail_ver <- make_tbl(list(
        pkgA = c(
            Package = "pkgA", Version = "1.0.0",
            Suggests = "pkgC (>= 2.0.0)"
        ),
        pkgC = c(Package = "pkgC", Version = "2.0.0")
    ))
    calls <- list()
    with_mocked_bindings(
        .inet_install.packages = function(...) {
            calls[[length(calls) + 1L]] <<- list(...)
        },
        expect_warning(
            suppressMessages(
                .install_repos(
                    "pkgA", old_pkgs, inst_ver,
                    lib = .libPaths()[1], repos = "https://example.org",
                    force = FALSE, availPkgs = avail_ver,
                    dependencies = TRUE
                )
            ),
            "not installed"
        )
    )
    expect_length(calls, 1L)
    expect_identical(calls[[1L]]$pkgs, "pkgC")

    ## mixed new + up-to-date packages install both appropriately
    calls <- list()
    warns <- with_mocked_bindings(
        .inet_install.packages = function(...) {
            calls[[length(calls) + 1L]] <<- list(...)
        },
        capture_warns(suppressMessages(
            .install_repos(
                c("pkgA", "pkgX"), old_pkgs, inst_pkgs,
                lib = .libPaths()[1], repos = "https://example.org",
                force = FALSE, availPkgs = avail_pkgs,
                dependencies = TRUE
            )
        ))
    )
    expect_true(any(grepl("not installed when version\\(s\\)", warns)))
    expect_true(any(grepl("dependency 'pkgMissing' is not available", warns)))
    expect_length(calls, 2L)
    expect_identical(calls[[1L]]$pkgs, "pkgX")
    expect_true(isTRUE(calls[[1L]]$dependencies))
    expect_identical(calls[[2L]]$pkgs, "pkgC")
    expect_true(is.na(calls[[2L]]$dependencies))
})

test_that("install() respects dependencies = TRUE end-to-end (#161)", {
    .skip_if_misconfigured()
    skip_if_offline()

    tmp <- tempfile()
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

    repo <- file.path(tmp, "repo")
    contrib <- file.path(repo, "src", "contrib")
    dir.create(contrib, recursive = TRUE)

    make_pkg <- function(name, imports = NULL, suggests = NULL) {
        d <- file.path(tmp, "src", name)
        dir.create(file.path(d, "R"), recursive = TRUE)
        desc <- c(
            paste0("Package: ", name),
            "Version: 1.0.0",
            "Title: Test",
            "Description: Test",
            "License: MIT",
            "Author: Test",
            "Maintainer: Test <t@example.com>"
        )
        if (!is.null(imports))
            desc <- c(desc, paste0("Imports: ", paste(imports, collapse = ", ")))
        if (!is.null(suggests))
            desc <- c(
                desc, paste0("Suggests: ", paste(suggests, collapse = ", "))
            )
        writeLines(desc, file.path(d, "DESCRIPTION"))
        writeLines("export(f)", file.path(d, "NAMESPACE"))
        writeLines("f <- function() 1", file.path(d, "R", "f.R"))
        old <- setwd(file.path(tmp, "src"))
        on.exit(setwd(old))
        utils::tar(
            file.path(contrib, paste0(name, "_1.0.0.tar.gz")),
            files = name, compression = "gzip", tar = "internal"
        )
    }

    make_pkg("pkgE")
    make_pkg("pkgD")
    make_pkg("pkgC", imports = "pkgD", suggests = "pkgE")
    make_pkg("pkgB")
    make_pkg("pkgA", imports = "pkgB", suggests = "pkgC")
    tools::write_PACKAGES(contrib, type = "source")

    lib <- file.path(tmp, "lib")
    dir.create(lib)
    repo_url <- paste0("file:///", normalizePath(repo, winslash = "/"))

    withr::local_libpaths(c(lib, .libPaths()))
    withr::local_options(list(
        repos = c(CRAN = repo_url),
        BiocManager.check_repositories = FALSE
    ))
    withr::local_envvar(list(R_BIOC_VERSION = as.character(version())))

    suppressMessages(
        install("pkgA", lib = lib, update = FALSE, ask = FALSE, type = "source")
    )
    installed_1 <- rownames(installed.packages(lib.loc = lib))
    expect_true(all(c("pkgA", "pkgB") %in% installed_1))
    expect_false(any(c("pkgC", "pkgD", "pkgE") %in% installed_1))

    marker <- file.path(lib, "pkgA", "DESCRIPTION")
    mtime_1 <- file.info(marker)$mtime

    expect_warning(
        suppressMessages(
            install(
                "pkgA", lib = lib, dependencies = TRUE,
                update = FALSE, ask = FALSE, type = "source"
            )
        ),
        "not installed when version\\(s\\) same as or greater"
    )
    installed_2 <- rownames(installed.packages(lib.loc = lib))
    expect_true(all(c("pkgA", "pkgB", "pkgC", "pkgD") %in% installed_2))
    expect_false("pkgE" %in% installed_2)
    expect_identical(file.info(marker)$mtime, mtime_1)
})

