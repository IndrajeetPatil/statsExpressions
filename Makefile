PKGNAME = `sed -n "s/Package: *\([^ ]*\)/\1/p" DESCRIPTION`
PKGVERS = `sed -n "s/Version: *\([^ ]*\)/\1/p" DESCRIPTION`

all: check

build: install_deps
	R CMD build .

check: build
	R CMD check --no-manual $(PKGNAME)_$(PKGVERS).tar.gz

install_deps:
	Rscript \
	-e 'if (!requireNamespace("remotes")) install.packages("remotes")' \
	-e 'remotes::install_deps(dependencies = TRUE)'

install: build
	R CMD INSTALL $(PKGNAME)_$(PKGVERS).tar.gz

clean:
	@rm -rf $(PKGNAME)_$(PKGVERS).tar.gz $(PKGNAME).Rcheck

update_deps:
	Rscript -e 'options(repos = c(CRAN = "https://packagemanager.posit.co/cran/latest")); usethis::use_tidy_description()'
	Rscript -e 'options(repos = c(CRAN = "https://packagemanager.posit.co/cran/latest")); usethis::use_latest_dependencies(source = "CRAN", overwrite = TRUE)'
	# usethis only bumps Imports/Depends; raise Suggests floors too
	Rscript \
	-e 'ap <- available.packages(repos = "https://packagemanager.posit.co/cran/latest")' \
	-e 'd <- desc::desc_get_deps()' \
	-e 'i <- d$$type == "Suggests" & !d$$package %in% rownames(installed.packages(priority = "base"))' \
	-e 'd$$version[i] <- paste(">=", ap[d$$package[i], "Version"])' \
	-e 'desc::desc_set_deps(d)'
	Rscript -e 'remotes::install_deps(dependencies = TRUE, repos = "https://packagemanager.posit.co/cran/latest")'
	Rscript -e 'roxygen2::roxygenise()'
	Rscript -e 'codemetar::write_codemeta()'

document:
	Rscript -e 'roxygen2::roxygenise()'
	Rscript -e 'rmarkdown::render("README.Rmd")'

format:
	air format .

lint:
	Rscript -e 'lintr::lint_package()'

hooks:
	prek run --all-files

hooks_install:
	prek install
