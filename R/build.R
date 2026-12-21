# Create the report cards, index page, and dashboard
#
# The training data, scoring functions, and report card template are in the
# seagrade package, https://tbep-tech.github.io/seagrade. Each year, update the
# data in seagrade with data-raw/trndat.R and data-raw/allyrscrs.R, install the
# new version, then run this script.
#
# install.packages('seagrade', repos = c('https://tbep-tech.r-universe.dev', 'https://cloud.r-project.org'))

library(seagrade)

outdir <- here::here('docs')

# create report cards -------------------------------------------------------------------------

# yrs <- 2026
yrs <- unique(trndat$yr)

purrr::walk(yrs, ~ render_report(trndat, .x, outdir = outdir))

# one report card (grp is the anonymized code from seagrade::grpkey)
# render_report(trndat, 2026, outdir = outdir, grp = '4')

# create index --------------------------------------------------------------------------------

render_index(trndat, outdir = outdir)

# build dashboard -----------------------------------------------------------------------------

# the dashboard runs in the browser and cannot install seagrade, so the scores and
# plot function are copied from the package
save(allyrscrs, file = here::here('app/data/allyrscrs.RData'))

# the plot function is added to a temporary copy of the app
file.copy(here::here('app'), tempdir(), recursive = TRUE)
appdir <- file.path(tempdir(), 'app')
dir.create(file.path(appdir, 'R'), showWarnings = FALSE)
dump(c('show_allyrscr', 'util_grdlev'), file = file.path(appdir, 'R/funcs.R'), envir = asNamespace('seagrade'))

shinylive::export(appdir, here::here('docs/app'))
httpuv::runStaticServer(here::here('docs/app')) # test
