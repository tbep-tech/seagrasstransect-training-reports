# seagrasstransect-training-reports

Report cards for the annual seagrass transect training in Tampa Bay.

* [Report cards](https://tbep-tech.github.io/seagrasstransect-training-reports/)
* [Multi-year dashboard](https://tbep-tech.github.io/seagrasstransect-training-reports/app/)
* [How scores are calculated](https://tbep-tech.github.io/seagrade/articles/scoring.html)

The training data, scoring functions, and report card template are in the [seagrade](https://tbep-tech.github.io/seagrade) R package. This repository has the published report cards in `docs` and the source files for the dashboard in `app`.

Run `R/build.R` to create the report cards, index page, and dashboard. To add a new year, first update the data in seagrade using the scripts in its `data-raw` folder, then install the new version of the package.
