# Supplementary Materials for diversity & team-performance meta-analysis

This meta-analysis was conducted as a registered report; see the [Stage 1 registration](https://osf.io/f5qdn/).

Wallrich, L., Opara, V., Wesołowska, M., Barnoth, D., & Yousefi, S. (2024). The relationship between team diversity and team performance: Reconciling promise and reality through a comprehensive meta-analysis registered report. *Journal of Business and Psychology, 39*, 1303–1354. https://doi.org/10.1007/s10869-024-09977-0

[Published article](https://doi.org/10.1007/s10869-024-09977-0) · [Open manuscript](https://osf.io/nscd4/)

# Overview

The supplementary materials are divided into two sections:

- `SM1`: Contains code and details on the search and screening process (not directly reproducible due to intervening manual steps)
- `SM2`: Contains code and results of the analysis (fully reproducible)

The materials are best accessible through the [webpage](https://lukaswallrich.github.io/diversity_meta/) that is build using the code in `create_sm` and saved in `docs`. The data can also be explored through an [interactive web application](https://2ly.link/1xekY).

## Shiny app deployment

The [live app](https://lukaswallrich.shinyapps.io/diversity_meta/) is built with [metaUI](https://github.com/LukasWallrich/metaUI) by `web_app/build_metaui_app.R`, which writes the app to `web_app/metaui_app`. It is deployed to the `lukaswallrich` account on shinyapps.io (app ID `11790098`). GitHub pushes do not automatically redeploy the app.

The app fits the paper's main model (correlated and hierarchical effects, on the attenuation-corrected r scale) and reports 80% prediction intervals, as in the paper. Visitors can switch to the uncorrected correlations. Building needs metaUI 0.2.0.9035 or later; the built app needs only the CRAN packages listed in `web_app/metaui_app/dependencies.csv`.

The app first published with the paper was generated with metaUI 0.1.2 by `web_app/generate_app.Rmd` and then edited by hand. Its code is preserved at git tag `app-metaui-0.1.2`. `web_app/build_references.R` builds `web_app/references.rds`, which links each source to its reference.

Build and deploy from the repository root:

```r
source("web_app/build_metaui_app.R")
rsconnect::deployApp(
  appDir = "web_app/metaui_app",
  appName = "diversity_meta",
  appId = "11790098",
  account = "lukaswallrich",
  server = "shinyapps.io"
)
```

Deployment credentials belong in private local configuration, outside the repository.
