# Seeing regression — Shiny app

This app accompanies the simple linear regression exercise in `ME19549Task14Oct2026.qmd`.

## Open the app

**[Launch the Simple Regression app](https://tiagoamarques.github.io/IllustratingSimpleRegression/)**

The app runs directly in a modern web browser through Shinylive. The source code
is available in this repository.

## Run it

Install Shiny once if needed:

```r
install.packages("shiny")
```

Then open the repository folder as your working directory in R or RStudio and run:

```r
shiny::runApp(".")
```

The app uses only base R graphics plus the `shiny` package. The first tab generates and fits one dataset. The second repeats the same data-generating process and displays the p-value and slope sampling distributions, with the rejection rate interpreted as either Type I error (when `beta1 = 0`) or power (when `beta1 != 0`).

## Publish with GitHub Pages

The GitHub repository is the source of truth. Every push to `main` runs the
GitHub Actions workflow in `.github/workflows/deploy-pages.yml`, exports the app
with Shinylive and publishes it through GitHub Pages.

In **Settings > Pages**, the build source must be set to **GitHub Actions**. The
workflow can also be started manually from the repository's **Actions** tab.

Because Shinylive runs R in the visitor's browser, the first load may take longer
than an ordinary webpage. No continuously running Shiny server is required.
