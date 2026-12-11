# Reproducing article RJ-2025-64

The article source is `RQTI-package.Rmd` at the root of the extracted archive.

## Install rqti from CRAN

The article was built and checked with rqti 1.4.0 from CRAN.

```r
install.packages("rqti", repos = "https://cloud.r-project.org")
```

If a later version has replaced 1.4.0 on CRAN, its source remains available in
the CRAN archive:

```r
install.packages(
  "https://cran.r-project.org/src/contrib/Archive/rqti/rqti_1.4.0.tar.gz",
  repos = NULL, type = "source"
)
```

Install the other packages listed in `_Rpackages.txt` from CRAN. The article also
requires Pandoc and a working LaTeX installation; optional `xmllint` gives the
more detailed validation diagnostic shown in the manuscript. No LMS credentials
are required for reproduction.

## Build the manuscript and run the analyses

Run these commands from the extracted archive directory:

```r
rmarkdown::render("RQTI-package.Rmd",
  output_format = rjtools::rjournal_pdf_article())
knitr::purl("RQTI-package.Rmd", output = "RQTI-package.R",
  documentation = 1, quiet = TRUE)
source("scripts/reproduce.R")
```

To rebuild the HTML version from the same source, run:

```r
rmarkdown::render("RQTI-package.Rmd",
  output_format = rjtools::rjournal_web_article(self_contained = TRUE))
```

The HTML build uses CRAN's task view index. The QTI checks run in a separate R
process so the article renderer's formatting stays out of the generated XML.

For the analyses alone, run `Rscript scripts/reproduce.R` to reproduce the
executable examples and assessment-result summaries from the supplied generated R script.
`RQTI-package.R` contains the R code extracted from the manuscript.
`scripts/reproduce.R` runs that code, checks the rqti version and numerical
summaries, and records the session information.
Interactive previews and live LMS API calls remain commented out in that script.
The source sets a seed for reproducible random examples.

`output/analysis/` receives the numerical summaries and session information.

The separately developed exams2rqti prototype is available at
https://github.com/johannes-titz/exams2rqti. It is not required to reproduce the
article's established R/exams XML-import workflow.
