# Input data and software

Install R and the required packages in an R console:

```r
install.packages(c("data.table", "readxl", "digest", "R.utils", "survival"),
                 repos = "https://cloud.r-project.org")
```

Tested with R 4.6.2, data.table 1.18.6.1, readxl 1.6.0, digest 0.6.39,
R.utils 2.13.0 and survival 3.8.12. The pipeline also uses the packages
distributed with R. PNG export uses Quartz on macOS or Cairo elsewhere.

Download the workbook from [UCI Online Retail II](https://archive.ics.uci.edu/dataset/502/online+retail+ii).
Save the unmodified file as `data/raw/online_retail_II.xlsx` (create `data/raw/`
if needed). The workbook must contain the sheets `Year 2009-2010` and
`Year 2010-2011`. The pipeline checks the workbook SHA-256:

```text
bcbe73b35f5b7babf197fb0cb983a11f5d9ff929078d4aa53d171b1f2df2e980
```

Source: Chen, D. (2012). *Online Retail II* [Dataset]. UCI Machine Learning
Repository. [DOI: 10.24432/C5CG6D](https://doi.org/10.24432/C5CG6D).
UCI distributes the dataset under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
The workbook is downloaded separately.
