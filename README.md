# Customer Segmentation and Scoring in R

RFM (recency, frequency, monetary) analysis of sales data: scores customers, groups them with K-Means, and fits linear models to monthly scores.

## Files
| Script | What it does |
|---|---|
| `Database Connection.R` | Connects to Vertica over JDBC and loads the sales data |
| `Clustering.R` | Builds RFM scores, picks clusters (elbow plot, k=6), writes cohorts to CSV and Vertica |
| `MontlyScoring.R` | Builds monthly scores for selected customers, fits linear models, reports RMSE and MAPE |

## Data (not included)
Sales order and invoice CSV extracts. Key columns: `CustCD`, `CustName`, `Date` (mm/dd/yy), `Segment`, `Country`, `Region`, `SQM` (volume), `EUR` (amount).

## Setup
```r
install.packages(c("RJDBC", "MASS", "tseries", "forecast", "sqldf",
                   "lubridate", "mondate", "plotly", "scatterplot3d"))
```
`Clustering.R` needs a Vertica database and its JDBC driver. Keep credentials out of the code.

## Usage
Update the driver path, connection details and `setwd()` paths. Run `Database Connection.R` then `Clustering.R`; `MontlyScoring.R` works from CSV files. Run section by section, as these are exploratory scripts.

## Known issues
- `Database Connection.R` writes the sales data, not the invoice data, to `public.invoice`.
