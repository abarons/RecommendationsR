# Recommendations - Market Basket Analysis

This repository contains a complete port, written entirely with GPT-6 Luna, of my original R-based project Market Basket Analysis recommendation
system, from my time as a Junior Data Scientist.
It trains Apriori association rules and generates customer-specific
product recommendations, with a Shiny interface for configuring training,
previewing suggestions, and exporting results. It uses `arules`, `shiny`, and
`bslib`.

## Example

![image info](./screenshots/CaptureMBA.PNG)

## Data format

The default CSV file is `Recommendations/input/customer_items.csv` and must
contain the columns `CustomerIdCode,Transaction`. Each row represents an item
purchased by a customer; rows with the same `CustomerIdCode` form a single
basket. Duplicate customer-item pairs are removed. Copy the template and add
your data:

```powershell
Copy-Item Recommendations/input/customer_items.example.csv Recommendations/input/customer_items.csv
```

If there are items that should not be recommended (for example, demographic
attributes), pass `--exclude-items` with a CSV containing the items in its first
column. These items are excluded from the RHS of the rules.

## Installation and usage

Install the dependencies once:

```r
install.packages(c("arules", "shiny", "bslib"))
```

From the project root, train the model and then generate recommendations:

```powershell
Rscript Recommendations/train_recommendations.R
Rscript Recommendations/predict_recommendations.R
```

If `Rscript` is not in your `PATH`, use the executable path provided by your R
installation.

Default Apriori parameters: minimum support 0.001, minimum confidence 0.2, and
maximum rule length 4. Redundant rules and rules that are not statistically
significant according to Fisher's exact test are removed. The model
(`apriori_model.rds`) and rules (`association_rules.csv`) are saved in
`Recommendations/output/`. Recommendations are exported to
`customer_recommendations.csv` with columns compatible with the historical
output: `customerIdCode`, `RHS`, `Confidence`, and `ConfidenceLevel`. Products
already present in a basket are not suggested; for each product, the rule with
the highest confidence is retained.

To limit the number of results per customer:

```powershell
Rscript Recommendations/predict_recommendations.R --top-n 10
```

## Tests

```powershell
Rscript Recommendations/tests/test_recommendations.R
```

## Front end

The Shiny app lets you upload a CSV, set the support and confidence thresholds,
and train Apriori. Its compact interface separates the overview, suggestion
preview, and exports into tabs; the download includes all results.

```powershell
Rscript Recommendations/samples/generate_sample.R
Rscript -e "shiny::runApp('Recommendations')"
```

The generator creates `Recommendations/samples/customer_items_sample.csv` with
more than 500 synthetic rows and reproducible associations between generic
items. To use the included sample, click **Use sample dataset**.
