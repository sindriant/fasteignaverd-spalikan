# Fasteignaverð spálíkan

Valuation model for a single residential property in Iceland, built on the public purchase register (kaupskrá) and
the address register (Staðfangaskrá), both from HMS.

## Contents

| Path | |
|---|---|
| `model.R` | The model: price index, features, out-of-time test, spatial hold-out and the final fit |
| `value.R` | Values a property with the fitted model |
| `output/` | Result tables, the price index and the fitted model (`model.ubj`, `model_meta.rds`) |
| `data/` | Not in the repo. `model.R` downloads [kaupskra.csv](https://frs3o1zldvgn.objectstorage.eu-frankfurt-1.oci.customer-oci.com/n/frs3o1zldvgn/b/public_data_for_download/o/kaupskra.csv) and [Stadfangaskra.csv](https://gis.fasteignaskra.is/geoserver/wfs?service=WFS&version=1.0.0&request=GetFeature&typeName=public:Stadfangaskra&outputFormat=csv) from HMS into it when they are missing |

## Running

```
Rscript model.R "$(pwd)"
```

Needs R with `data.table`, `mgcv` and `xgboost`. The first run downloads the two files (about 90 MB), delete them from
`data/` to fetch the latest. Takes a few minutes.

## Usage

`value.R` values a property by its property number (fastanúmer) in a given month, from the files in `output/`. The
details of the property come from its latest contract in kaupskrá and the assessment is the current one.

```r
source("value.R")
value(c(2027250, 2055838))      # in the last month of the data
#>    fastnum      address postnr   month value baseline
#> 1: 2027250 Hagamelur 16    107 2026-12 91977    87154
#> 2: 2055838     Dalsel 8    109 2026-12 68063    69228

value(2027250, "2026-06")       # in a given month
#>    fastnum      address postnr   month value baseline
#> 1: 2027250 Hagamelur 16    107 2026-06 92420    87543
```

Prices are in thousand ISK. `value` is the model and `baseline` the current assessment moved to that month with the
price index. Only properties that have been sold at least once can be valued, since the details come from kaupskrá.

## Method

1. **Price index** by postcode group x type (flat/house) x month. Each sale's price is compared to the current
   assessment of the same property, which values every property at the same date, so the ratio only moves with
   the market. A hierarchical GAM (national, region and postcode trends) pools the thin postcodes.
2. **Valuation model**: xgboost on log price per m² relative to the index two months before the sale. Inputs are
   size, rooms, year built, floor, lot size, coordinates, postcode and municipality, comparable sales (same
   property, building, street, postcode) known at least two months before the sale, and the assessment in force
   at the sale, deflated to its reference month.
3. **Testing**: each year 2019-2026 is predicted by a model trained on earlier years only, and compared with the
   baseline of the assessment in force moved to the sale month with the index. A spatial hold-out predicts 2025
   sales in postcodes the model never saw.

## Results (arm's-length sales)

| | Assessment x index | Valuation model |
|---|---|---|
| Median abs. error, 2019-2026 | 7.97% | 5.24% |
| Within 10% of price | 59.5% | 75.5% |
| Median signed error | -4.94% | +0.46% |
| New builds, 2022-2026 | 14.70% | 4.75% |
| Postcodes never seen (2025) | 6.60% | 7.92% |

Where an area has no sales history, the assessment x index baseline is the better value. The index is fitted on
all years, so the out-of-time errors are somewhat optimistic for both columns. Results are from kaupskrá as of
3 December 2026 and move a little as HMS adds and revises contracts.
