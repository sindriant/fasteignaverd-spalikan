# Fasteignaverð spálíkan

Valuation model for a single residential property in Iceland, built on the public purchase register (kaupskrá) and
the address register (Staðfangaskrá), both from HMS.

## Contents

| Path | |
|---|---|
| `model.R` | The model: price index, features, out-of-time test, spatial hold-out and the final fit |
| `data/kaupskra_clean.rds` | Cleaned purchase register, one row per contract line |
| `data/Stadfangaskra.csv` | Address register, used for the coordinates of each address id (`HEINUM`) |
| `output/` | Result tables, the price index and the fitted model (`model.ubj`, `model_meta.rds`) |

## Running

```
Rscript model.R "$(pwd)"
```

Needs R with `data.table`, `mgcv` and `xgboost`. Takes a few minutes.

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
| Median signed error | -4.95% | +0.41% |
| New builds, 2022-2026 | 14.72% | 4.82% |
| Postcodes never seen (2025) | 6.61% | 8.28% |

Where an area has no sales history, the assessment x index baseline is the better value. The index is fitted on
all years, so the out-of-time errors are somewhat optimistic for both columns.
