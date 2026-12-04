#'  Fasteignaverð spálíkan - valuation model for a single residential property
#'  Inputs, fetched from HMS into data/ when missing: kaupskra.csv (purchase register) and Stadfangaskra.csv (address register)
#'  1. price index by postcode group x type x month, built from the sales
#'  2. valuation model (xgboost) on price per m2 relative to the index, with property features, location,
#'     comparable sales and the official assessment in force at sale
#'  Tested out of time (each year predicted by models trained on earlier years only) against the baseline
#'  assessment x index, and on postcodes the model never saw
#'  Run as: Rscript model.R <project root>
suppressPackageStartupMessages({ library(data.table); library(mgcv); library(xgboost) })
set.seed(1)

ROOT <- { a <- commandArgs(trailingOnly = TRUE); if (length(a)) a[1] else getwd() }
p_data <- function(...) file.path(ROOT, "data", ...)
p_out  <- function(...) file.path(ROOT, "output", ...)
dir.create(p_out(), showWarnings = FALSE); dir.create(p_data(), showWarnings = FALSE)
MIN_CELL <- 10L     #no statistic is written for cells with fewer obs than this
RES_TYPES <- c("Fjölbýli", "Sérbýli", "Einbýli")
LAG <- 2L           #months between what the model can know and the sale
URLS <- c(kaupskra.csv = "https://frs3o1zldvgn.objectstorage.eu-frankfurt-1.oci.customer-oci.com/n/frs3o1zldvgn/b/public_data_for_download/o/kaupskra.csv",
          Stadfangaskra.csv = "https://gis.fasteignaskra.is/geoserver/wfs?service=WFS&version=1.0.0&request=GetFeature&typeName=public:Stadfangaskra&outputFormat=csv")

say <- function(...) cat(sprintf(...), "\n", sep = "")
ym <- function(d) year(d) * 12L + month(d) - 1L           #month counter
ym_label <- function(k) sprintf("%d-%02d", k %/% 12L, k %% 12L + 1L)
feb_ref <- function(vintage) (vintage - 1L) * 12L + 1L    #february the year before the vintage, its price reference

#'  Region from the municipality number: 0 Reykjavik, 1xxx rest of the capital area, then by first digit
region_of <- function(svfn) {
  s <- as.integer(svfn)
  fifelse(s == 0L, "Reykjavik", fifelse(s < 2000L, "Capital-other", fifelse(s < 3000L, "Sudurnes", fifelse(s < 4000L, "Vesturland",
  fifelse(s < 5000L, "Vestfirdir", fifelse(s < 6000L, "Nordurland-vestra", fifelse(s < 7000L, "Nordurland-eystra",
  fifelse(s < 8000L, "Austurland", "Sudurland"))))))))
}

#write an aggregate table, cells below MIN_CELL are blanked when a count column is given
write_out <- function(x, name, n_col = NULL) {
  x <- as.data.table(x)
  if (!is.null(n_col) && n_col %in% names(x)) {
    small <- x[[n_col]] < MIN_CELL
    num <- setdiff(names(x)[vapply(x, is.numeric, TRUE)], n_col)
    for (cl in num) set(x, which(small), cl, NA)
  }
  for (cl in names(x)[vapply(x, is.character, TRUE)]) set(x, j = cl, value = enc2utf8(x[[cl]]))
  fwrite(x, p_out(name))
  invisible(x)
}

##DATA
#fetch the public files when they are not in data/, delete them to get the latest
options(timeout = max(1800, getOption("timeout")))
for (f in names(URLS)) if (!file.exists(p_data(f))) {
  say("downloading %s", f)
  download.file(URLS[[f]], p_data(paste0(f, ".part")), mode = "wb", quiet = TRUE)
  file.rename(p_data(paste0(f, ".part")), p_data(f))
}

##PURCHASE REGISTER
k <- fread(p_data("kaupskra.csv"), sep = ";", encoding = "Latin-1", colClasses = "character", strip.white = TRUE)
setnames(k, tolower(names(k)))
for (cl in names(k)) set(k, j = cl, value = enc2utf8(k[[cl]]))
for (cl in c("kaupverd", "fasteignamat", "fasteignamat_gildandi", "einflm", "lod_flm", "fjherb", "byggar")) set(k, j = cl, value = suppressWarnings(as.numeric(k[[cl]])))
for (cl in c("faerslunumer", "fastnum", "heinum", "svfn", "postnr", "fullbuid", "onothaefur_samningur")) set(k, j = cl, value = as.integer(k[[cl]]))
k[, `:=`(date_sign = as.IDate(substr(utgdag, 1, 10)), date_reg = as.IDate(substr(thinglystdags, 1, 10)))]
k[lod_flmein == "ha", lod_flm := lod_flm * 10000]     #lot size in m2
k[byggar < 1700 | byggar > year(date_sign) + 3, byggar := NA]
k[fjherb > 20, fjherb := NA]
#documents covering several rows, the row price is then not a per property price
k[, n_doc := .N, by = skjalanumer]
k[, `:=`(region = region_of(svfn), t = ym(date_sign), age = pmax(0, year(date_sign) - byggar))]
k[, capital := region %in% c("Reykjavik", "Capital-other")]
k[, vintage := year(date_reg)]     #the assessment reported at sale is the one in force at registration
#price sample: arms length, one property per document, finished, residential, positive values
k[, ok_price := onothaefur_samningur == 0L & n_doc == 1L & fullbuid == 1L & tegund %in% RES_TYPES & kaupverd > 0 & fasteignamat > 0 &
                einflm %between% c(15, 1000)]
k[, lr_fix := log(kaupverd / fasteignamat_gildandi)]     #log price / current assessment
k[!is.finite(lr_fix), lr_fix := NA]
say("kaupskrá: %s rows to %s, price sample %s", format(nrow(k), big.mark = ","), max(k$date_sign), format(k[ok_price == TRUE, .N], big.mark = ","))

##COORDINATES
#one point per address id, ids listed more than once get the median point
sf <- fread(p_data("Stadfangaskra.csv"), select = c("HEINUM", "N_HNIT_WGS84", "E_HNIT_WGS84"), encoding = "UTF-8")
xy <- sf[is.finite(N_HNIT_WGS84) & is.finite(E_HNIT_WGS84),
         .(lat = median(N_HNIT_WGS84), lon = median(E_HNIT_WGS84)), keyby = .(heinum = as.integer(HEINUM))]
xy <- xy[lat > 62 & lat < 68 & lon > -26 & lon < -12]
say("coordinates: %s address ids, contracts matched: %.1f%%", format(nrow(xy), big.mark = ","), 100 * mean(k$heinum %in% xy$heinum))

##PRICE INDEX
# the current assessment is one vintage for every property, so log(price / current assessment) only moves with
# the market. new builds left out since their assessment at sale may not describe the finished unit
s <- k[ok_price == TRUE & is.finite(lr_fix) & !(!is.na(age) & age <= 1)]
s[, tg := fifelse(tegund == "Fjölbýli", "flat", "house")]
#trim ratios more than a factor 2 from the region-quarter median
s[, q := year(date_sign) * 4L + quarter(date_sign) - 1L]
s[, med := median(lr_fix), by = .(region, q)]
n0 <- nrow(s); s <- s[abs(lr_fix - med) <= log(2)]
#postcodes with fewer than 150 sales are pooled within their region
s[, post_c := if (.N >= 150) as.character(postnr) else paste0("other-", region[1]), by = postnr]
s[, `:=`(post_f = factor(post_c), region_f = factor(region), tg_f = factor(tg), g_f = factor(paste(region, tg)))]
say("index: %s sales (%d trimmed), %d postcode groups", format(nrow(s), big.mark = ","), n0 - nrow(s), nlevels(s$post_f))

#national + region + postcode trends, pooled where data is thin
t0 <- Sys.time()
gm <- bam(lr_fix ~ g_f + s(t, k = 80, bs = "cr") + s(t, tg_f, bs = "fs", k = 30, m = 1) + s(t, region_f, bs = "fs", k = 30, m = 1) +
            s(t, post_f, bs = "fs", k = 10, m = 1), data = s, discrete = TRUE, nthreads = 8)
months <- min(s$t):max(s$t)
grid <- unique(s[, .(post_f, region_f, tg_f, g_f)])[, .(t = months), by = .(post_f, region_f, tg_f, g_f)]
pr <- predict(gm, grid, se.fit = TRUE, discrete = TRUE)
grid[, `:=`(v = as.numeric(pr$fit), se = as.numeric(pr$se.fit))]
say("index fit: %.0f s, deviance explained %.3f", as.numeric(Sys.time() - t0, units = "secs"), summary(gm)$dev.expl)

#lookup table: log index by postcode group x type x month (levels only comparable within a series)
E <- grid[, .(v = mean(v), se = mean(se)), keyby = .(post_c = as.character(post_f), tg = as.character(tg_f), t)]
Enat <- E[, .(v = mean(v)), keyby = .(tg, t)]
post_map <- unique(s[, .(postnr, post_c)])[, .SD[1], by = postnr]
Tmin <- min(E$t); Tmax <- max(E$t)

#'  Log index (postcode group x type) at month t for each sale, falls back to the national mean
lidx <- function(postnr, region, tg, t) {
  .pc <- post_map$post_c[match(postnr, post_map$postnr)]
  .pc[is.na(.pc)] <- paste0("other-", region[is.na(.pc)])
  key <- data.table(post_c = .pc, tg = as.character(tg), t = pmin(pmax(as.integer(t), Tmin), Tmax))
  out <- E[key, on = c("post_c", "tg", "t"), v]
  miss <- is.na(out); if (any(miss)) out[miss] <- Enat[key[miss, .(tg, t)], on = c("tg", "t"), v]
  out
}

base15 <- (2015L * 12L):(2015L * 12L + 11L)
ix_out <- E[, .(month = ym_label(t), t, index = 100 * exp(v - mean(v[t %in% base15])), se_log = se), by = .(post_c, tg)]
ix_out <- merge(ix_out, s[, .(n_sales = .N), by = .(post_c, tg)], by = c("post_c", "tg"))
write_out(ix_out[, .(postcode = post_c, type = tg, month, index = round(index, 2), se_log = round(se_log, 4), n_sales)],
          "index_postcode.csv", "n_sales")

##SAMPLE AND FEATURES
#every single property, finished, residential contract from 2012, flagged ones are scored but never trained on
u <- k[tegund %in% RES_TYPES & n_doc == 1L & fullbuid == 1L & kaupverd > 0 & fasteignamat > 0 & einflm %between% c(15, 1000) &
         vintage %between% c(2012, 2026) & year(date_sign) >= 2012]
u[, tg := fifelse(tegund == "Fjölbýli", "flat", "house")]
u[, `:=`(lat = xy[.(u$heinum), lat], lon = xy[.(u$heinum), lon])]
u[, li := lidx(postnr, region, tg, t - LAG)]
u[, li_ref := lidx(postnr, region, tg, feb_ref(vintage))]
u[, base := log(fasteignamat) + li - li_ref]          #baseline in logs: assessment moved to the sale month with the index
u[, `:=`(lp = log(kaupverd), ya = log(kaupverd / einflm) - li)]
u[, `:=`(ls = log(einflm), llot = log1p(fifelse(is.na(lod_flm), 0, lod_flm)), new_build = as.numeric(!is.na(age) & age <= 1),
         type_code = match(tegund, RES_TYPES), floor = suppressWarnings(as.integer(substr(sprintf("%06s", fepilog), 3, 4))),
         rot1 = lat + lon / 2, rot2 = lat - lon / 2, moy = month(date_sign),
         m0_defl = log(fasteignamat / einflm) - li_ref, idx_mom = li - lidx(postnr, region, tg, t - LAG - 12L), horizon = t - feb_ref(vintage),
         street = paste(postnr, sub("\\s*[0-9].*$", "", heimilisfang)), pc_tg = paste(postnr, tg))]
u[floor > 30, floor := NA]
u[, train_ok := onothaefur_samningur == 0L]
say("contracts: %s (arms length %s), with coordinates: %.2f%%", format(nrow(u), big.mark = ","), format(u[train_ok == TRUE, .N], big.mark = ","),
    100 * mean(is.finite(u$lat)))

#'  Comparable sales: mean of a value over earlier arms length sales in a group, known LAG months before the sale
prior <- function(grp, val, nm) {
  a <- u[train_ok == TRUE & is.finite(get(val)), .(sm = sum(get(val)), n = .N), by = c(grp, "t")]
  setorderv(a, c(grp, "t")); a[, `:=`(cs = cumsum(sm), cn = cumsum(n), t_last = t), by = grp]
  x <- u[, c(grp, "t"), with = FALSE][, t := t - LAG]
  m <- a[x, on = c(grp, "t"), roll = TRUE]
  u[, (paste0(nm, "_mean")) := m$cs / m$cn]; u[, (paste0(nm, "_n")) := fifelse(is.na(m$cn), 0L, m$cn)]
  u[, (paste0(nm, "_since")) := x$t - m$t_last]
  invisible(NULL)
}
#same property, same building, same street, same postcode and type
prior("fastnum", "ya", "own_ya"); prior("heinum", "ya", "bld_ya"); prior("street", "ya", "str_ya"); prior("pc_tg", "ya", "pc_ya")

feats <- c("ls", "fjherb", "byggar", "age", "new_build", "type_code", "floor", "llot", "lat", "lon", "rot1", "rot2", "postnr", "svfn",
           "moy", "idx_mom", grep("_ya_", names(u), value = TRUE), "m0_defl", "horizon")
say("features: %d", length(feats))

##MODEL
#'  Fit xgboost with a robust loss, number of trees picked on the last 5 months then refit on everything
#'  The target is centered so the loss starts from zero
fit <- function(tr, refit = TRUE) {
  tr <- tr[is.finite(ya)]; mu <- median(tr$ya)
  cut <- max(tr$t) - 5L
  dm <- function(d) xgb.DMatrix(as.matrix(d[, ..feats]), label = d$ya - mu, nthread = 12)
  par <- list(objective = "reg:pseudohubererror", huber_slope = 0.3, base_score = 0, eta = 0.06, max_depth = 7, min_child_weight = 20, subsample = 0.8,
              colsample_bytree = 0.7, lambda = 2, nthread = 12, tree_method = "hist")
  m <- xgb.train(par, dm(tr[t < cut]), nrounds = 1500, evals = list(val = dm(tr[t >= cut])), early_stopping_rounds = 40, verbose = 0)
  bi <- xgb.attr(m, "best_iteration"); bi <- if (is.null(bi)) 400L else as.integer(bi) + 1L
  if (refit) m <- xgb.train(par, dm(tr), nrounds = as.integer(bi * 1.1), verbose = 0)
  list(m = m, mu = mu)
}
#prediction in log price
pred <- function(mod, d) mod$mu + predict(mod$m, xgb.DMatrix(as.matrix(d[, ..feats]), nthread = 12)) + d$li + d$ls

##OUT OF TIME TEST, 2019-2026
t0 <- Sys.time()
oos <- rbindlist(lapply(2019:2026, function(Y) {
  tr <- u[train_ok == TRUE & t < Y * 12L]; te <- u[t %between% c(Y * 12L, Y * 12L + 11L)]
  mod <- fit(tr)
  te[, .(faerslunumer, fold = Y, lp, base, pl = pred(mod, te))]
}))
say("out of time fits done (%.0f s)", as.numeric(Sys.time() - t0, units = "secs"))
oos <- merge(oos, u[, .(faerslunumer, train_ok, capital, tg, tegund, new_build, kaupverd)], by = "faerslunumer")

#'  Accuracy of predicted vs actual log price
#'  mdape median abs % error, within10/20 share within 10/20%, median_err median signed error (+ means too high),
#'  cod and prd the IAAO dispersion and regressivity measures of the predicted / price ratio
metrics <- function(pl, lp) {
  e <- pl - lp; ape <- abs(exp(e) - 1); ratio <- exp(e)
  list(n = length(e), mdape = round(100 * median(ape), 2), mape = round(100 * mean(pmin(ape, 2)), 2), within10 = round(100 * mean(ape <= .1), 1),
       within20 = round(100 * mean(ape <= .2), 1), median_err = round(100 * (median(ratio) - 1), 2),
       cod = round(100 * mean(abs(ratio - median(ratio))) / median(ratio), 1), prd = round(mean(ratio) / (sum(exp(pl)) / sum(exp(lp))), 3))
}
#scored on arms length sales only, next to the baseline
long <- melt(oos[train_ok == TRUE & is.finite(base)], measure.vars = c("base", "pl"), variable.name = "model", value.name = "pred")
long[, model := fifelse(model == "base", "assessment x index", "valuation model")]
long <- long[is.finite(pred)]
cat("\naccuracy, all test years 2019-2026 (arms length sales):\n")
ov <- long[, metrics(pred, lp), keyby = model]; print(ov)
cat("\nmedian abs % error by test year:\n"); by_y <- long[, metrics(pred, lp), keyby = .(model, fold)]
print(dcast(by_y, model ~ fold, value.var = "mdape"))
cat("\nby area and type, 2022-2026:\n"); by_c <- long[fold >= 2022, metrics(pred, lp), keyby = .(area = fifelse(capital, "capital", "rest"), tegund, model)]
print(dcast(by_c, area + tegund ~ model, value.var = c("mdape", "within10")))
#price fifths within year x area x type
long[, pq := cut(kaupverd, quantile(kaupverd, 0:5 / 5), include.lowest = TRUE, labels = paste0("Q", 1:5)), by = .(fold, capital, tg)]
cat("\nby price fifth, 2022-2026: median abs % error and median signed error\n")
by_q <- long[fold >= 2022, metrics(pred, lp), keyby = .(model, pq)]
print(dcast(by_q, model ~ pq, value.var = c("mdape", "median_err")))
cat("\nnew builds vs existing, 2022-2026:\n")
print(dcast(long[fold >= 2022, metrics(pred, lp), keyby = .(model, new_build)], model ~ new_build, value.var = c("n", "mdape")))
write_out(ov, "accuracy_overall.csv", "n"); write_out(by_y, "accuracy_by_year.csv", "n"); write_out(by_c, "accuracy_by_area_type.csv", "n")
write_out(by_q, "accuracy_by_price_fifth.csv", "n")

##SPATIAL HOLD OUT
#2025 sales in a block of postcodes, model trained without that block and without any local sales history
blocks <- data.table(postnr = sort(unique(u$postnr)))[, b := sample(rep(1:5, length.out = .N))]
u[, b := blocks[match(u$postnr, postnr), b]]
loc <- grep("^(own|bld|str|pc)_", names(u), value = TRUE)
sp <- rbindlist(lapply(1:5, function(bb) {
  tr <- u[train_ok == TRUE & t < 2025L * 12L & b != bb]; te <- copy(u[train_ok == TRUE & t %between% c(2025L * 12L, 2025L * 12L + 11L) & b == bb])
  for (cl in loc) set(te, j = cl, value = NA)
  mod <- fit(tr, refit = FALSE)
  te[, .(lp, base, pl = pred(mod, te))]
}))
cat("\nspatial hold out (2025 sales in postcodes the model never saw, no local sales history):\n")
spm <- rbind(cbind(model = "assessment x index", as.data.table(sp[is.finite(base), metrics(base, lp)])),
             cbind(model = "valuation model", as.data.table(sp[is.finite(pl), metrics(pl, lp)])))
print(spm); write_out(spm, "accuracy_spatial_holdout.csv", "n")

##FINAL MODEL ON ALL ARMS LENGTH SALES
mod <- fit(u[train_ok == TRUE])
imp <- xgb.importance(model = mod$m)[1:15, .(feature = Feature, gain = round(Gain, 3))]
cat("\nmost important features (share of gain):\n"); print(imp)
write_out(imp, "feature_importance.csv")
invisible(xgb.save(mod$m, p_out("model.ubj")))
#what value.R needs: index levels, each property from its latest contract, coordinates, the arms length sales
#behind the comparables, the current vintage and the last month in the data
props <- k[tegund %in% RES_TYPES][order(fastnum, date_sign)][!duplicated(fastnum, fromLast = TRUE),
          .(fastnum, heimilisfang, postnr, heinum, svfn, region, tegund, einflm, fjherb, byggar, fepilog, lod_flm, fasteignamat_gildandi)]
cmp <- u[train_ok == TRUE & is.finite(ya), .(fastnum, heinum, street, pc_tg, t, ya)]
saveRDS(list(feats = feats, LAG = LAG, mu = mod$mu, vintage = max(u$vintage), t_last = max(k$t), E = E, Enat = Enat,
             post_map = post_map, props = props, xy = xy[heinum %in% props$heinum], cmp = cmp), p_out("model_meta.rds"))
say("\nwritten: output/")
