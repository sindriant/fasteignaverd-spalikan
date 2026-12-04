#'  Value a residential property with the fitted model in output/ (run model.R first)
#'  value(fastnum, month): fastnum is one or more property numbers (fastanúmer), month is "YYYY-MM" and by default the
#'  last month in the data. Details of the property come from its latest contract in kaupskrá and the assessment is
#'  the current one (fasteignamat_gildandi). Prices in thousand ISK
#'  Use from the project root: source("value.R"), needs only output/
suppressPackageStartupMessages({ library(data.table); library(xgboost) })

RES_TYPES <- c("Fjölbýli", "Sérbýli", "Einbýli")
mt <- readRDS("output/model_meta.rds")
bst <- xgb.load("output/model.ubj")
feb_ref <- function(vintage) (vintage - 1L) * 12L + 1L    #february the year before the vintage, its price reference

#'  Log index (postcode group x type) at month t, falls back to the national mean
lidx <- function(postnr, region, tg, t) {
  .pc <- mt$post_map$post_c[match(postnr, mt$post_map$postnr)]
  .pc[is.na(.pc)] <- paste0("other-", region[is.na(.pc)])
  key <- data.table(post_c = .pc, tg = as.character(tg), t = pmin(pmax(as.integer(t), min(mt$E$t)), max(mt$E$t)))
  out <- mt$E[key, on = c("post_c", "tg", "t"), v]
  miss <- is.na(out); if (any(miss)) out[miss] <- mt$Enat[key[miss, .(tg, t)], on = c("tg", "t"), v]
  out
}

#'  Value of one property in month tt (months since year 0, as t in kaupskrá)
value1 <- function(fn, tt) {
  p <- copy(mt$props[fastnum == fn])
  if (!nrow(p)) stop("no residential contract in kaupskrá for fastnum ", fn)
  if (!is.finite(p$fasteignamat_gildandi)) stop("no current assessment for fastnum ", fn)
  #the property as if sold in month tt with the current assessment, features built as in model.R
  p[, `:=`(t = tt, vintage = mt$vintage, fasteignamat = fasteignamat_gildandi, age = tt %/% 12L - byggar,
           tg = fifelse(tegund == "Fjölbýli", "flat", "house"))]
  ix <- match(p$heinum, mt$xy$heinum)
  p[, `:=`(lat = mt$xy$lat[ix], lon = mt$xy$lon[ix])]
  p[, li := lidx(postnr, region, tg, t - mt$LAG)]
  p[, li_ref := lidx(postnr, region, tg, feb_ref(vintage))]
  p[, `:=`(ls = log(einflm), llot = log1p(fifelse(is.na(lod_flm), 0, lod_flm)), new_build = as.numeric(!is.na(age) & age <= 1),
           type_code = match(tegund, RES_TYPES), floor = suppressWarnings(as.integer(substr(sprintf("%06s", fepilog), 3, 4))),
           rot1 = lat + lon / 2, rot2 = lat - lon / 2, moy = t %% 12L + 1L,
           m0_defl = log(fasteignamat / einflm) - li_ref, idx_mom = li - lidx(postnr, region, tg, t - mt$LAG - 12L), horizon = t - feb_ref(vintage),
           street = paste(postnr, sub("\\s*[0-9].*$", "", heimilisfang)), pc_tg = paste(postnr, tg))]
  p[floor > 30, floor := NA]
  #comparable sales known LAG months before: same property, building, street, postcode and type
  cmp <- mt$cmp[t <= tt - mt$LAG]
  grp <- c(own_ya = "fastnum", bld_ya = "heinum", str_ya = "street", pc_ya = "pc_tg")
  for (nm in names(grp)) {
    s <- cmp[cmp[[grp[nm]]] == p[[grp[nm]]]]
    set(p, j = paste0(nm, "_mean"), value = if (nrow(s)) mean(s$ya) else NA_real_)
    set(p, j = paste0(nm, "_n"), value = nrow(s))
    set(p, j = paste0(nm, "_since"), value = if (nrow(s)) tt - mt$LAG - max(s$t) else NA_integer_)
  }
  pl <- mt$mu + predict(bst, xgb.DMatrix(as.matrix(p[, mt$feats, with = FALSE]))) + p$li + p$ls
  p[, .(fastnum, address = heimilisfang, postnr, month = sprintf("%d-%02d", tt %/% 12L, tt %% 12L + 1L),
        value = round(exp(pl)), baseline = round(exp(log(fasteignamat) + li - li_ref)))]
}

#'  Value of one or more properties, value is the model and baseline the assessment x index
value <- function(fastnum, month = NULL) {
  tt <- if (is.null(month)) mt$t_last else { ym <- as.integer(strsplit(month, "-")[[1]]); ym[1] * 12L + ym[2] - 1L }
  rbindlist(lapply(fastnum, value1, tt = as.integer(tt)))
}
