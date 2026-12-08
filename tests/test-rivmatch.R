# Run from repository root: Rscript tests/test-rivmatch.R
library(sf)
source("rivmatch.R")
pt <- function(labels, y, x = rep(0, length(labels)), crs = 3857) {
  sf::st_as_sf(data.frame(water = labels, x = x, y = y), coords = c("x", "y"), crs = crs)
}
line <- function(labels, y, id = seq_along(labels), crs = 3857) {
  sf::st_sf(water = labels, rid = id, geometry = sf::st_sfc(
    lapply(y, function(z) st_linestring(rbind(c(-10, z), c(10, z)))), crs = crs))
}
p <- pt(c("Briar Cr.", "North Fork Mill Creek", "Little Mill Creek", "Mill River", NA,
          "Kettle Brook", "Kettle Creek", "Briar Creek"), c(0,100,200,300,400,500,600,700))
r <- line(c("Briarr Creek","Briar Creek","South Fork Mill Creek","Big Mill Creek",
            "Mill Creek","Kettl Brook","Kettle Creek","Briar Creek","Briar Creek"),
          c(1,5,101,201,301,501,611,694,706), c("a","b","c","d","e","f","g","h","i"))
out <- rivmatch(p, r, "water", c(8,8,8,8,8,8,5,8), candidate_id = "rid")
stopifnot(
  identical(out$match, c("TRUE","FALSE","FALSE","FALSE","FALSE","MAYBE","FALSE","MAYBE")),
  identical(out$match_reason, c("exact_name","modifier_or_feature_conflict",
    "modifier_or_feature_conflict","modifier_or_feature_conflict","missing_name",
    "fuzzy_lead_only","no_candidate","ambiguous_exact")),
  identical(out$original_geometry, st_geometry(p)),
  isTRUE(all.equal(unname(st_coordinates(out)[,2]), c(5,100,200,300,400,500,600,700))),
  identical(out$candidate_id[1], "b"),
  identical(out$nearest_candidate_distance_m[1], 1),
  identical(as.numeric(out$distance_to_nearest[1]), 5),
  !inherits(out$nearest_candidate_distance_m, "units"),
  inherits(out$distance_to_nearest, "units"),
  identical(p$water, out$water)
)
rev_out <- rivmatch(p, r[nrow(r):1,], "water", c(8,8,8,8,8,8,5,8), candidate_id = "rid")
stopifnot(identical(rev_out$candidate_id, out$candidate_id),
          identical(rev_out$match_reason, out$match_reason),
          identical(st_geometry(rev_out), st_geometry(out)))
stopifnot(nrow(rivmatch(p[FALSE,], r, "water", 5)) == 0)
stopifnot(all(rivmatch(p, r[FALSE,], "water", 5)$match == "FALSE"))
stopifnot(rivmatch(pt("A River", 0), line("A River", 0), "water", 0)$match == "TRUE")
stopifnot(rivmatch(pt("West Fork Bear Creek", 0),
                  line(c("East Fork Bear Creek", "W. Fk. Bear Cr."), c(1,5)),
                  "water", 5)$match == "TRUE")
# International feet must be converted rather than comparing bare numbers.
p_ft <- pt("A River", 0, crs = 2277)
r_ft <- line("A River", 20, crs = 2277)
stopifnot(rivmatch(p_ft, r_ft, "water", 5)$match == "FALSE",
          rivmatch(p_ft, r_ft, "water", 7)$match == "TRUE")
p_ll <- pt("A River", 45, x = -114, crs = 4326)
r_ll <- st_sf(water = "A River",
              geometry = st_as_sfc("LINESTRING (-114.01 45.0001,-113.99 45.0001)", crs = 4326))
old_s2 <- sf_use_s2()
suppressMessages(sf_use_s2(FALSE))
ll <- rivmatch(p_ll, r_ll, "water", 25)
stopifnot(!sf_use_s2(), ll$match == "TRUE", as.numeric(ll$distance_to_nearest) > 10,
          as.numeric(ll$distance_to_nearest) < 15,
          identical(ll$original_geometry, st_geometry(p_ll)))
suppressMessages(sf_use_s2(old_s2))
# CRS mismatch should not alter original CRS/geometry; snaps remain on reference.
mixed <- rivmatch(p_ll, st_transform(r_ll, 32612), "water", 25)
stopifnot(mixed$match == "TRUE", st_crs(mixed) == st_crs(p_ll),
          identical(mixed$original_geometry, st_geometry(p_ll)))
cat("rivmatch: all regression cases passed\n")
