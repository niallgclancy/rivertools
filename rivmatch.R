# Match named sampling points to nearby reference features.
#
# searchdist: radius in metres (or a length with units), scalar or one per point.
# candidate_id: optional stable unique ID column in sf2; also used for diagnostics.
# ambiguity_m: exact matches separated by <= this distance difference are reviewed
#              rather than snapped (default 1 m).
# match retains the legacy strings TRUE, MAYBE and FALSE. Only unambiguous
# normalized exact matches are snapped; fuzzy matches are review leads only.
# Geometry and order are retained for all other rows. original_geometry retains
# pre-snap geometry. distance_to_nearest reports the ranked candidate's distance
# (NA if none was ranked); nearest_candidate_distance_m is strictly spatial.
rivmatch <- function(sf1, sf2, column_name, searchdist,
                     candidate_id = NULL, ambiguity_m = 1) {
  if (!inherits(sf1, "sf") || !inherits(sf2, "sf")) stop("Both inputs must be sf objects.")
  if (length(column_name) != 1L || is.na(column_name) ||
      !column_name %in% names(sf1) || !column_name %in% names(sf2)) {
    stop("column_name must identify a column in both sf objects.")
  }
  if (is.na(sf::st_crs(sf1)) || is.na(sf::st_crs(sf2))) {
    stop("Both inputs need a known CRS.")
  }
  if (any(!sf::st_is_empty(sf1) & sf::st_geometry_type(sf1) != "POINT")) {
    stop("sf1 must contain POINT geometries.")
  }
  valid2 <- !sf::st_is_empty(sf2)
  if (any(valid2 & !sf::st_geometry_type(sf2) %in%
          c("POINT", "MULTIPOINT", "LINESTRING", "MULTILINESTRING"))) {
    stop("sf2 must contain point or line geometries.")
  }
  n <- nrow(sf1)
  if (inherits(searchdist, "units")) searchdist <- units::set_units(searchdist, "m", mode = "standard")
  if (!is.numeric(searchdist) || !length(searchdist) %in% c(1L, n) ||
      any(!is.finite(searchdist) | searchdist < 0)) stop("Invalid searchdist.")
  if (!is.numeric(ambiguity_m) || length(ambiguity_m) != 1L ||
      !is.finite(ambiguity_m) || ambiguity_m < 0) stop("Invalid ambiguity_m.")
  searchdist <- rep_len(as.numeric(searchdist), n)
  reserved <- c("match", "distance_to_nearest", "original_geometry",
                "candidate_id", "candidate_name", "candidate_similarity",
                "candidate_count", "nearest_candidate_distance_m", "match_reason")
  if (attr(sf1, "sf_column") %in% reserved ||
      length(intersect(setdiff(reserved, c("match", "distance_to_nearest")), names(sf1)))) {
    stop("sf1 contains a reserved output column.")
  }

  short <- c(n = "north", s = "south", e = "east", w = "west",
             ne = "northeast", nw = "northwest", se = "southeast", sw = "southwest",
             upr = "upper", lwr = "lower", lt = "little", cr = "creek",
             ck = "creek", r = "river", riv = "river", brk = "brook",
             fk = "fork", br = "branch")
  normalize <- function(x) {
    x <- as.character(x)
    vapply(x, function(z) {
      if (is.na(z)) return("")
      z <- tolower(trimws(z))
      # Periods within initials and hyphenated compass directions are formatting.
      z <- gsub("[.]", "", z)
      z <- gsub("[^[:alnum:]]+", " ", z)
      z <- gsub("\\b(north|south) (east|west)\\b", "\\1\\2", z, perl = TRUE)
      a <- strsplit(trimws(z), " +")[[1L]]
      k <- match(a, names(short))
      a[!is.na(k)] <- unname(short[k[!is.na(k)]])
      paste(a, collapse = " ")
    }, character(1), USE.NAMES = FALSE)
  }
  guards <- c("north", "south", "east", "west", "northeast", "northwest",
              "southeast", "southwest", "upper", "lower", "little", "big",
              "main", "middle", "left", "right", "eastward", "westward",
              "fork", "branch", "creek", "river", "brook", "stream", "run",
              "ditch", "canal", "slough", "tributary", "lake", "pond", "reservoir")
  guard <- function(x) {
    w <- strsplit(x, " ", fixed = TRUE)[[1L]]
    paste(w[w %in% guards], collapse = " ")
  }
  name1 <- normalize(sf1[[column_name]])
  name2 <- normalize(sf2[[column_name]])
  guards2 <- vapply(name2, guard, character(1))
  if (!is.null(candidate_id)) {
    if (length(candidate_id) != 1L || is.na(candidate_id) || !candidate_id %in% names(sf2)) {
      stop("candidate_id must identify a column in sf2.")
    }
    key <- as.character(sf2[[candidate_id]])
    if (anyNA(key) || any(!nzchar(trimws(key))) || anyDuplicated(key)) {
      stop("candidate_id values must be nonempty and unique.")
    }
  } else {
    # Stable across reordered input even without a source ID. Exact duplicate
    # name/location rows get the same key and remain ambiguous.
    key <- paste(name2, sf::st_as_text(sf::st_geometry(sf2)), sep = " | ")
  }

  # Work in the reference CRS so corrected points lie on that input geometry.
  # Geographic matching uses spherical distances, and restores caller settings.
  g1_original <- sf::st_geometry(sf1)
  g1 <- sf::st_transform(sf::st_zm(g1_original), sf::st_crs(sf2))
  g2 <- sf::st_zm(sf::st_geometry(sf2))
  out <- g1_original
  if (isTRUE(sf::st_is_longlat(g2)) && !sf::sf_use_s2()) {
    on.exit(suppressMessages(sf::sf_use_s2(FALSE)), add = TRUE)
    suppressMessages(sf::sf_use_s2(TRUE))
  }
  status <- rep("FALSE", n)
  reason <- rep("no_candidate", n)
  best_dist <- nearest_dist <- similarity <- rep(NA_real_, n)
  best_key <- best_name <- rep(NA_character_, n)
  nnear <- integer(n)

  q <- which(nzchar(name1) & !sf::st_is_empty(g1))
  pool <- which(valid2)
  reason[!nzchar(name1)] <- "missing_name"
  reason[sf::st_is_empty(g1)] <- "empty_geometry"
  for (radius in unique(searchdist[q])) {
    rows <- q[searchdist[q] == radius]
    if (!length(pool)) break
    hits <- sf::st_is_within_distance(
      g1[rows], g2[pool], dist = units::set_units(radius, "m", mode = "standard")
    )
    for (k in seq_along(rows)) {
      i <- rows[k]
      ids <- pool[hits[[k]]]
      if (!length(ids)) next
      dist <- as.numeric(units::set_units(
        sf::st_distance(g1[i], g2[ids]), "m", mode = "standard"
      ))
      in_radius <- is.finite(dist) & dist <= radius
      ids <- ids[in_radius]; dist <- dist[in_radius]
      nnear[i] <- length(ids)
      if (!length(ids)) next
      nearest_dist[i] <- min(dist)
      sim <- 1 - as.numeric(utils::adist(name1[i], name2[ids])) /
        pmax(nchar(name1[i]), nchar(name2[ids]))
      compatible <- nzchar(name2[ids]) & guards2[ids] == guard(name1[i])
      exact <- compatible & name1[i] == name2[ids]
      leads <- compatible & sim >= 0.7
      # Rank all candidates; select exact over fuzzy, then by similarity,
      # distance and stable identifier. Conflicts cannot become fuzzy leads.
      ranked <- order(-as.integer(exact), -as.integer(leads), -sim, dist,
                      key[ids], as.character(sf2[[column_name]][ids]), method = "radix")
      j <- ranked[1L]
      best_key[i] <- key[ids[j]]
      best_name[i] <- as.character(sf2[[column_name]][ids[j]])
      best_dist[i] <- dist[j]
      similarity[i] <- sim[j]
      reason[i] <- if (!compatible[j] && nzchar(name2[ids[j]])) {
        "modifier_or_feature_conflict"
      } else {
        "no_name_match"
      }
      if (!leads[j]) next
      status[i] <- "MAYBE"
      reason[i] <- "fuzzy_lead_only"
      if (!exact[j]) next
      if (sum(exact & abs(dist - dist[j]) <= ambiguity_m) > 1L) {
        reason[i] <- "ambiguous_exact"
        next
      }
      # st_nearest_points(S2) can emit an empty line for coincident points.
      # Keep the original point if it is already on the feature.
      if (dist[j] != 0) {
        link <- sf::st_nearest_points(g1[i], g2[ids[j]], pairwise = TRUE)
        ep <- sf::st_cast(link, "POINT")
        if (length(ep) != 2L || sf::st_is_empty(ep[2L])) {
          reason[i] <- "snap_geometry_unavailable"
          next
        }
        out[i] <- sf::st_transform(ep[2L], sf::st_crs(g1_original))
      }
      status[i] <- "TRUE"
      reason[i] <- "exact_name"
    }
  }
  result <- sf1
  sf::st_geometry(result) <- out
  result$match <- status
  result$distance_to_nearest <- units::set_units(best_dist, "m", mode = "standard")
  result$original_geometry <- g1_original
  result$candidate_id <- best_key
  result$candidate_name <- best_name
  result$candidate_similarity <- similarity
  result$candidate_count <- nnear
  result$nearest_candidate_distance_m <- nearest_dist
  result$match_reason <- reason
  result
}
