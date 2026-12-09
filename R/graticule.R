# Graticule lines of the Spilhaus map (internal) ------------------------------
#
# The Spilhaus square is interrupted along its border: a meridian or parallel
# that reaches the border continues at another place of the border. Lines
# drawn naively (as by sf::st_graticule()) jump straight across the map there.
#
# spilhaus_graticule_lines() builds every meridian and parallel from many
# points, finds the segments that cross an interruption and locates the
# crossing by bisection (halving the segment in degrees until it is shorter
# than a millimetre on the ground). The line is cut there, and both new ends
# are moved exactly onto the border of the square. So every piece of a line
# ends on the border, where its continuation in spilhaus_frame()'s band
# starts.
#
# lon, lat: degrees of the meridians and parallels
# datum:    CRS of the degrees (longitude/latitude)
# n:        points per line
# crs:      the Spilhaus CRS
#
# Returns an sf data frame (no CRS) in metres of ESRI:54099 with the columns
# type ("E" meridian, "N" parallel), degree and one LINESTRING per piece.
spilhaus_graticule_lines <- function(lon, lat, datum = sf::st_crs(4326),
                                     n = 100, crs = spilhaus_crs_code,
                                     tolerance = 1000, rounds = 40,
                                     min_gap = 20000) {
  crs <- sf::st_crs(crs)$wkt
  datum <- sf::st_crs(datum)$wkt
  h <- spilhaus_half_side
  n <- max(4L, as.integer(n))

  # meridians: -180 and 180 are the same line; parallels: not the poles
  lon <- unique(((lon + 180) %% 360) - 180)
  lat <- unique(lat[abs(lat) < 90])
  lines <- data.frame(
    type = c(rep("E", length(lon)), rep("N", length(lat))),
    degree = c(lon, lat),
    stringsAsFactors = FALSE
  )
  if (nrow(lines) == 0) {
    return(empty_graticule())
  }
  is_merid <- lines$type == "E"
  nl <- nrow(lines)

  # a point of line `k` at parameter `t` (latitude on meridians, longitude
  # on parallels) in metres
  project <- function(k, t) {
    merid <- is_merid[k]
    d <- lines$degree[k]
    lonlat <- cbind(d, t)
    lonlat[!merid, ] <- cbind(((t[!merid] + 180) %% 360) - 180, d[!merid])
    suppressWarnings(sf::sf_project(datum, crs, lonlat, keep = TRUE, warn = FALSE))
  }

  # `n` points along each line. Parallels run from -180 to 180 degrees; their
  # first and last point are the same.
  pt <- list(
    line = rep(seq_len(nl), each = n),
    t = as.vector(vapply(seq_len(nl), function(k) {
      if (is_merid[k]) seq(-90, 90, length.out = n) else seq(-180, 180, length.out = n)
    }, numeric(n)))
  )
  xy <- project(pt$line, pt$t)
  pt$x <- xy[, 1]
  pt$y <- xy[, 2]

  # segments between neighbouring points of a line that start at the
  # points `s`, with the point halfway (in degrees) and its distance from the
  # middle of the straight segment
  segments <- function(pt, s) {
    m <- project(pt$line[s], (pt$t[s] + pt$t[s + 1]) / 2)
    ax <- pt$x[s]; ay <- pt$y[s]; bx <- pt$x[s + 1]; by <- pt$y[s + 1]
    list(
      s = s, m = m,
      bend = sqrt((m[, 1] - (ax + bx) / 2)^2 + (m[, 2] - (ay + by) / 2)^2) > tolerance &
        sqrt((bx - ax)^2 + (by - ay)^2) > 1
    )
  }
  # TRUE: the segment starting at this point has to be checked
  np <- length(pt$t)
  pt$check <- c(pt$line[-np] == pt$line[-1], FALSE)

  # refine: add the halfway point to segments that deviate from the line by
  # more than `tolerance` metres (curves near the corners of the square, and
  # segments across an interruption, which never become straight). Only the
  # two halves of a refined segment are checked again.
  for (r in seq_len(rounds)) {
    sg <- segments(pt, which(pt$check))
    pt$check[sg$s[!sg$bend]] <- FALSE
    if (!any(sg$bend)) break
    i <- sg$s[sg$bend]
    add <- list(line = pt$line[i], t = (pt$t[i] + pt$t[i + 1]) / 2,
                x = sg$m[sg$bend, 1], y = sg$m[sg$bend, 2],
                check = rep(TRUE, length(i)))
    pt <- Map(c, pt, add)
    o <- order(pt$line, pt$t)
    pt <- lapply(pt, function(v) v[o])
  }

  # segments still bent: find the interruption by bisection. Keep the half
  # that is longer in the map: on a smooth line both halves shrink, across
  # an interruption the gap stays.
  sg <- segments(pt, which(pt$check))
  cand <- sg$s[sg$bend]
  breaks <- data.frame(i = integer(0), ax = numeric(0), ay = numeric(0),
                       bx = numeric(0), by = numeric(0))
  if (length(cand) > 0) {
    k <- pt$line[cand]
    ta <- pt$t[cand]
    tb <- pt$t[cand + 1]
    a <- cbind(pt$x[cand], pt$y[cand])
    b <- cbind(pt$x[cand + 1], pt$y[cand + 1])
    for (iter in seq_len(40)) {
      tm <- (ta + tb) / 2
      m <- project(k, tm)
      left <- rowSums((m - a)^2) >= rowSums((b - m)^2)
      tb[left] <- tm[left]
      b[left, ] <- m[left, , drop = FALSE]
      ta[!left] <- tm[!left]
      a[!left, ] <- m[!left, , drop = FALSE]
    }
    is_break <- sqrt(rowSums((b - a)^2)) > min_gap
    a <- snap_to_border(a[is_break, , drop = FALSE], h)
    b <- snap_to_border(b[is_break, , drop = FALSE], h)
    breaks <- data.frame(i = cand[is_break], ax = a[, 1], ay = a[, 2],
                         bx = b[, 1], by = b[, 2])
  }

  # cut the lines at the breaks: point i ends a piece, i + 1 starts the next
  piece_id <- cumsum(c(TRUE, pt$line[-1] != pt$line[-length(pt$t)] |
                               seq_len(length(pt$t) - 1) %in% (breaks$i)))
  pieces <- split(seq_len(length(pt$t)), piece_id)
  coords <- lapply(pieces, function(idx) cbind(pt$x[idx], pt$y[idx]))
  line <- vapply(pieces, function(idx) pt$line[idx[1]], integer(1))
  first <- vapply(pieces, function(idx) idx[1], integer(1))
  last <- vapply(pieces, function(idx) idx[length(idx)], integer(1))
  # the new ends on the border
  for (j in seq_len(nrow(breaks))) {
    e <- which(last == breaks$i[j])
    st <- which(first == breaks$i[j] + 1)
    coords[[e]] <- rbind(coords[[e]], c(breaks$ax[j], breaks$ay[j]))
    coords[[st]] <- rbind(c(breaks$bx[j], breaks$by[j]), coords[[st]])
  }
  # a parallel without cuts is a closed ring; a cut parallel: its last and
  # first piece meet at 180 degrees
  for (k in which(!is_merid)) {
    own <- which(line == k)
    if (length(own) == 1) {
      ring <- coords[[own]]
      ring[nrow(ring), ] <- ring[1, ]
      coords[[own]] <- ring
    } else if (length(own) > 1) {
      lst <- own[length(own)]
      coords[[own[1]]] <- rbind(coords[[lst]][-nrow(coords[[lst]]), , drop = FALSE],
                                coords[[own[1]]])
      coords[[lst]] <- matrix(numeric(0), 0, 2)
    }
  }
  coords <- lapply(coords, thin_line_ends)
  keep <- vapply(coords, nrow, integer(1)) >= 2
  out <- lines[line[keep], , drop = FALSE]
  rownames(out) <- NULL
  sf::st_sf(out, geometry = sf::st_sfc(lapply(coords[keep], sf::st_linestring)))
}

# Points of a line (matrix) without the points that the bisection left
# close to its ends (within `d` metres, invisible on a world map) and
# without points closer than
# 1 m to the previous one: they are noise of the projection near the
# border and would make the line zigzag.
thin_line_ends <- function(p, d = 5000) {
  n <- nrow(p)
  if (n < 3) {
    return(p)
  }
  if (any(p[1, ] != p[n, ])) {
    # not a closed ring
    idx <- seq_len(n)
    d_first <- sqrt((p[, 1] - p[1, 1])^2 + (p[, 2] - p[1, 2])^2)
    d_last <- sqrt((p[, 1] - p[n, 1])^2 + (p[, 2] - p[n, 2])^2)
    keep <- (d_first > d | idx == 1) & (d_last > d | idx == n)
    p <- p[keep, , drop = FALSE]
  }
  n <- nrow(p)
  if (n < 3) {
    return(p)
  }
  step <- sqrt(rowSums(diff(p)^2))
  p[c(TRUE, step[-length(step)] >= 1, TRUE), , drop = FALSE]
}

# Move points close to the border of the square (within `tol` metres) onto
# it. The ends of lines at an interruption lie on the border; the
# projection puts them a few hundred metres inside.
snap_to_border <- function(xy, h = spilhaus_half_side, tol = 50000) {
  if (nrow(xy) == 0) {
    return(xy)
  }
  ax <- abs(xy[, 1])
  ay <- abs(xy[, 2])
  on_x <- ax >= ay & ax > h - tol
  on_y <- ay > ax & ay > h - tol
  xy[on_x, 1] <- sign(xy[on_x, 1]) * h
  xy[on_y, 2] <- sign(xy[on_y, 2]) * h
  xy
}

empty_graticule <- function() {
  sf::st_sf(type = character(0), degree = numeric(0),
            geometry = sf::st_sfc(lapply(list(), sf::st_linestring)))
}

# The graticule clipped to the bbox (xmin, ymin, xmax, ymax, in metres).
clip_graticule <- function(lines, bbox) {
  if (nrow(lines) == 0) {
    return(lines)
  }
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = bbox[1], ymin = bbox[2],
                                     xmax = bbox[3], ymax = bbox[4])))
  geom <- sf::st_geometry(lines)
  hit <- lengths(sf::st_intersects(geom, box)) > 0
  if (!any(hit)) {
    return(lines[0, ])
  }
  lines <- lines[hit, ]
  clipped <- suppressWarnings(sf::st_intersection(sf::st_geometry(lines), box))
  sf::st_geometry(lines) <- clipped
  is_line <- sf::st_geometry_type(lines) %in% c("LINESTRING", "MULTILINESTRING")
  lines <- lines[is_line & !sf::st_is_empty(lines), ]
  if (nrow(lines) == 0) {
    return(lines)
  }
  lines <- suppressWarnings(sf::st_cast(lines, "MULTILINESTRING"))
  sf::st_geometry(lines) <- sf::st_line_merge(sf::st_geometry(lines))
  lines <- suppressWarnings(sf::st_cast(sf::st_cast(lines, "MULTILINESTRING"),
                                        "LINESTRING"))
  rownames(lines) <- NULL
  lines
}

# Start and end point and direction of each line, the columns of
# sf::st_graticule() that ggplot2 uses for axis labels: x_start, y_start,
# x_end, y_end, angle_start, angle_end.
add_line_ends <- function(lines) {
  coords <- lapply(sf::st_geometry(lines), function(g) unclass(g)[, 1:2, drop = FALSE])
  angle <- function(a, b) atan2(b[2] - a[2], b[1] - a[1]) * 180 / pi
  lines$x_start <- vapply(coords, function(p) p[1, 1], numeric(1))
  lines$y_start <- vapply(coords, function(p) p[1, 2], numeric(1))
  lines$x_end <- vapply(coords, function(p) p[nrow(p), 1], numeric(1))
  lines$y_end <- vapply(coords, function(p) p[nrow(p), 2], numeric(1))
  lines$angle_start <- vapply(coords, function(p) angle(p[1, ], p[2, ]), numeric(1))
  lines$angle_end <- vapply(coords, function(p) {
    n <- nrow(p)
    angle(p[n - 1, ], p[n, ])
  }, numeric(1))
  lines
}
