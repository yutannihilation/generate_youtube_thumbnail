library(ggplot2)

# Settings ----------------------------------------------------------------

pkg_name <- "Quarto 2"
pkg_ver <- "(q2)"
start_time <- "2026/12/22 22:00~"

font_family <- "Noto Sans JP"
layout <- "auto" # "auto", "stacked", or "horizontal"

shadow_colour <- colorspace::darken(alpha("#4211dd", 0.2), 0.4)

set.seed(100)

tilt_dir <- sample(c(-1, 1), 1L)
theta1 <- tilt_dir * runif(1L, 3, 10) * pi / 180
theta2 <- theta1 * runif(1L, 0.45, 0.85)
message(sprintf(
  "Angles: theta1 = %+.1f deg, theta2 = %+.1f deg",
  theta1 * 180 / pi,
  theta2 * 180 / pi
))

# Color scale helper ------------------------------------------------------

random_color_scale <- function() {
  l1 <- runif(1L, 24, 38)
  l2 <- runif(1L, 72, 82)

  # Sample uniformly across all 360 degrees so every color family appears equally
  h_a <- runif(1L, 0, 360)
  dh <- sample(c(-1, 1), 1L) * runif(1L, 65, 145)
  h_b <- h_a + dh

  # Put the hue with stronger bright-end chroma at l2, and deeper chroma at l1
  ratio_a <- colorspace::max_chroma(h_a, l2) / colorspace::max_chroma(h_a, l1)
  ratio_b <- colorspace::max_chroma(h_b, l2) / colorspace::max_chroma(h_b, l1)
  if (ratio_b >= ratio_a) {
    h1 <- h_a
    h2 <- h_b
  } else {
    h1 <- h_b
    h2 <- h_a
  }

  mc1 <- colorspace::max_chroma(h1, l1)
  mc2 <- colorspace::max_chroma(h2, l2)
  mc_mid <- colorspace::max_chroma((h1 + h2) / 2, (l1 + l2) / 2)

  c1 <- runif(1L, 0.80, 1.00) * min(mc1, 105)
  c2 <- runif(1L, 0.75, 1.00) * min(mc2, 95)
  cmax <- runif(1L, 0.85, 1.00) * min(max(mc_mid, mc1, mc2), 130)
  p1 <- runif(1L, 0.80, 1.25)
  p2 <- runif(1L, 0.85, 1.25)
  rev <- sample(c(TRUE, FALSE), 1L)

  message(sprintf(
    "Color scale: HCL(h = %d -> %d, l = %d -> %d, rev = %s)",
    round(h1 %% 360),
    round(h2 %% 360),
    round(l1),
    round(l2),
    rev
  ))

  colorspace::scale_fill_continuous_sequential(
    h1 = h1,
    h2 = h2,
    c1 = c1,
    c2 = c2,
    cmax = cmax,
    l1 = l1,
    l2 = l2,
    p1 = p1,
    p2 = p2,
    rev = rev,
    guide = "none"
  )
}

scale <- random_color_scale()

# Auto-layout helpers -----------------------------------------------------

rotate_df <- function(df, theta) {
  if (nrow(df) == 0L) {
    return(df)
  }
  x0 <- df$x
  y0 <- df$y
  df$x <- x0 * cos(theta) - y0 * sin(theta)
  df$y <- x0 * sin(theta) + y0 * cos(theta)
  df
}

transform_df <- function(df, scale, tx, ty) {
  if (nrow(df) == 0L) {
    return(df)
  }
  df$x <- df$x * scale + tx
  df$y <- df$y * scale + ty
  df
}

# Lower (ymin) and upper (ymax) envelopes of triangulated polygons on x_grid
compute_envelope <- function(df, x_grid) {
  n_grid <- length(x_grid)
  ymin <- rep(Inf, n_grid)
  ymax <- rep(-Inf, n_grid)
  if (nrow(df) < 3L) {
    return(list(ymin = ymin, ymax = ymax))
  }

  n_tri <- nrow(df) %/% 3L
  i1 <- seq.int(1L, by = 3L, length.out = n_tri)
  i2 <- i1 + 1L
  i3 <- i1 + 2L

  x1 <- c(df$x[i1], df$x[i2], df$x[i3])
  y1 <- c(df$y[i1], df$y[i2], df$y[i3])
  x2 <- c(df$x[i2], df$x[i3], df$x[i1])
  y2 <- c(df$y[i2], df$y[i3], df$y[i1])

  x0 <- x_grid[1]
  dx <- x_grid[2] - x_grid[1]

  # Include vertices directly so narrow/vertical edges are never missed
  v_idx <- pmin(n_grid, pmax(1L, as.integer(round((df$x - x0) / dx)) + 1L))
  for (k in seq_along(v_idx)) {
    j <- v_idx[k]
    yk <- df$y[k]
    if (yk < ymin[j]) {
      ymin[j] <- yk
    }
    if (yk > ymax[j]) ymax[j] <- yk
  }

  lo <- pmin(x1, x2)
  hi <- pmax(x1, x2)
  j_lo <- pmax(1L, as.integer(ceiling((lo - x0) / dx)) + 1L)
  j_hi <- pmin(n_grid, as.integer(floor((hi - x0) / dx)) + 1L)

  for (e in which(j_lo <= j_hi)) {
    js <- j_lo[e]:j_hi[e]
    dx_e <- x2[e] - x1[e]
    if (abs(dx_e) < 1e-12) {
      ymin[js] <- pmin(ymin[js], min(y1[e], y2[e]))
      ymax[js] <- pmax(ymax[js], max(y1[e], y2[e]))
    } else {
      ys <- y1[e] + (y2[e] - y1[e]) * ((x_grid[js] - x1[e]) / dx_e)
      ymin[js] <- pmin(ymin[js], ys)
      ymax[js] <- pmax(ymax[js], ys)
    }
  }

  list(ymin = ymin, ymax = ymax)
}

sliding_min <- function(v, radius) {
  n <- length(v)
  out <- v
  if (radius <= 0L) {
    return(out)
  }
  for (offset in seq_len(radius)) {
    out[(offset + 1L):n] <- pmin(out[(offset + 1L):n], v[1L:(n - offset)])
    out[1L:(n - offset)] <- pmin(out[1L:(n - offset)], v[(offset + 1L):n])
  }
  out
}

layout_score <- function(s_pkg, s_ver) {
  ratio_pen <- if (s_ver / s_pkg < 0.30) (s_ver / (0.30 * s_pkg))^2 else 1.0
  (s_pkg^1.15) * (s_ver^0.85) * ratio_pen
}

layout_single <- function(pkg_rot, box) {
  rx <- range(pkg_rot$x)
  ry <- range(pkg_rot$y)
  s <- min((box$xmax - box$xmin) / diff(rx), (box$ymax - box$ymin) / diff(ry))
  tx <- (box$xmin + box$xmax) / 2 - s * mean(rx)
  ty <- (box$ymin + box$ymax) / 2 - s * mean(ry)

  list(
    mode = "single",
    pkg = transform_df(pkg_rot, s, tx, ty),
    ver = pkg_rot[0, , drop = FALSE],
    s_pkg = s,
    s_ver = 0
  )
}

layout_horizontal <- function(
  pkg_rot,
  ver_rot,
  box,
  gap_x = 0.11,
  ver_ratio = 0.68
) {
  prx <- range(pkg_rot$x)
  pry <- range(pkg_rot$y)
  prw <- diff(prx)
  prh <- diff(pry)

  vrx <- range(ver_rot$x)
  vry <- range(ver_rot$y)
  vrw <- diff(vrx)
  vrh <- diff(vry)

  box_w <- box$xmax - box$xmin
  box_h <- box$ymax - box$ymin

  r <- min(ver_ratio, 0.85 * prh / vrh)
  s_pkg <- min(
    (box_w - gap_x) / (prw + r * vrw),
    0.92 * box_h / prh,
    0.85 * box_h / (r * vrh)
  )
  s_ver <- r * s_pkg

  total_w <- s_pkg * prw + gap_x + s_ver * vrw
  start_x <- (box$xmin + box$xmax - total_w) / 2
  mid_y <- (box$ymin + box$ymax) / 2

  pkg_tx <- start_x - s_pkg * prx[1]
  pkg_ty <- mid_y - s_pkg * mean(pry)

  ver_tx <- start_x + s_pkg * prw + gap_x - s_ver * vrx[1]
  ver_ty <- mid_y - s_ver * mean(vry)

  list(
    mode = "horizontal",
    pkg = transform_df(pkg_rot, s_pkg, pkg_tx, pkg_ty),
    ver = transform_df(ver_rot, s_ver, ver_tx, ver_ty),
    s_pkg = s_pkg,
    s_ver = s_ver,
    score = layout_score(s_pkg, s_ver)
  )
}

layout_stacked <- function(
  pkg_rot,
  ver_rot,
  box,
  gap_y = 0.09,
  pad_x = 0.06,
  shadow_pkg = c(0.05, -0.03),
  n_grid = 240L
) {
  prx <- range(pkg_rot$x)
  pry <- range(pkg_rot$y)
  prw <- diff(prx)
  prh <- diff(pry)

  vrx <- range(ver_rot$x)
  vry <- range(ver_rot$y)
  vrw <- diff(vrx)
  vrh <- diff(vry)

  box_w <- box$xmax - box$xmin
  box_h <- box$ymax - box$ymin

  x_grid <- seq(box$xmin - 0.1, box$xmax + 0.1, length.out = n_grid)
  dx <- x_grid[2] - x_grid[1]
  pad_k <- as.integer(ceiling(pad_x / dx))

  s_pkg_max <- min(box_w / prw, 0.88 * box_h / prh)
  s_candidates <- seq(0.25 * s_pkg_max, s_pkg_max, length.out = 35L)

  best <- NULL
  best_score <- -Inf

  for (s_pkg in s_candidates) {
    pkg_w <- s_pkg * prw
    pkg_h <- s_pkg * prh

    # Shift narrower pkg slightly left so diagonal (pkg upper-left, ver lower-right) has room
    pkg_xmin <- box$xmin + 0.18 * (box_w - pkg_w)
    pkg_xmax <- pkg_xmin + pkg_w
    pkg_tx <- pkg_xmin - s_pkg * prx[1]
    pkg_ty <- box$ymax - s_pkg * pry[2]

    d_pkg_cand <- transform_df(pkg_rot, s_pkg, pkg_tx, pkg_ty)
    d_pkg_shdw <- d_pkg_cand
    d_pkg_shdw$x <- d_pkg_shdw$x + shadow_pkg[1]
    d_pkg_shdw$y <- d_pkg_shdw$y + shadow_pkg[2]

    env_pkg <- compute_envelope(d_pkg_cand, x_grid)
    env_shdw <- compute_envelope(d_pkg_shdw, x_grid)
    pkg_bottom <- sliding_min(pmin(env_pkg$ymin, env_shdw$ymin), pad_k)

    s_ver_upper <- min(
      0.85 * s_pkg,
      0.75,
      (box_w - 0.10) / vrw,
      0.52 * box_h / vrh
    )
    if (s_ver_upper <= 0.05) {
      next
    }

    check_ver <- function(s_ver) {
      ver_w <- s_ver * vrw
      target_xmax <- min(
        box$xmax - 0.04,
        max(pkg_xmax - 0.02, box$xmin + 0.88 * box_w)
      )
      ver_xmin <- target_xmax - ver_w
      if (ver_xmin < box$xmin + 0.04) {
        ver_xmin <- (box$xmin + box$xmax - ver_w) / 2
      }
      ver_tx <- ver_xmin - s_ver * vrx[1]

      d_ver_x <- ver_rot
      d_ver_x$x <- d_ver_x$x * s_ver + ver_tx
      d_ver_x$y <- d_ver_x$y * s_ver
      env_ver <- compute_envelope(d_ver_x, x_grid)

      overlap <- is.finite(env_ver$ymax) & is.finite(pkg_bottom)
      if (any(overlap)) {
        ty_max <- min(pkg_bottom[overlap] - gap_y - env_ver$ymax[overlap])
      } else {
        ty_max <- box$ymax - s_ver * vry[2]
      }
      pkg_mid_y <- box$ymax - 0.5 * pkg_h
      ty_max <- min(ty_max, pkg_mid_y - s_ver * mean(vry))
      ty_min <- box$ymin - s_ver * vry[1]

      list(
        ok = ty_min <= ty_max,
        ver_tx = ver_tx,
        ty_min = ty_min,
        ty_max = ty_max
      )
    }

    res_hi <- check_ver(s_ver_upper)
    if (res_hi$ok) {
      s_ver <- s_ver_upper
      res <- res_hi
    } else {
      lo <- 0.05
      hi <- s_ver_upper
      res <- check_ver(lo)
      if (!res$ok) {
        next
      }
      for (iter in seq_len(14L)) {
        mid <- (lo + hi) / 2
        rmid <- check_ver(mid)
        if (rmid$ok) {
          lo <- mid
          res <- rmid
        } else {
          hi <- mid
        }
      }
      s_ver <- lo
    }

    score <- layout_score(s_pkg, s_ver)
    if (score > best_score) {
      best_score <- score
      ver_ty <- res$ty_min + 0.70 * (res$ty_max - res$ty_min)
      d_ver_cand <- transform_df(ver_rot, s_ver, res$ver_tx, ver_ty)

      all_x <- c(d_pkg_cand$x, d_ver_cand$x)
      all_y <- c(d_pkg_cand$y, d_ver_cand$y)
      shift_x <- (box$xmin + box$xmax) / 2 - mean(range(all_x))
      shift_y <- (box$ymin + box$ymax) / 2 - mean(range(all_y))

      d_pkg_final <- d_pkg_cand
      d_pkg_final$x <- d_pkg_final$x + shift_x
      d_pkg_final$y <- d_pkg_final$y + shift_y

      d_ver_final <- d_ver_cand
      d_ver_final$x <- d_ver_final$x + shift_x
      d_ver_final$y <- d_ver_final$y + shift_y

      best <- list(
        mode = "stacked",
        pkg = d_pkg_final,
        ver = d_ver_final,
        s_pkg = s_pkg,
        s_ver = s_ver,
        score = score
      )
    }
  }

  best
}

auto_layout <- function(
  pkg_name,
  pkg_ver,
  font_family,
  theta1,
  theta2,
  layout = c("auto", "stacked", "horizontal"),
  box = list(xmin = -0.02, xmax = 2.98, ymin = -0.31, ymax = 0.94),
  tolerance = 0.01
) {
  layout <- match.arg(layout)

  d_pkg_raw <- string2path::string2fill(
    pkg_name,
    font_family,
    font_weight = "black",
    tolerance = tolerance
  )
  if (nrow(d_pkg_raw) == 0L) {
    stop("`pkg_name` produced no glyph polygons.")
  }

  has_ver <- !is.null(pkg_ver) && !is.na(pkg_ver) && nzchar(trimws(pkg_ver))
  d_ver_raw <- if (has_ver) {
    string2path::string2fill(
      pkg_ver,
      font_family,
      font_weight = "black",
      tolerance = tolerance
    )
  } else {
    d_pkg_raw[0, , drop = FALSE]
  }

  pkg_rot <- rotate_df(d_pkg_raw, theta1)
  ver_rot <- rotate_df(d_ver_raw, theta2)

  if (nrow(ver_rot) == 0L) {
    return(layout_single(pkg_rot, box))
  }

  if (layout == "stacked") {
    return(layout_stacked(pkg_rot, ver_rot, box))
  }
  if (layout == "horizontal") {
    return(layout_horizontal(pkg_rot, ver_rot, box))
  }

  st <- layout_stacked(pkg_rot, ver_rot, box)
  hz <- layout_horizontal(pkg_rot, ver_rot, box)

  if (
    is.null(st) || (hz$s_pkg >= 0.85 * st$s_pkg && hz$score > 1.10 * st$score)
  ) {
    hz
  } else {
    st
  }
}

add_fill <- function(df, offset = 0) {
  if (nrow(df) == 0L) {
    df$fill <- numeric(0)
    return(df)
  }
  df |>
    dplyr::mutate(
      fill = abs(
        offset +
          (60 * pmax(x + 1, 0))^1.2 +
          30 * y +
          sqrt(triangle_id) +
          50 * rnorm(dplyr::n())
      )^1.5
    ) |>
    dplyr::group_by(triangle_id) |>
    dplyr::mutate(
      fill = max(fill)
    ) |>
    dplyr::ungroup()
}

# Build plot --------------------------------------------------------------

laid_out <- auto_layout(
  pkg_name,
  pkg_ver,
  font_family = font_family,
  theta1 = theta1,
  theta2 = theta2,
  layout = layout
)

d_pkg <- add_fill(laid_out$pkg, offset = 0)
d_ver <- add_fill(laid_out$ver, offset = 70)

n <- 400
d <- data.frame(
  x = rnorm(n, 1.7, 1.0),
  y = rnorm(n, 0.1, 1.0),
  text = sample(
    c(
      "<-",
      "plot()",
      "runif()",
      "if (",
      "} else {",
      "df",
      "stop()",
      "is.na()",
      "is.null()",
      "<-",
      "=",
      "^",
      "@",
      "$",
      "[[",
      "]]",
      "==",
      "!=",
      "<-",
      "=",
      "^",
      "@",
      "$",
      "[[",
      "]]",
      "==",
      "!=",
      "<-",
      "=",
      "^",
      "@",
      "$",
      "[[",
      "]]",
      "==",
      "!=",
      "data.frame()",
      "+",
      "*",
      "%*%",
      "\\(x)",
      "q()",
      "*",
      "&&",
      "||",
      "[",
      "]",
      "|>",
      "*",
      "&&",
      "||",
      "[",
      "]",
      "|>",
      "*",
      "&&",
      "||",
      "[",
      "]",
      "|>",
      "%||%",
      "TRUE",
      "FALSE",
      "na.rm",
      "%in%",
      "mean()",
      "sd()",
      "?",
      "1:10",
      "tidyverse"
    ),
    size = n,
    replace = TRUE
  ),
  angle = runif(n, -20, 60)
)

p <- ggplot(mapping = aes(x, y, group = triangle_id)) +
  geom_text(
    data = d,
    aes(label = text, angle = angle, group = NULL),
    size = 6 * 4,
    colour = alpha("white", 0.4),
    family = "Iosevka"
  ) +
  geom_polygon(
    data = d_pkg,
    aes(x + 0.05, y - 0.03),
    fill = shadow_colour,
    colour = "transparent"
  ) +
  geom_polygon(
    data = d_ver,
    aes(x + 0.045, y - 0.02),
    fill = shadow_colour,
    colour = "transparent"
  ) +
  geom_polygon(data = d_pkg, aes(fill = fill), colour = "transparent") +
  geom_polygon(data = d_ver, aes(fill = fill), colour = "transparent") +
  geom_path(data = d_pkg, colour = alpha("white", 0.3), linewidth = 0.75) +
  geom_path(data = d_ver, colour = alpha("white", 0.3), linewidth = 0.75) +
  geom_point(data = d_pkg, colour = alpha("white", 0.3), size = 2.4) +
  geom_point(data = d_ver, colour = alpha("white", 0.3), size = 2.4) +
  scale +
  theme_void() +
  theme(plot.background = element_rect(fill = "#DDDDDD"))

save_thumbnail <- function(plot, label, family, filename) {
  out <- plot +
    annotate(
      "text",
      x = 0.05,
      y = -0.55,
      label = label,
      hjust = 0,
      family = family,
      fontface = "bold",
      size = 6.7 * 4,
      colour = alpha("black", 0.67)
    ) +
    coord_equal(
      xlim = c(0, 3),
      ylim = c(-1.3, 1.7) * 9 / 16
    )

  ggsave(filename, out, width = 1280, height = 720, units = "px", scale = 4)
}

save_thumbnail(p, start_time, "Iosevka", "icon.png")
save_thumbnail(p, "もうすぐはじまるよ～", font_family, "waiting.png")
save_thumbnail(p, "ありがとうございました！", font_family, "goodbye.png")
