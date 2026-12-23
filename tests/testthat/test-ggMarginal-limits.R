extract_points_npc <- function(grob) {
  xs <- numeric(0)
  ys <- numeric(0)
  walk <- function(g) {
    if (inherits(g, "points")) {
      xs <<- c(xs, as.numeric(g$x))
      ys <<- c(ys, as.numeric(g$y))
    }
    if (!is.null(g$grobs)) {
      lapply(g$grobs, walk)
    }
    if (!is.null(g$children)) {
      lapply(g$children, walk)
    }
  }
  walk(grob)
  list(x = xs, y = ys)
}

extract_vertices_npc <- function(grob) {
  xs <- numeric(0)
  ys <- numeric(0)
  walk <- function(g) {
    if (inherits(g, "rect")) {
      x <- as.numeric(g$x)
      y <- as.numeric(g$y)
      w <- as.numeric(g$width)
      h <- as.numeric(g$height)
      xs <<- c(xs, x, x + w)
      ys <<- c(ys, y - h, y)
    } else if (!inherits(g, "gTree")) {
      if (!is.null(g$x) && inherits(g$x, "unit")) {
        xs <<- c(xs, as.numeric(g$x))
      }
      if (!is.null(g$y) && inherits(g$y, "unit")) {
        ys <<- c(ys, as.numeric(g$y))
      }
      if (!is.null(g$x0) && inherits(g$x0, "unit")) {
        xs <<- c(xs, as.numeric(g$x0), as.numeric(g$x1))
      }
      if (!is.null(g$y0) && inherits(g$y0, "unit")) {
        ys <<- c(ys, as.numeric(g$y0), as.numeric(g$y1))
      }
    }
    if (!is.null(g$grobs)) {
      lapply(g$grobs, walk)
    }
    if (!is.null(g$children)) {
      lapply(g$children, walk)
    }
  }
  walk(grob)
  list(x = xs, y = ys)
}

get_panel_grob <- function(gg_extra_plot, name) {
  idx <- which(gg_extra_plot$layout$name == name)
  gg_extra_plot$grobs[[idx]]
}

test_that("ggMarginal reflects coord_cartesian limits on x and y margins", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, drat)) +
    ggplot2::geom_point() +
    ggplot2::coord_cartesian(xlim = c(4, 5.5), ylim = c(3, 4))

  res_box <- ggMarginal(p, type = "boxplot")
  main_pts <- extract_points_npc(get_panel_grob(res_box, "panel"))
  top_grob <- get_panel_grob(res_box, "topMargPlot")
  top_pts <- extract_points_npc(top_grob)
  top_verts <- extract_vertices_npc(top_grob)

  # Boxplot outliers (wt > 4.07) must align horizontally with the same points in the main panel
  expect_length(top_pts$x, 3)
  expect_equal(sort(top_pts$x), sort(main_pts$x, decreasing = TRUE)[3:1])

  # Boxplot computed on full data extends left of the zoomed panel (not squished at x = 4)
  expect_lt(min(top_verts$x), 0)

  # Right margin reflects coord_cartesian(ylim = ...)
  df_y <- data.frame(x = c(1:10, 5), y = c(1:10, 30))
  p_y <- ggplot2::ggplot(df_y, ggplot2::aes(x, y)) +
    ggplot2::geom_point() +
    ggplot2::coord_cartesian(ylim = c(5, 35))
  res_y <- ggMarginal(p_y, type = "boxplot")
  main_y_pts <- extract_points_npc(get_panel_grob(res_y, "panel"))
  right_y_pts <- extract_points_npc(get_panel_grob(res_y, "rightMargPlot"))
  expect_length(right_y_pts$y, 1)
  expect_equal(right_y_pts$y, max(main_y_pts$y))
})

test_that("ggMarginal matches panel ranges across all five marginal types", {
  p_exact <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, drat)) +
    ggplot2::geom_point() +
    ggplot2::coord_cartesian(
      xlim = range(mtcars$wt),
      ylim = range(mtcars$drat),
      expand = FALSE
    )

  for (tp in c("density", "histogram", "boxplot", "violin", "densigram")) {
    res <- suppressMessages(ggMarginal(p_exact, type = tp))
    top_verts <- extract_vertices_npc(get_panel_grob(res, "topMargPlot"))
    right_verts <- extract_vertices_npc(get_panel_grob(res, "rightMargPlot"))
    expect_equal(range(top_verts$x), c(0, 1))
    expect_equal(range(right_verts$y), c(0, 1))
  }
})

test_that("ggMarginal preserves full-data boxplot stats and limits with zoom-out coord_cartesian and geom_line", {
  line_df <- data.frame(wt = 0:10, drat = 0:10)
  p_zoom_out <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, drat)) +
    ggplot2::geom_point() +
    ggplot2::geom_line(data = line_df) +
    ggplot2::coord_cartesian(xlim = c(1, 6))

  res <- ggMarginal(p_zoom_out, type = "boxplot")
  main_pts <- extract_points_npc(get_panel_grob(res, "panel"))
  top_grob <- get_panel_grob(res, "topMargPlot")
  top_pts <- extract_points_npc(top_grob)
  top_verts <- extract_vertices_npc(top_grob)

  expect_length(top_pts$x, 3)
  expect_equal(sort(top_pts$x), sort(main_pts$x, decreasing = TRUE)[3:1])

  ref_box <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, 1)) +
    ggplot2::geom_boxplot() +
    ggplot2::theme_void() +
    ggplot2::coord_cartesian(xlim = c(1, 6))
  ref_grob <- ggplot2::ggplotGrob(ref_box)
  ref_panel <- ref_grob$grobs[[which(ref_grob$layout$name == "panel")]]
  ref_verts <- extract_vertices_npc(ref_panel)
  expect_equal(sort(unique(round(top_verts$x, 6))), sort(unique(round(ref_verts$x, 6))))
})

test_that("ggMarginal reflects scale expand = c(0, 0), coord_flip limits, and reversed coordinates", {
  p_scale_noexp <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, drat)) +
    ggplot2::geom_point() +
    ggplot2::scale_x_continuous(limits = range(mtcars$wt), expand = c(0, 0))
  res_scale_noexp <- ggMarginal(p_scale_noexp, type = "boxplot")
  main_pts <- extract_points_npc(get_panel_grob(res_scale_noexp, "panel"))
  top_pts <- extract_points_npc(get_panel_grob(res_scale_noexp, "topMargPlot"))
  expect_equal(range(main_pts$x), c(0, 1))
  expect_equal(max(top_pts$x), 1)

  p_flip <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, drat)) +
    ggplot2::geom_point() +
    ggplot2::coord_flip(xlim = c(4, 5.5), ylim = c(3, 4))
  res_flip <- ggMarginal(p_flip, type = "boxplot")
  flip_main_pts <- extract_points_npc(get_panel_grob(res_flip, "panel"))
  flip_right_pts <- extract_points_npc(get_panel_grob(res_flip, "rightMargPlot"))
  expect_length(flip_right_pts$y, 3)
  expect_equal(sort(flip_right_pts$y), sort(flip_main_pts$y, decreasing = TRUE)[3:1])

  p_rev <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, drat)) +
    ggplot2::geom_point() +
    ggplot2::scale_x_reverse() +
    ggplot2::coord_cartesian(xlim = c(5.5, 4))
  res_rev <- ggMarginal(p_rev, type = "boxplot")
  rev_main_pts <- extract_points_npc(get_panel_grob(res_rev, "panel"))
  rev_top_pts <- extract_points_npc(get_panel_grob(res_rev, "topMargPlot"))
  expect_length(rev_top_pts$x, 3)
  expect_equal(sort(rev_top_pts$x), sort(rev_main_pts$x)[1:3])

  if ("reverse" %in% names(formals(ggplot2::coord_cartesian))) {
    df_xy <- rbind(
      mtcars[, c("wt", "drat")],
      data.frame(wt = 3, drat = 6)
    )
    p_rev_xy <- ggplot2::ggplot(df_xy, ggplot2::aes(wt, drat)) +
      ggplot2::geom_point() +
      ggplot2::coord_cartesian(xlim = c(4, 5.5), ylim = c(3, 6.2), reverse = "xy")
    res_rev_xy <- ggMarginal(p_rev_xy, type = "boxplot")
    main_xy_pts <- extract_points_npc(get_panel_grob(res_rev_xy, "panel"))
    top_xy_pts <- extract_points_npc(get_panel_grob(res_rev_xy, "topMargPlot"))
    right_xy_pts <- extract_points_npc(get_panel_grob(res_rev_xy, "rightMargPlot"))
    expect_length(top_xy_pts$x, 3)
    expect_equal(sort(top_xy_pts$x), sort(main_xy_pts$x)[1:3])
    expect_equal(min(right_xy_pts$y), min(main_xy_pts$y))
  }
})

test_that("ggMarginal preserves non-Cartesian coordinate behavior such as coord_transform", {
  coord_tf <- if (exists("coord_transform", asNamespace("ggplot2"))) {
    ggplot2::coord_transform
  } else {
    ggplot2::coord_trans
  }

  for (xlim_arg in list(NULL, c(2, 5))) {
    p_tf <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, drat)) +
      ggplot2::geom_point() +
      coord_tf(x = "log10", xlim = xlim_arg)

    for (tp in c("density", "histogram", "boxplot", "violin", "densigram")) {
      res_tf <- suppressMessages(ggMarginal(p_tf, type = tp))
      top_verts <- extract_vertices_npc(get_panel_grob(res_tf, "topMargPlot"))
      expect_gt(length(top_verts$x), 0)
      expect_true(all(top_verts$x >= -1e-6 & top_verts$x <= 1 + 1e-6))
    }
  }
})
