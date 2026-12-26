test_that("geom_gene eden-utr example builds cleanly without overlapping layers or warnings", {
  rd_path <- testthat::test_path("../../man/geom_gene.Rd")
  rd <- if (file.exists(rd_path)) {
    tools::parse_Rd(rd_path)
  } else {
    tools::Rd_db("gggenomes")[["geom_gene.Rd"]]
  }

  ex_code <- utils::capture.output(tools::Rd2ex(rd))
  exprs <- parse(text = ex_code)

  # Find `g0 <- read_gff3(ex("eden-utr.gff"))` and the following plot expression
  g0_idx <- which(vapply(exprs, function(e) {
    grepl('read_gff3\\(ex\\("eden-utr\\.gff"\\)\\)', paste(deparse(e), collapse = " "))
  }, logical(1)))
  expect_length(g0_idx, 1L)

  env <- new.env(parent = asNamespace("gggenomes"))
  eval(exprs[[g0_idx]], envir = env)

  p <- NULL
  expect_no_warning({
    p <- eval(exprs[[g0_idx + 1L]], envir = env)
    built <- ggplot2::ggplot_build(p)
  })

  # Preserve genomic x-axis scalebar
  x_scale <- p$scales$get_scales("x")
  expect_identical(x_scale$guide, "scalebar")

  # Identify layer types
  is_feat <- vapply(p$layers, function(l) inherits(l$geom, "GeomFeat"), logical(1))
  is_gene <- vapply(p$layers, function(l) inherits(l$geom, "GeomGene"), logical(1))
  is_ann_text <- vapply(p$layers, function(l) {
    inherits(l$geom, "GeomText") && !inherits(l$geom, "GeomFeatText")
  }, logical(1))

  expect_true(any(is_feat))
  expect_true(sum(is_gene) >= 3L)
  expect_true(sum(is_ann_text) >= 4L)

  # geom_feat should not pile over geom_gene rows
  feat_layer <- p$layers[[which(is_feat)[1L]]]
  expect_true(inherits(feat_layer$position, "PositionIdentity"))

  # Each track layer (geom_feat + geom_gene) should occupy a distinct y level
  track_ys <- vapply(which(is_feat | is_gene), function(i) {
    ys <- unique(built$data[[i]]$y)
    expect_length(ys, 1L)
    ys
  }, numeric(1))
  expect_equal(length(unique(track_ys)), length(track_ys))

  # Row labels should be right-aligned to the left of all features and match track y levels
  ann_df <- dplyr::bind_rows(built$data[is_ann_text])
  feat_x_min <- min(vapply(which(is_feat | is_gene), function(i) {
    min(built$data[[i]]$x, built$data[[i]]$xend)
  }, numeric(1)))
  expect_true(all(ann_df$x < feat_x_min))
  expect_true(all(ann_df$hjust == 1))
  expect_true(all(ann_df$y %in% track_ys))

  # The intron_types layer should contain both CDS and mRNA and draw introns only for CDS
  intron_layer_idx <- utils::tail(which(is_gene), 1L)
  intron_layer <- p$layers[[intron_layer_idx]]
  expect_identical(intron_layer$geom_params$intron_types, "CDS")
  intron_data <- built$data[[intron_layer_idx]]
  expect_setequal(unique(intron_data$type), c("CDS", "mRNA"))
  expect_gt(sum(intron_data$type == "CDS"), length(unique(intron_data$group[intron_data$type == "CDS"])))
  expect_equal(sum(intron_data$type == "mRNA"), length(unique(intron_data$group[intron_data$type == "mRNA"])))
})
