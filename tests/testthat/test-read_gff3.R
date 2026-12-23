test_that("read_gff3 preserves hashes in attributes and skips comment lines", {
  lines <- c(
    "##gff-version 3",
    "##sequence-region chr1 1 100",
    "# a comment before features",
    "chr1\t.\tgene\t1\t90\t.\t+\t.\tID=g1;Name=gene#1;Note=after hash",
    "# a comment between features",
    "chr1\t.\tmRNA\t1\t90\t.\t+\t.\tID=t1;Parent=g1",
    "chr1\t.\texon\t1\t90\t.\t+\t.\tID=e1;Parent=t1",
    "chr1\t.\tCDS\t1\t90\t.\t+\t0\tID=c1;Parent=t1"
  )
  file <- tempfile(fileext = ".gff3")
  on.exit(unlink(file), add = TRUE)
  writeLines(lines, file)

  result <- read_gff3(file, keep_attr = TRUE)
  gene <- result[result$feat_id == "g1", ]

  expect_equal(nrow(result), 4L)
  expect_equal(gene$name, "gene#1")
  expect_equal(gene[["note"]], "after hash")
  expect_equal(gene$attributes, "ID=g1;Name=gene#1;Note=after hash")

  tracks <- read_feats(file, format = "gff3", keep_attr = TRUE)
  expect_equal(tracks$name[tracks$feat_id == "g1"], "gene#1")

  # The public readers also accept compressed files and binary connections.
  gz <- tempfile(fileext = ".gff3.gz")
  on.exit(unlink(gz), add = TRUE)
  con <- gzfile(gz, "wb")
  writeLines(lines, con)
  close(con)
  expect_equal(read_gff3(gz, keep_attr = TRUE), result)

  con <- file(file, "rb")
  on.exit(close(con), add = TRUE)
  expect_equal(read_gff3(con, keep_attr = TRUE), result)
})
