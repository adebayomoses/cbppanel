test_that("2010 adjacency file is parsed and filled down", {
  adj <- parse_adjacency_2010(adj_2010_lines)
  expect_named(adj, c("geoid", "name", "neighbor_geoid", "neighbor_name"))
  expect_false(any(adj$geoid == adj$neighbor_geoid))
  expect_identical(nrow(adj), 4L)
  expect_setequal(adj$neighbor_geoid[adj$geoid == "42015"],
                  c("36015", "42117"))
})

test_that("pipe adjacency file is parsed", {
  adj <- parse_adjacency_pipe(adj_pipe_lines)
  expect_identical(nrow(adj), 2L)
  expect_identical(adj$name[1], "Bradford County, PA")
})

test_that("border pairs keep only cross-state pairs, once each", {
  adj <- parse_adjacency_2010(adj_2010_lines)
  pairs <- make_border_pairs(adj)
  expect_identical(nrow(pairs), 1L)
  expect_identical(pairs$border, "NY-PA")
  expect_identical(pairs$geoid_a, "36015")
  expect_identical(pairs$pair_id, "36015-42015")
  expect_identical(nrow(make_border_pairs(adj, "CA")), 0L)
})
