test_that("RL_sp_list retains latest assessment IDs", {
  skip_if_no_iucn_api_key()

  testthat::local_mocked_bindings(
    rl_version = function(key) "test-version",
    rl_kingdom = function(kingdom = NULL, key = NULL, all = TRUE, ...) {
      if (is.null(kingdom)) {
        return(list(kingdom_names = "ANIMALIA"))
      }
      list(assessments = data.frame(
        sis_taxon_id = 123L,
        assessment_id = 456L,
        taxon_scientific_name = "Panthera leo",
        red_list_category_code = "LC",
        stringsAsFactors = FALSE
      ))
    },
    .package = "rredlist"
  )

  result <- RL_sp_list(key = "test-key", retain.taxonomic.info = "none")

  expect_equal(result$taxonid, 123L)
  expect_equal(result$assessment_id, 456L)
  expect_equal(result$binomial, "Panthera leo")
})

test_that("RL_sp_list retains the available taxonomic ranks", {
  testthat::local_mocked_bindings(
    rl_version = function(key) "test-version",
    rl_kingdom = function(kingdom = NULL, key = NULL, all = TRUE, ...) {
      if (is.null(kingdom)) {
        return(list(kingdom_names = "ANIMALIA"))
      }
      list(assessments = data.frame(
        sis_taxon_id = 123L,
        assessment_id = 456L,
        taxon_scientific_name = "Panthera leo",
        red_list_category_code = "LC",
        phylum = "Chordata",
        class = "Mammalia",
        order = "Carnivora",
        family = "Felidae",
        genus = "Panthera",
        infra_rank = NA_character_,
        infra_name = NA_character_,
        stringsAsFactors = FALSE
      ))
    },
    .package = "rredlist"
  )

  result_all <- RL_sp_list(
    key = "test-key",
    retain.taxonomic.info = "all"
  )
  result_some <- RL_sp_list(
    key = "test-key",
    retain.taxonomic.info = "some"
  )

  expect_named(result_all, c(
    "taxonid", "assessment_id", "kingdom", "phylum", "class", "order",
    "family", "genus", "binomial", "infra_rank", "infra_name", "category"
  ))
  expect_equal(result_all$phylum, "Chordata")
  expect_equal(result_all$class, "Mammalia")
  expect_equal(result_some$class, "Mammalia")
})

test_that("RL_sp_list looks up omitted taxonomic ranks in assessment details", {
  queried_ids <- numeric()
  testthat::local_mocked_bindings(
    rl_version = function(key) stop("Unexpected Red List version request."),
    rl_kingdom = function(kingdom = NULL, key = NULL, all = TRUE, ...) {
      if (is.null(kingdom)) {
        return(list(kingdom_names = "ANIMALIA"))
      }
      list(assessments = data.frame(
        sis_taxon_id = 123L,
        assessment_id = 456L,
        taxon_scientific_name = "Panthera leo",
        red_list_category_code = "LC",
        stringsAsFactors = FALSE
      ))
    },
    rl_assessment_list = function(ids, key, wait_time = 0.5, quiet = FALSE, ...) {
      queried_ids <<- ids
      expect_equal(wait_time, 0.5)
      expect_true(quiet)
      list(list(taxon = list(
        phylum_name = "Chordata",
        class_name = "Mammalia",
        order_name = "Carnivora",
        family_name = "Felidae",
        genus_name = "Panthera",
        infra_rank = "subspecies",
        infra_name = "leo"
      )))
    },
    .package = "rredlist"
  )

  result <- RL_sp_list(
    key = "test-key",
    retain.taxonomic.info = "all",
    limit = 1L
  )

  expect_equal(queried_ids, 456)
  expect_equal(result$phylum, "Chordata")
  expect_equal(result$class, "Mammalia")
  expect_equal(result$order, "Carnivora")
  expect_equal(result$family, "Felidae")
  expect_equal(result$genus, "Panthera")
  expect_equal(result$infra_rank, "subspecies")
  expect_equal(result$infra_name, "leo")
})

test_that("RL_sp_list warns and continues when taxonomic detail lookups fail", {
  testthat::local_mocked_bindings(
    rl_version = function(key) "test-version",
    rl_kingdom = function(kingdom = NULL, key = NULL, all = TRUE, ...) {
      if (is.null(kingdom)) {
        return(list(kingdom_names = "ANIMALIA"))
      }
      list(assessments = data.frame(
        sis_taxon_id = 123L,
        assessment_id = 456L,
        taxon_scientific_name = "Panthera leo",
        red_list_category_code = "LC",
        stringsAsFactors = FALSE
      ))
    },
    rl_assessment_list = function(ids, key, wait_time = 0.5, quiet = FALSE, ...) {
      list(NULL)
    },
    .package = "rredlist"
  )

  expect_warning(
    result <- RL_sp_list(
      key = "test-key",
      retain.taxonomic.info = "all",
      limit = 1L
    ),
    "no taxonomic details for assessment ID 456"
  )

  expect_equal(result$assessment_id, 456)
  expect_true(is.na(result$phylum))
})

test_that("RL_sp_list limits results using only the required pages", {
  queried_pages <- integer()
  testthat::local_mocked_bindings(
    rl_version = function(key) "test-version",
    rl_kingdom = function(kingdom = NULL, key = NULL, all = TRUE, page = 1, ...) {
      if (is.null(kingdom)) {
        return(list(kingdom_names = c("ANIMALIA", "PLANTAE")))
      }

      expect_false(all)
      queried_pages <<- c(queried_pages, page)
      first_id <- (page - 1L) * 2L + 1L
      list(assessments = data.frame(
        sis_taxon_id = first_id + 0:1,
        assessment_id = first_id + 100:101,
        taxon_scientific_name = paste("Species", first_id + 0:1),
        red_list_category_code = "LC",
        stringsAsFactors = FALSE
      ))
    },
    .package = "rredlist"
  )

  result <- RL_sp_list(
    key = "test-key",
    retain.taxonomic.info = "none",
    limit = 3L
  )

  expect_equal(nrow(result), 3L)
  expect_equal(result$taxonid, 1:3)
  expect_equal(queried_pages, c(1L, 2L))
})

test_that("assessment ID queries fetch and format threats from that assessment", {
  assessment <- list(
    assessment_id = 456L,
    sis_taxon_id = 123L,
    taxon = list(scientific_name = "Panthera leo"),
    threats = data.frame(
      code = "5_1_1",
      description.en = "Intentional use",
      timing = "Ongoing",
      scope = "Minority",
      severity = "Slow, significant declines",
      score = "High Impact: 8",
      ias = NA_character_,
      stringsAsFactors = FALSE
    )
  )
  testthat::local_mocked_bindings(
    rl_assessment = function(id, key) {
      expect_equal(id, 456)
      assessment
    },
    .package = "rredlist"
  )

  result <- threats_nopar(
    x = 456,
    key = "test-key",
    query = "ID",
    subset = 1,
    sleep_dur = 1,
    verbose = 0
  )

  expect_equal(result$iucn_id, 123)
  expect_equal(result$binomial, "Panthera leo")
  expect_equal(result$code, "5_1_1")
  expect_equal(result$title, "Intentional use")
  expect_equal(result$level1_code, "5")
  expect_equal(result$level2_code, "1")
  expect_equal(result$level3_code, "1")
})

test_that("RL_threats defaults data frames to their assessment_id column", {
  skip_if_no_iucn_api_key()

  assessment <- list(
    assessment_id = 456L,
    sis_taxon_id = 123L,
    taxon = list(scientific_name = "Panthera leo")
  )
  testthat::local_mocked_bindings(
    rl_version = function(key) "test-version",
    rl_assessment = function(id, key) {
      expect_equal(id, 456)
      assessment
    },
    .package = "rredlist"
  )

  result <- RL_threats(
    x = data.frame(assessment_id = 456L),
    key = "test-key",
    parallel = FALSE,
    sleep_dur = 1,
    verbose = 0
  )

  expect_equal(result$iucn_id, 123)
  expect_equal(result$binomial, "Panthera leo")
  expect_equal(result$code, "999")
  expect_error(
    RL_threats(
      x = data.frame(taxonid = 123L),
      key = "test-key",
      parallel = FALSE,
      verbose = 0
    ),
    "Column 'assessment_id' was not found in 'x'"
  )
})

test_that("name queries use the latest species assessment lookup", {
    skip_if_no_iucn_api_key()
  testthat::local_mocked_bindings(
    rl_species_latest = function(genus, species, infra = NULL, key) {
      expect_equal(genus, "Panthera")
      expect_equal(species, "leo")
      expect_null(infra)
      expect_equal(key, "test-key")
      list(assessment_id = 456L)
    },
    .package = "rredlist"
  )

  result <- .rl_assessment_for_query("Panthera leo", "name", "test-key")

  expect_equal(result$assessment_id, 456L)
})

test_that("a zero sleep duration never produces a negative sleep", {
  testthat::local_mocked_bindings(
    rl_assessment = function(id, key) {
      list(sis_taxon_id = 123L, taxon = list(scientific_name = "Panthera leo"))
    },
    .package = "rredlist"
  )

  # Before the clamp, rnorm(0, 0.1) was negative about half the time and Sys.sleep() errored.
  result <- threats_nopar(
    x = rep(456, 20), key = "test-key", query = "ID",
    subset = 1:20, sleep_dur = 0, verbose = 0
  )
  expect_equal(nrow(result), 20L)
  expect_true(all(result$iucn_id == 123))
})
