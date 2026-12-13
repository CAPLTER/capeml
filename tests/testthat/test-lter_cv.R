library(capeml)

testthat::test_that(
  desc = "lter_cv: snapshot has one row per concept and the documented shape",
  code = {

    testthat::expect_s3_class(capeml::lter_cv, "data.frame")
    testthat::expect_identical(
      names(capeml::lter_cv),
      c("concept_id", "concept_uri", "preferred_label", "alternative_labels", "broader", "definition")
    )
    testthat::expect_identical(nrow(capeml::lter_cv), 702L)
    testthat::expect_false(anyDuplicated(capeml::lter_cv$concept_id) > 0)
    testthat::expect_false(anyNA(capeml::lter_cv$preferred_label))

    # no alternative label is also a preferred label
    alternative <- unlist(strsplit(stats::na.omit(capeml::lter_cv$alternative_labels), "; ", fixed = TRUE))
    testthat::expect_length(alternative, 196L)
    testthat::expect_false(any(tolower(alternative) %in% tolower(capeml::lter_cv$preferred_label)))

  }
)

testthat::test_that(
  desc = "match_lter_cv: preferred, alternative, and absent terms",
  code = {

    result <- capeml::match_lter_cv(c("estuaries", "Estuary", " URBAN ", "turtles", NA))

    testthat::expect_identical(result$term, c("estuaries", "Estuary", " URBAN ", "turtles", NA))
    testthat::expect_identical(result$status, c("preferred", "alternative", "preferred", "none", "none"))
    testthat::expect_identical(result$preferred_label, c("estuaries", "estuaries", "urban", NA, NA))
    testthat::expect_identical(result$concept_id, c("182", "182", "609", NA, NA))

  }
)

testthat::test_that(
  desc = "match_lter_cv: whole-term matching, shared labels, abbreviations",
  code = {

    # no partial matches
    testthat::expect_identical(capeml::match_lter_cv("estuar")$status, "none")

    # a preferred label that belongs to two concepts
    testthat::expect_identical(capeml::match_lter_cv("genomics")$concept_id, "907; 957")

    # an abbreviation reported with the vocabulary's preferred term
    nitrogen <- capeml::match_lter_cv("N")
    testthat::expect_identical(nitrogen$status, "alternative")
    testthat::expect_identical(nitrogen$preferred_label, "nitrogen")

    testthat::expect_identical(nrow(capeml::match_lter_cv(character())), 0L)
    testthat::expect_error(capeml::match_lter_cv(1), "character")

  }
)

testthat::test_that(
  desc = "check_lter_cv_keywords: warns only for the LTER controlled vocabulary thesaurus",
  code = {

    keyword_table <- data.frame(
      thesaurus = c("LTER controlled vocabulary", "LTER Controlled Vocabulary", "Creator Defined Keyword Set"),
      keyword   = c("urban", "estuaries", "turtles"),
      type      = "theme"
    )

    # all vocabulary keywords are preferred terms; other thesauri are ignored
    testthat::expect_silent(capeml:::check_lter_cv_keywords(keyword_table))

    keyword_table$keyword[[2]] <- "estuary"
    testthat::expect_warning(
      capeml:::check_lter_cv_keywords(keyword_table),
      "estuary -> estuaries"
    )

    keyword_table$keyword[[2]] <- "turtles"
    testthat::expect_warning(
      capeml:::check_lter_cv_keywords(keyword_table),
      "not in the vocabulary.*turtles"
    )

  }
)
