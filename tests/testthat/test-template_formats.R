library(capeml)

testthat::test_that(
  desc = "template writers write yaml (never csv); legacy csv templates are still found",
  code = {

    tmp_dir <- withr::local_tempdir()
    withr::local_dir(tmp_dir)

    # write_attributes() and write_factors() look up the object by name in the
    # global environment
    assign(
      "format_check",
      data.frame(
        site   = factor(c("a", "b", "a")),
        value  = c(1.5, 2.25, 3),
        remark = c("x", "y", "z")
      ),
      envir = globalenv()
    )
    withr::defer(rm("format_check", envir = globalenv()))

    capeml::write_attributes(format_check, overwrite = FALSE)
    capeml::write_factors(format_check, overwrite = FALSE)

    testthat::expect_true(file.exists("format_check_attrs.yaml"))
    testthat::expect_true(file.exists("format_check_factors.yaml"))
    testthat::expect_length(list.files(pattern = "_(attrs|factors)\\.csv$"), 0)

    # a legacy csv template (no yaml counterpart) is still located for reading
    utils::write.csv(
      data.frame(attributeName = "x", attributeDefinition = "legacy"),
      "legacy_entity_attrs.csv",
      row.names = FALSE
    )
    testthat::expect_identical(
      basename(capeml:::find_template("legacy_entity", "attrs", metadata_path = ".")),
      "legacy_entity_attrs.csv"
    )

  }
)
