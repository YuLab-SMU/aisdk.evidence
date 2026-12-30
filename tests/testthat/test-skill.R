# Bundled capr-evidence skill: exists, parses, and is discoverable through
# aisdk's skill discovery for the configured roots.

test_that("SKILL.md exists and its frontmatter parses via aisdk's parser", {
  skill_dir <- system.file("skills", "capr-evidence", package = "aisdk.evidence")
  expect_true(nzchar(skill_dir))
  expect_true(file.exists(file.path(skill_dir, "SKILL.md")))

  skill <- aisdk::Skill$new(skill_dir)
  expect_identical(skill$name, "capr-evidence")
  expect_true(nzchar(skill$description))
  expect_true(nzchar(skill$manifest$when_to_use))
})

test_that("skill body stays under 60 lines", {
  skill_md <- system.file(
    "skills", "capr-evidence", "SKILL.md",
    package = "aisdk.evidence"
  )
  lines <- readLines(skill_md, warn = FALSE)
  delimiters <- which(trimws(lines) == "---")
  expect_gte(length(delimiters), 2L)
  body <- lines[(delimiters[[2]] + 1):length(lines)]
  expect_lt(length(body), 60L)
})

test_that("skill is discoverable through aisdk skill discovery for the configured roots", {
  # Do not scan unrelated or private skills on the developer machine.
  withr::local_envvar(c(HOME = withr::local_tempdir(), AISDK_SKILL_PATHS = ""))
  skills_root <- system.file("skills", package = "aisdk.evidence")
  roots <- aisdk::default_skill_roots(project_dir = tempdir())
  expect_true(normalizePath(skills_root) %in% normalizePath(roots))

  registry <- aisdk::create_auto_skill_registry(project_dir = tempdir())
  skill <- registry$get_skill("capr-evidence")
  expect_false(is.null(skill))
  expect_identical(skill$name, "capr-evidence")
})
