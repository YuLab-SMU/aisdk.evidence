# On load, mount capR into the aisdk family through the two extension seams
# core already exposes:
#
# 1. Append our semantic-adapter registrar to the
#    `aisdk.semantic_registry_registrars` option (read by
#    aisdk::default_semantic_extension_registrars() whenever a default
#    semantic registry is built), so data frames entering any aisdk session
#    context are described through bounded, redacted capR digests. Idiom from
#    aisdk.datatools (option-registered extension seam).
#
# 2. Append inst/skills to the `aisdk.skill_roots` option (read by
#    aisdk::default_skill_roots()), so the bundled `capr-evidence` skill
#    becomes discoverable. Idiom from aisdk.skills/R/zzz.R.
#
# Both appends are idempotent: reloading the package never double-registers.
.onLoad <- function(libname, pkgname) {
  # -- semantic registrar (idempotent via the identifying attribute) ---------
  registrars <- getOption("aisdk.semantic_registry_registrars", list())
  if (is.null(registrars)) {
    registrars <- list()
  } else if (!is.list(registrars)) {
    registrars <- list(registrars)
  }
  ours <- vapply(
    registrars,
    function(f) isTRUE(attr(f, "aisdk_evidence_registrar")),
    logical(1)
  )
  registrars <- registrars[!ours]

  registrar <- evidence_semantic_registrar
  attr(registrar, "aisdk_evidence_registrar") <- TRUE
  options(
    aisdk.semantic_registry_registrars = c(registrars, list(registrar))
  )

  # -- bundled skill root (idempotent via unique()) --------------------------
  skills_dir <- system.file("skills", package = pkgname)
  if (nzchar(skills_dir) && dir.exists(skills_dir)) {
    current <- getOption("aisdk.skill_roots", character(0))
    options(aisdk.skill_roots = unique(c(current, skills_dir)))
  }

  invisible()
}
