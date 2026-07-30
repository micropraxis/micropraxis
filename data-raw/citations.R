# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Regenerates the internal citation lookup tables (R/sysdata.rda) consumed
# by R/citations.R to annotate provenance steps with their supporting
# literature. Run this script (`just generate_citations_data`) whenever
# citations/*.bib files are added, removed, or edited.
#
# citations/*.bib is the single source of truth: one file per provenance
# step, named after the step (e.g. citations/linda.bib -> step "linda"),
# containing one or more BibTeX entries for the works that step should cite.
# citations/README.md may contain open questions about which entries are
# correct; those are a separate content-curation concern and are ignored
# here, this script just takes the *.bib files as authoritative.
#
# bibtex::read.bib() is used (rather than hand-rolling a parser, or a
# heavier package like RefManageR) because it parses BibTeX directly into
# base R `bibentry` objects, so there's no translation layer between what's
# parsed and what gets stored/used at runtime; `bibentry` already has
# `format()` methods (e.g. style = "text") that we want for rendering. This
# is a data-raw-only dependency: data-raw/ is .Rbuildignore'd, so it never
# needs to be declared in DESCRIPTION and does not affect the package's
# minimal-dependency policy.
if (!requireNamespace("bibtex", quietly = TRUE)) {
  stop(
    "The 'bibtex' package is required to regenerate citation data. ",
    "Install it with install.packages(\"bibtex\")."
  )
}

bib_files <- list.files("citations", pattern = "[.]bib$", full.names = TRUE)

# Named list: step name -> character vector of bibtex keys cited by that
# step, in the order they appear in that step's .bib file.
step_citation_keys <- list()

# citation_entries/citation_entry_keys are built up in parallel as we walk
# every .bib file: citation_entries[[i]] is a single-entry bibentry object,
# and citation_entry_keys[i] is its bibtex key. Kept as a plain list while
# building (rather than a growing bibentry vector) to avoid repeated
# c.bibentry() calls; collapsed into one bibentry vector at the end.
citation_entries <- list()
citation_entry_keys <- character(0)

for (bib_file in bib_files) {
  step <- tools::file_path_sans_ext(basename(bib_file))
  entries <- bibtex::read.bib(bib_file)

  keys <- vapply(
    entries,
    function(entry) entry$key,
    character(1),
    USE.NAMES = FALSE
  )
  step_citation_keys[[step]] <- keys

  for (i in seq_along(entries)) {
    key <- keys[i]
    # Single-bracket subsetting keeps this a length-1 bibentry (preserving
    # its bibtype/key attributes), rather than unwrapping it into a bare
    # list the way `[[` would.
    entry <- entries[i]

    existing_index <- match(key, citation_entry_keys)

    if (is.na(existing_index)) {
      citation_entries[[length(citation_entries) + 1]] <- entry
      citation_entry_keys <- c(citation_entry_keys, key)
    } else if (!identical(citation_entries[[existing_index]], entry)) {
      # Same key, different fields, in two different .bib files: this is a
      # data entry mistake (e.g. an entry was edited in one file but not a
      # copy in another), so fail loudly rather than silently keeping
      # whichever copy was seen first.
      stop(sprintf(
        "citation key '%s' has conflicting entries across citations/*.bib files (conflict found in '%s'); fix the .bib files so every copy of this key is identical",
        key,
        bib_file
      ))
    }
  }
}

# Collapse the list of single-entry bibentry objects into one bibentry
# vector, in first-seen order, one entry per unique citation key.
citation_entries <- do.call(c, citation_entries)

usethis::use_data(
  citation_entries,
  citation_entry_keys,
  step_citation_keys,
  internal = TRUE,
  overwrite = TRUE
)
