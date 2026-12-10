# The references report_screening() cites. A rule carries them in its
# `references` attribute; the package's own live in .ref_data below.

# The package's own references, one plain record per key. A rule names them in
# its `references` argument, and the roxygen @references of the rule that
# implements each one are kept in step by a test.
.ref_data <- list(
  ratcliff1993 = list(
    bibtype = "Article", author = "Ratcliff, Roger",
    title = "Methods for dealing with reaction time outliers",
    journal = "Psychological Bulletin",
    year = "1993", volume = "114", number = "3", pages = "510--532",
    doi = "10.1037/0033-2909.114.3.510"
  ),
  ulrich1994 = list(
    bibtype = "Article", author = "Ulrich, Rolf; Miller, Jeff",
    title = "Effects of truncation on reaction time analysis",
    journal = "Journal of Experimental Psychology: General",
    year = "1994", volume = "123", number = "1", pages = "34--80",
    doi = "10.1037/0096-3445.123.1.34"
  ),
  leys2013 = list(
    bibtype = "Article",
    author = paste(
      "Leys, Christophe; Ley, Christophe; Klein, Olivier; Bernard, Philippe;",
      "Licata, Laurent"
    ),
    title = paste(
      "Detecting outliers: Do not use standard deviation around the mean,",
      "use absolute deviation around the median"
    ),
    journal = "Journal of Experimental Social Psychology",
    year = "2013", volume = "49", number = "4", pages = "764--766",
    doi = "10.1016/j.jesp.2013.03.013"
  ),
  miller1991 = list(
    bibtype = "Article", author = "Miller, Jeff",
    title = paste(
      "Reaction time analysis with outlier exclusion:",
      "Bias varies with sample size"
    ),
    journal = "The Quarterly Journal of Experimental Psychology Section A",
    year = "1991", volume = "43", number = "4", pages = "907--912",
    doi = "10.1080/14640749108400962"
  ),
  miller2023 = list(
    bibtype = "Article", author = "Miller, Jeff",
    title = paste(
      "Outlier exclusion procedures for reaction time analysis:",
      "The cures are generally worse than the disease"
    ),
    journal = "Journal of Experimental Psychology: General",
    year = "2023", volume = "152", number = "11", pages = "3189--3217",
    doi = "10.1037/xge0001450"
  ),
  tukey1977 = list(
    bibtype = "Book", author = "Tukey, John W.",
    title = "Exploratory data analysis",
    publisher = "Addison-Wesley", year = "1977"
  ),
  vanselst1994 = list(
    bibtype = "Article", author = "Van Selst, Mark; Jolicoeur, Pierre",
    title = "A solution to the effect of sample size on outlier elimination",
    journal = "The Quarterly Journal of Experimental Psychology Section A",
    year = "1994", volume = "47", number = "3", pages = "631--650",
    doi = "10.1080/14640749408401131"
  ),
  cousineau2010 = list(
    bibtype = "Article", author = "Cousineau, Denis; Chartier, Sylvain",
    title = "Outliers detection and treatment: A review",
    journal = "International Journal of Psychological Research",
    year = "2010", volume = "3", number = "1", pages = "58--67",
    doi = "10.21500/20112084.844"
  ),
  vandekerckhove2007 = list(
    bibtype = "Article",
    author = "Vandekerckhove, Joachim; Tuerlinckx, Francis",
    title = "Fitting the Ratcliff diffusion model to experimental data",
    journal = "Psychonomic Bulletin & Review",
    year = "2007", volume = "14", number = "6", pages = "1011--1026",
    doi = "10.3758/bf03193087"
  ),
  ratcliffkang2021 = list(
    bibtype = "Article", author = "Ratcliff, Roger; Kang, Inhan",
    title = paste(
      "Qualitative speed-accuracy tradeoff effects can be explained by a",
      "diffusion/fast-guess mixture model"
    ),
    journal = "Scientific Reports",
    year = "2021", volume = "11", pages = "15169",
    doi = "10.1038/s41598-021-94451-7"
  ),
  ratcliff2002 = list(
    bibtype = "Article", author = "Ratcliff, Roger; Tuerlinckx, Francis",
    title = paste(
      "Estimating parameters of the diffusion model: Approaches to dealing",
      "with contaminant reaction times and parameter variability"
    ),
    journal = "Psychonomic Bulletin & Review",
    year = "2002", volume = "9", number = "3", pages = "438--481",
    doi = "10.3758/bf03196302"
  ),
  liu2020 = list(
    bibtype = "Article", author = "Liu, Yue; Cheng, Ying; Liu, Hongyun",
    title = paste(
      "Identifying effortful individuals with mixture modeling response",
      "accuracy and response time simultaneously to improve item parameter",
      "estimation"
    ),
    journal = "Educational and Psychological Measurement",
    year = "2020", volume = "80", number = "4", pages = "775--807",
    doi = "10.1177/0013164419895068"
  )
)

# The entry for a stored key. An unknown key stops rather than returning NULL.
.ref_entry <- function(key) {
  d <- .ref_data[[key]]
  .stopif(is.null(d), paste0("No stored reference for key '", key, "'."))
  people <- lapply(
    strsplit(d$author, "; ", fixed = TRUE)[[1L]],
    function(a) {
      nm <- strsplit(a, ", ", fixed = TRUE)[[1L]]
      utils::person(nm[2L], nm[1L])
    }
  )
  do.call(
    utils::bibentry,
    c(
      list(bibtype = d$bibtype, key = key, author = do.call(c, people)),
      d[setdiff(names(d), c("bibtype", "author"))]
    )
  )
}

# What a rule's `references` argument is stored as: NULL for nothing, the keys
# for the package's own entries (checked here, so a typo fails where it is
# typed), or the bibentry with a key on every entry.
.as_reference_entries <- function(references) {
  if (length(references) == 0L) {
    return(NULL)
  }
  if (is.character(references)) {
    unknown <- setdiff(references, names(.ref_data))
    .stopif(
      length(unknown) > 0L,
      paste0("No stored reference for key '", unknown[1L], "'.")
    )
    return(references)
  }
  entries <- unclass(references)
  for (i in seq_along(entries)) {
    if (is.null(attr(entries[[i]], "key"))) {
      first <- references[[i]]$author[1L]
      family <- if (length(first) > 0L) {
        paste(first$family, collapse = "")
      } else {
        "ref"
      }
      attr(entries[[i]], "key") <- tolower(gsub(
        "[^A-Za-z0-9]", "", paste0(family, references[[i]]$year)
      ))
      attr(entries[[i]], "generated") <- TRUE
    }
  }
  class(entries) <- "bibentry"
  entries
}

# The entries a rule cites, named by key, in order of first appearance and once
# each, through any depth of composite. Keys are resolved here, not when the
# rule was built, so a corrected stored entry reaches rules saved earlier.
.rule_entries <- function(rule) {
  parts <- if (is.null(.components(rule))) {
    refs <- attr(rule, "references")
    if (is.character(refs)) {
      list(stats::setNames(lapply(refs, .ref_entry), refs))
    } else {
      list(stats::setNames(
        lapply(seq_along(refs), function(i) refs[i]),
        vapply(seq_along(refs), function(i) refs[[i]]$key, character(1))
      ))
    }
  } else {
    lapply(rule$rules, .rule_entries)
  }
  found <- c(do.call(c, parts), list())
  out <- list()
  for (i in seq_along(found)) {
    key <- names(found)[i]
    entry <- found[[i]]
    if (key %in% names(out)) {
      # the same entry again is cited once; a different one that only shares a
      # generated key (same first author and year) is kept under a letter, while
      # an explicit key keeps its first entry
      same <- identical(format(out[[key]]), format(entry))
      if (same || !isTRUE(attr(unclass(entry)[[1L]], "generated"))) {
        next
      }
      taken <- sub(paste0("^", key), "", names(out))
      key <- paste0(key, setdiff(letters, taken)[1L])
      entry <- unclass(entry)
      attr(entry[[1L]], "key") <- key
      class(entry) <- "bibentry"
    }
    out[[key]] <- entry
  }
  out
}

# Author-year for running prose, derived from the entry so that the citation and
# the BibTeX cannot drift apart. "and" rather than "&": this sits in a sentence.
.ref_cite <- function(entry) {
  family <- vapply(
    entry$author,
    function(p) {
      if (is.null(p$family)) format(p) else paste(p$family, collapse = " ")
    },
    character(1)
  )
  who <- if (length(family) == 0L) {
    entry$title
  } else if (length(family) == 1L) {
    family
  } else if (length(family) == 2L) {
    paste(family, collapse = " and ")
  } else {
    paste0(family[1L], " et al.")
  }
  paste0(who, " (", if (is.null(entry$year)) "n.d." else entry$year, ")")
}

# A list joined the way a sentence joins one. Items that already contain a
# comma are separated by semicolons instead, because "a mixture of X, fitted by
# Y or a criterion of Z" reads as though the "or" belonged to the fitting.
.join_prose <- function(x, last = "and") {
  n <- length(x)
  if (n == 0L) {
    return("")
  }
  if (n == 1L) {
    return(x)
  }
  sep <- if (any(grepl(",", x, fixed = TRUE))) "; " else ", "
  if (n == 2L) {
    return(paste0(x[1L], if (identical(sep, "; ")) "; " else " ", last, " ",
      x[2L]
    ))
  }
  paste0(paste(x[-n], collapse = sep), sep, last, " ", x[n])
}
