otargen_api_url <- function() {
  url <- getOption("otargen.api_url", "https://api.platform.opentargets.org/graphql")
  if (!is.character(url) || length(url) != 1L || is.na(url) || !nzchar(url)) {
    stop("Option 'otargen.api_url' must be a non-empty URL string.", call. = FALSE)
  }
  url
}

otargen_exec <- function(client, query, variables = list()) {
  response <- client$exec(query, variables)
  parsed <- jsonlite::fromJSON(response, simplifyVector = FALSE)
  if (!is.null(parsed$errors)) {
    messages <- vapply(parsed$errors, function(error) {
      if (is.null(error$message)) "Unknown GraphQL error" else error$message
    }, character(1))
    stop("Open Targets GraphQL query failed: ", paste(messages, collapse = "; "),
         call. = FALSE)
  }
  response
}

otargen_or <- function(x, y) if (is.null(x) || length(x) == 0) y else x

utils::globalVariables(c(
  # gwasColocalisation / overlapInfoForStudy columns
  "otherStudyLocus.study.id",
  "otherStudyLocus.study.projectId",
  "otherStudyLocus.study.traitFromSource",
  "otherStudyLocus.study.publicationFirstAuthor",
  "otherStudyLocus.variant.id",
  "otherStudyLocus.variant.chromosome",
  "otherStudyLocus.variant.position",
  "otherStudyLocus.variant.referenceAllele",
  "otherStudyLocus.variant.alternateAllele",
  "otherStudyLocus.pValueMantissa",
  "otherStudyLocus.pValueExponent",
  "numberColocalisingVariants",
  "colocalisationMethod",
  "h3",
  "h4",
  "clpp",
  "betaRatioSignAverage",
  "place",
  "overlappedVariantsForStudies",
  "overlaps",
  "variantIdA",
  "variantIdB",
  "overlapAB",
  "distinctA",
  "distinctB",
  # plotting function aesthetics
  "logLR",
  "name",
  "score",
  "x",
  "y",
  "xend",
  "yend",
  "label",
  "target.approvedSymbol",
  "trait_label",
  "disease.name",
  "maxClinicalStage",
  "n",
  "stage_label"
))
