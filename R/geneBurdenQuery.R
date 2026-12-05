#' Retrieve Gene Burden data for a specified gene and disease.
#'
#' This function queries the Open Targets GraphQL API to retrieve gene burden evidence data
#' for a specified gene and disease.
#'
#' @param ensemblId Character: ENSEMBL ID of the target gene (e.g., "ENSG00000137642").
#' @param efoId Character: EFO ID of the target disease (e.g., "MONDO_0004975").
#' @param size Integer: Number of records to retrieve (default: 3500).
#' @param index Integer: Zero-based page index (default: 0).
#'
#' @return Returns a tibble containing gene burden evidence data for the specified gene and disease.
#' @examples
#' \dontrun{
#' result <- geneBurdenQuery(ensemblId = "ENSG00000137642", efoId = 
#' "MONDO_0004975", size = 3500)
#' }
#' @importFrom magrittr %>%
#' @importFrom tibble as_tibble
#' @export
#'
geneBurdenQuery <- function(ensemblId, efoId, size = 100, index = 0) {
  if (missing(ensemblId) || is.null(ensemblId)) {
    stop("Please provide a value for the 'ensemblId' argument.")
  }
  if (missing(efoId) || is.null(efoId)) {
    stop("Please provide a value for the 'efoId' argument.")
  }
  
  # Set up to query Open Targets API
  tryCatch({
    cli::cli_progress_step("Connecting to the Open Targets GraphQL API...", spinner = TRUE)
    con <- ghql::GraphqlClient$new(otargen_api_url())
    qry <- ghql::Query$new()
    
    query <- "query GeneBurdenQuery($ensemblId: String!, $efoId: String!, $size: Int!, $index: Int!) {
      disease(efoId: $efoId) {
        id
        geneBurdenSummary: evidences(
          ensemblIds: [$ensemblId]
          datasourceIds: [gene_burden]
          page: { index: $index, size: $size }
        ) {
          count
          rows {
            disease {
              id
              name
            }
            diseaseFromSource
            target {
              id
              approvedSymbol
            }
            releaseVersion
            targetFromSourceId
            urls {
              url
            }
            directionOnTrait
            allelicRequirements
            studyId
            ancestry
            ancestryId
            resourceScore
            cohortId
            projectId
            statisticalMethod
            statisticalMethodOverview
            studyCases
            studyCasesWithQualifyingVariants
            studySampleSize
            oddsRatio
            oddsRatioConfidenceIntervalLower
            oddsRatioConfidenceIntervalUpper
            beta
            betaConfidenceIntervalLower
            betaConfidenceIntervalUpper
            pValueMantissa
            pValueExponent
            literature
          }
        }
      }
    }"
    
    variables <- list(
      ensemblId = ensemblId,
      efoId = efoId,
      size = size,
      index = index
    )
    
    qry$query(name = "getGeneBurdenData", x = query)
    
    cli::cli_progress_step(paste0("Downloading data for ENSEMBL ID: ", ensemblId, " and EFO ID: ", efoId, " ..."), spinner = TRUE)
    
    # Execute the query
    output0 <- otargen_exec(con, qry$queries$getGeneBurdenData, variables)
    output1 <- jsonlite::fromJSON(output0, flatten = TRUE)
    
    if (length(output1$data$disease$geneBurdenSummary$rows) != 0) {
      final_output <- tibble::as_tibble(output1$data$disease$geneBurdenSummary$rows) %>%
        dplyr::mutate(
          diseaseId = output1$data$disease$id,
          geneBurdenCount = output1$data$disease$geneBurdenSummary$count
        )
      return(final_output)
    } else {
      message("No data found for the given parameters.")
      return(NULL)
    }
    
  }, error = function(e) {
    # Handle connection timeout
    if (grepl("Timeout was reached", e$message)) {
      stop("Connection timeout reached while connecting to the Open Targets GraphQL API.")
    } else {
      stop(e) # Handle other types of errors
    }
  })
}
