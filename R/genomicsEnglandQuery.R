#' Retrieve Genomics England data for a specified gene and disease.
#'
#' This function queries the Open Targets GraphQL API to retrieve Genomics England evidence data
#' for a specified gene and disease.
#'
#' @param ensemblId Character: ENSEMBL ID of the target gene (e.g., "ENSG00000080815").
#' @param efoId Character: EFO ID of the target disease (e.g., "MONDO_0004975").
#' @param size Integer: Number of records to retrieve (default: 100).
#' @param index Integer: Zero-based page index (default: 0).
#'
#' @return Returns a tibble containing Genomics England evidence data for the specified gene and disease.
#' @examples
#' \dontrun{
#' result <- genomicsEnglandQuery(ensemblId = "ENSG00000080815", efoId =
#' "MONDO_0004975", size = 3500)
#' }
#' @importFrom magrittr %>%
#' @importFrom tibble as_tibble
#' @export
#'
genomicsEnglandQuery <- function(ensemblId, efoId, size = 100, index = 0) {
  if (missing(ensemblId) || is.null(ensemblId)) {
    stop("Please provide a value for the 'ensemblId' argument.")
  }
  if (missing(efoId) || is.null(efoId)) {
    stop("Please provide a value for the 'efoId' argument.")
  }
  
  # Set up to query Open Targets API
  tryCatch({
    cli::cli_progress_step("Connecting to the Open Targets GraphQL API...", spinner = TRUE)
    con <- ghql::GraphqlClient$new("https://api.platform.opentargets.org/graphql")
    qry <- ghql::Query$new()
    
    query <- "query GenomicsEnglandQuery($ensemblId: String!, $efoId: String!, $size: Int!, $index: Int!) {
      target(ensemblId: $ensemblId) {
        approvedSymbol
      }
      disease(efoId: $efoId) {
        id
        name
        genomicsEngland: evidences(
          ensemblIds: [$ensemblId]
          datasourceIds: [\"genomics_england\"]
          page: { index: $index, size: $size }
        ) {
          count
          rows {
            disease {
              id
              name
            }
            target {
              approvedSymbol
            }
            diseaseFromSource
            cohortPhenotypes
            confidence
            allelicRequirements
            studyOverview
            studyId
            confidence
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
    
    qry$query(name = "getGenomicsEnglandData", x = query)
    
    cli::cli_progress_step(paste0("Downloading data for ENSEMBL ID: ", ensemblId, " and EFO ID: ", efoId, " ..."), spinner = TRUE)
    
    # Execute the query
    output0 <- otargen_exec(con, qry$queries$getGenomicsEnglandData, variables)
    output1 <- jsonlite::fromJSON(output0, flatten = TRUE)
    
    if (length(output1$data$disease$genomicsEngland$rows) != 0) {
      final_output <- tibble::as_tibble(output1$data$disease$genomicsEngland$rows) %>%
        dplyr::mutate(
          approvedSymbol = output1$data$target$approvedSymbol,
          diseaseId = output1$data$disease$id,
          diseaseName = output1$data$disease$name,
          genomicsEnglandCount = output1$data$disease$genomicsEngland$count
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
