#' Retrieve UniProt Variants data for a specified variant.
#'
#' This function queries the Open Targets GraphQL API to retrieve UniProt variants data
#' for a specified variant.
#'
#' @param variantId Character: ID of the target variant (e.g., "4_1804392_G_A").
#' @param size Integer: Number of records to retrieve (default: 100).
#' @param index Integer: Zero-based page index (default: 0).
#'
#' @return Returns a tibble containing UniProt variants data for the specified variant.
#' @examples
#' \dontrun{
#' result <- uniProtVariantsQuery(variantId = "4_1804392_G_A")
#' }
#' @importFrom magrittr %>%
#' @importFrom tibble as_tibble
#' @export
#'
uniProtVariantsQuery <- function(variantId, size = 100, index = 0) {
  if (missing(variantId) || is.null(variantId)) {
    stop("Please provide a value for the 'variantId' argument.")
  }
  
  # Set up to query Open Targets API
  tryCatch({
    cli::cli_progress_step("Connecting to the Open Targets GraphQL API...", spinner = TRUE)
    con <- ghql::GraphqlClient$new(otargen_api_url())
    qry <- ghql::Query$new()
    
    query <- "query UniProtVariantsQuery($variantId: String!, $size: Int!, $index: Int!) {
      variant(variantId: $variantId) {
        variantId
        referenceAllele
        alternateAllele
        evidences(datasourceIds: [uniprot_variants], page: { index: $index, size: $size }) {
          count
          rows {
            targetFromSourceId
            confidence
            diseaseFromSource
            disease {
              id
              name
            }
            literature
          }
        }
      }
    }"
    
    variables <- list(
      variantId = variantId,
      size = size,
      index = index
    )
    
    qry$query(name = "getUniProtVariantsData", x = query)
    
    cli::cli_progress_step(paste0("Downloading data for variant ID: ", variantId, " ..."), spinner = TRUE)
    
    # Execute the query
    output0 <- otargen_exec(con, qry$queries$getUniProtVariantsData, variables)
    output1 <- jsonlite::fromJSON(output0, flatten = TRUE)
    
    if (length(output1$data$variant$evidences$rows) != 0) {
      final_output <- tibble::as_tibble(output1$data$variant$evidences$rows) %>%
        dplyr::mutate(
          variantId = output1$data$variant$variantId,
          referenceAllele = output1$data$variant$referenceAllele,
          alternateAllele = output1$data$variant$alternateAllele
        )
      return(final_output)
    } else {
      message("No data found for the given parameters.")
      return(NULL)
    }
    
  }, error = function(e) {
    # Handling connection timeout
    if (grepl("Timeout was reached", e$message)) {
      stop("Connection timeout reached while connecting to the Open Targets GraphQL API.")
    } else {
      stop(e) # Handle other types of errors
    }
  })
}
