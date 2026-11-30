#' List species assessed on the IUCN Red List
#' @description Retrieve the latest global assessment summary for species from the IUCN Red List API. The function queries each available kingdom and retrieves full assessment details only when needed to supply missing taxonomic ranks.
#' @author Matt Lewis, \email{matthewlewis896@@gmail.com} and Martin Jung

#' @param key IUCN Red List API key. Defaults to \code{Sys.getenv("IUCN_REDLIST_KEY")}. Set \code{IUCN_REDLIST_KEY} in your \code{.Renviron} file or pass a key explicitly. API keys are available through the account page at \url{https://api.iucnredlist.org/}.
#' @param retain.taxonomic.info Which taxonomy fields to retain: \code{"all"}, \code{"some"} (Kingdom and Class), or \code{"none"}. When the summary endpoint omits ranks requested by \code{"all"}, full assessment details are queried to retrieve them. The taxon ID, latest assessment ID, and scientific name are always retained. Defaults to \code{"some"}.
#' @param retain.population Logical. Retain population information if supplied by the endpoint. The current summary endpoint does not provide this field, so requesting it produces a warning. Defaults to \code{FALSE}.
#' @param retain.category Logical. Include the Red List assessment category. Defaults to \code{TRUE}.
#' @param limit Maximum number of species to return. Must be a positive whole number. Defaults to \code{NULL}, which retrieves all species.
#' @param wait_time Number of seconds to wait between full-assessment requests when fetching missing taxonomy. Defaults to \code{0.5}, as recommended by IUCN.
#' @return A \code{data.frame} with one row per assessment and, depending on the options and fields supplied by the API, columns for taxon ID (\code{taxonid}), latest assessment ID (\code{assessment_id}), available taxonomic ranks, scientific name (\code{binomial}), and category.
#' @details This function returns the latest global summaries. If \code{retain.taxonomic.info = "all"} and the summary omits taxonomic ranks, the function queries each returned assessment for its full taxon details. This can take time for large lists; use \code{limit} to restrict the number of records or adjust \code{wait_time}. If a request fails, the function warns and returns the available summaries, leaving unavailable taxonomy as \code{NA}. The \code{assessment_id} column can be passed to ID-mode queries in \code{RL_fetch()} and \code{RL_threats()}. For structured population fields from full assessment records, use \code{RL_population()} with assessment IDs.
#' @export

RL_sp_list <-
  function(
    key = Sys.getenv("IUCN_REDLIST_KEY"),
    retain.taxonomic.info = "some",
    retain.population = FALSE,
    retain.category = TRUE,
    limit = NULL,
    wait_time = 0.5
  ){
    packTest("rredlist")

    if(!is.character(key) || length(key) != 1L || is.na(key) || !nzchar(key)){
      stop("Please supply a valid API key or set IUCN_REDLIST_KEY in your .Renviron file.")
    }

    if(!is.character(retain.taxonomic.info)){
      stop("Please supply a valid character input for 'retain.taxonomic.info'.")
    }else if(!(retain.taxonomic.info) %in% c("all", "some", "none")){
      stop("Please supply a valid character input for 'retain.taxonomic.info'.")
    }
    if(!is.logical(retain.population)){
      stop("Please supply a valid logical input for 'retain.population'.")
    }
    if(!is.logical(retain.category)){
      stop("Please supply a valid logical input for 'retain.category'.")
    }
    if(!is.null(limit) &&
       (!is.numeric(limit) || length(limit) != 1L || is.complex(limit) ||
        is.na(limit) || !is.finite(limit) || limit < 1 || limit != floor(limit))){
      stop("Please supply a positive whole-number input for 'limit', or NULL.")
    }
    if(!is.numeric(wait_time) || length(wait_time) != 1L || is.complex(wait_time) ||
       is.na(wait_time) || !is.finite(wait_time) || wait_time < 0){
      stop("Please supply a non-negative number for 'wait_time'.")
    }

    warn_request_issue <- function(context, err = NULL) {
      detail <- if (is.null(err)) "" else paste0(" ", conditionMessage(err))
      warning(
        paste0(context, detail, " Continuing with the data that is available."),
        call. = FALSE
      )
    }

    kingdom.response <- tryCatch(
      rredlist::rl_kingdom(key = key, all = FALSE),
      error = function(err) {
        warn_request_issue("Unable to retrieve the Red List kingdom list:", err)
        NULL
      }
    )
    kingdom.names <- if (is.list(kingdom.response)) {
      kingdom.response$kingdom_names
    } else {
      NULL
    }
    kingdoms <- unlist(kingdom.names, use.names = FALSE)
    kingdoms <- as.character(kingdoms[!is.na(kingdoms) & nzchar(as.character(kingdoms))])

    kingdom_results <- list()
    remaining <- limit
    for (kingdom in kingdoms) {
      page <- 1L
      repeat {
        request.failed <- FALSE
        response <- tryCatch(
          rredlist::rl_kingdom(
            kingdom = kingdom,
            key = key,
            all = is.null(limit),
            page = page,
            quiet = TRUE,
            latest = TRUE,
            scope_code = 1L
          ),
          error = function(err) {
            request.failed <<- TRUE
            warn_request_issue(
              paste0("Unable to retrieve Red List assessments for kingdom '", kingdom, "':"),
              err
            )
            NULL
          }
        )
        if (request.failed) {
          break
        }

        if (!is.list(response)) {
          warn_request_issue(
            paste0("The Red List API returned an unexpected response for kingdom '", kingdom, "'.")
          )
          break
        }
        result <- response$assessments
        if (is.null(result)) {
          break
        }
        if (!is.data.frame(result)) {
          warn_request_issue(
            paste0("The Red List API returned assessments in an unexpected format for kingdom '", kingdom, "'.")
          )
          break
        }
        if (nrow(result) == 0L) {
          break
        }

        required.page.columns <- c(
          "sis_taxon_id", "assessment_id", "taxon_scientific_name",
          "red_list_category_code"
        )
        if (!all(required.page.columns %in% colnames(result))) {
          warn_request_issue(
            paste0("The Red List API returned incomplete assessment fields for kingdom '", kingdom, "'.")
          )
          break
        }

        result$kingdom <- kingdom
        kingdom_results[[length(kingdom_results) + 1L]] <- result
        if (is.null(limit)) {
          break
        }

        remaining <- remaining - nrow(result)
        if (remaining <= 0) {
          break
        }
        page <- page + 1L
      }

      if (!is.null(limit) && remaining <= 0) {
        break
      }
    }

    if (length(kingdom_results) == 0L) {
      warn_request_issue("The Red List API returned no kingdom assessments.")
      assessments <- data.frame(
        sis_taxon_id = numeric(),
        assessment_id = numeric(),
        taxon_scientific_name = character(),
        red_list_category_code = character(),
        kingdom = character(),
        stringsAsFactors = FALSE
      )
    } else {
      assessment.columns <- unique(unlist(lapply(kingdom_results, names), use.names = FALSE))
      kingdom_results <- lapply(kingdom_results, function(result) {
        missing.columns <- setdiff(assessment.columns, names(result))
        for (column in missing.columns) {
          result[[column]] <- NA
        }
        result[, assessment.columns, drop = FALSE]
      })
      assessments <- do.call(rbind, kingdom_results)
    }
    if (!is.null(limit) && nrow(assessments) > limit) {
      assessments <- assessments[seq_len(limit), , drop = FALSE]
    }
    required_columns <- c(
      "sis_taxon_id",
      "assessment_id",
      "taxon_scientific_name",
      "red_list_category_code",
      "kingdom"
    )
    if (!all(required_columns %in% colnames(assessments))) {
      warn_request_issue("The Red List API returned assessments in an unexpected format.")
      assessments <- data.frame(
        sis_taxon_id = numeric(),
        assessment_id = numeric(),
        taxon_scientific_name = character(),
        red_list_category_code = character(),
        kingdom = character(),
        stringsAsFactors = FALSE
      )
    }

    species_df <- data.frame(
      taxonid = assessments$sis_taxon_id,
      assessment_id = assessments$assessment_id,
      kingdom = assessments$kingdom,
      binomial = assessments$taxon_scientific_name,
      category = assessments$red_list_category_code,
      stringsAsFactors = FALSE
    )
    optional.taxonomic.columns <- c(
      "phylum", "class", "order", "family", "genus", "infra_rank", "infra_name"
    )
    for (column in intersect(optional.taxonomic.columns, colnames(assessments))) {
      species_df[[column]] <- assessments[[column]]
    }

    if (retain.taxonomic.info == "some") {
      taxonomic.columns <- c("taxonid", "kingdom", "class", "binomial")
    } else if (retain.taxonomic.info == "none") {
      taxonomic.columns <- c("taxonid", "binomial")
    } else {
      missing.taxonomic.columns <- setdiff(
        optional.taxonomic.columns,
        colnames(species_df)
      )
      if (length(missing.taxonomic.columns) > 0L) {
        for (column in missing.taxonomic.columns) {
          species_df[[column]] <- rep(NA_character_, nrow(species_df))
        }
        assessment_ids <- suppressWarnings(as.numeric(as.character(species_df$assessment_id)))
        valid.ids <- !is.na(assessment_ids) & is.finite(assessment_ids) &
          assessment_ids > 0 & assessment_ids == floor(assessment_ids)
        if (any(!valid.ids)) {
          invalid.rows <- which(!valid.ids)
          warn_request_issue(
            paste0(
              "The Red List API returned invalid assessment IDs for taxonomy lookup on ",
              length(invalid.rows), " row(s); taxonomy will remain missing for those rows."
            )
          )
        }

        valid.rows <- which(valid.ids)
        valid.assessment.ids <- assessment_ids[valid.ids]
        taxonomic.field.map <- c(
          phylum = "phylum_name",
          class = "class_name",
          order = "order_name",
          family = "family_name",
          genus = "genus_name",
          infra_rank = "infra_rank",
          infra_name = "infra_name"
        )
        if (length(valid.assessment.ids) > 0L) {
          taxonomy.request.failed <- FALSE
          taxonomic.assessments <- tryCatch(
            rredlist::rl_assessment_list(
              ids = valid.assessment.ids,
              key = key,
              wait_time = wait_time,
              quiet = TRUE
            ),
            error = function(err) {
              taxonomy.request.failed <<- TRUE
              warn_request_issue("Unable to retrieve full assessment details for taxonomy:", err)
              NULL
            }
          )

          if (!taxonomy.request.failed &&
              (is.null(taxonomic.assessments) || !is.list(taxonomic.assessments) ||
               is.data.frame(taxonomic.assessments))) {
            warn_request_issue(
              "The Red List API returned taxonomic assessments in an unexpected format."
            )
          } else if (!taxonomy.request.failed) {
            if (length(taxonomic.assessments) != length(valid.assessment.ids)) {
              warn_request_issue(
                paste0(
                  "The Red List API returned ", length(taxonomic.assessments),
                  " taxonomic assessment(s) for ", length(valid.assessment.ids),
                  " requested ID(s); unmatched taxonomy will remain missing."
                )
              )
            }
            available.lookups <- min(length(taxonomic.assessments), length(valid.assessment.ids))
            for (lookup in seq_len(available.lookups)) {
              row <- valid.rows[[lookup]]
              assessment <- taxonomic.assessments[[lookup]]
              taxon <- if (is.list(assessment)) assessment$taxon else NULL
              if (is.null(taxon) || !is.list(taxon) || is.data.frame(taxon)) {
                warn_request_issue(
                  paste0(
                    "The Red List API returned no taxonomic details for assessment ID ",
                    valid.assessment.ids[[lookup]], "."
                  )
                )
                next
              }
              for (column in missing.taxonomic.columns) {
                species_df[[column]][row] <- as.character(
                  .rl_assessment_field_value(taxon[[taxonomic.field.map[[column]]]])
                )
              }
            }
          }
        }
      }
      taxonomic.columns <- c(
        "taxonid", "kingdom", "phylum", "class", "order", "family",
        "genus", "binomial", "infra_rank", "infra_name"
      )
    }

    retained.columns <- intersect(taxonomic.columns, colnames(species_df))
    if (retain.population) {
      if ("population" %in% colnames(assessments)) {
        species_df$population <- assessments$population
        retained.columns <- c(retained.columns, "population")
      } else {
        warning("Population information is not available in the Red List taxonomic summary.")
      }
    }
    if (retain.category) {
      retained.columns <- c(retained.columns, "category")
    }
    retained.columns <- c("taxonid", "assessment_id", setdiff(retained.columns, "taxonid"))
    species_df <- species_df[, retained.columns, drop = FALSE]

    return(species_df)
  }
