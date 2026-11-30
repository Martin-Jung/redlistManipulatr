#' Fetch Red List habitat and elevation data in parallel
#' @description Internal helper for the parallel path in \code{RL_fetch()}.
#' @author Matt Lewis, \email{matthewlewis896@@gmail.com} and Martin Jung
#' @keywords internal
#'
#' @param x Vector of species names or IUCN assessment IDs.
#' @param query Lookup type: \code{"name"} for species names or \code{"ID"} for IUCN assessment IDs.
#' @param key IUCN Red List API key, normally supplied by \code{RL_fetch()}.
#' @param sleep_dur Number of seconds to wait between API calls.
#' @param subset Proportion of \code{x} to process, from 0 to 1.
#' @param num.cores Number of cores to use.
#' @param verbose Progress reporting level: \code{0} for none, \code{1} for a progress bar, or \code{2} for one line per completed record.
#'
#' @return A wide-format \code{data.frame} with one row per species-season combination.

fetch_par <-
  function(x,
           key = Sys.getenv("IUCN_REDLIST_KEY"),
           query,
           subset,
           sleep_dur,
           num.cores,
           verbose) {


    if (verbose == 2){
      progress <-
        function(n)
          cat(sprintf("task %d is complete\n", n))#print when each row is complete
      opts <- list(progress = progress)
    } else if (verbose == 1){
      pb <- utils::txtProgressBar(style = 3, max = length(subset))
      progress <- function(n) utils::setTxtProgressBar(pb, n)
      opts <- list(progress = progress)
    }else{
      opts <- NULL
    }

    cols_to_check <-
      hab_col_positions() |>
      unlist() |>
      sort()

    invisible(
      lapply(
        c("parallel", "snow", "doSNOW"),
        packTest
      )
    )

    cl <-
      snow::makeCluster(
        num.cores,
        outfile = ""
      )
    doSNOW::registerDoSNOW(cl)
    on.exit(snow::stopCluster(cl))

    temp_df <- wideform()
    seasons <- redlistManipulatr::seasons
    suitability <- redlistManipulatr::suitability
    major_importance <- redlistManipulatr::major_importance

    ret <- foreach::foreach (
      i = subset,
      .combine = rbind,
      .options.snow = opts,
      .packages = c("rredlist", "redlistManipulatr")
    ) %dopar% {
      #Let's see how many of 5 seasons we can fill - output df in the form we want
      df <- temp_df
      #what species we after
      species <- as.character(x[i])
      #trying with an error phase if needed
      df <- tryCatch({
        assessment <- redlistManipulatr:::.rl_assessment_for_query(species, query, key)
        habs <- list(result = assessment$habitats)
        if (is.data.frame(habs$result) && "majorImportance" %in% names(habs$result)) {
          habs$result$majorimportance <- habs$result$majorImportance
        }
        if(length(habs$result)>0){

          habs$result$season <- tolower(as.character(habs$result$season))
          habs$result$season[habs$result$season %in% c("unknown", "seasonal occurrence unknown")] <- "seasonal occurrence uncertain"

          habs$result$suitability <- tolower(as.character(habs$result$suitability))

          habs$result$season[is.na(habs$result$season)] = 999
          habs$result$suitability[is.na(habs$result$suitability)] = 999

          #reformatting season
          for(j in 1:length(habs$result$season)){
            season_code <-
              seasons$Code[tolower(seasons$Seasonality) == tolower(habs$result$season[j])]

            if(any(is.na(season_code))){
              next()
            }else if(length(season_code) == 0L){
              next()
            }else{
              habs$result$season[j] <- season_code
            }

          }

          #reformatting suitability
          for(j in 1:length(habs$result$suitability)){
            suit_code <-
              suitability$Code[tolower(suitability$Name) == tolower(habs$result$suitability[j])]

            if(any(is.na(suit_code))){
              next()
            }else if(length(suit_code) == 0L){
              next()
            }else{
              habs$result$suitability[j] <- suit_code
            }

          }

          for (j in 1:nrow(habs$result)){
            mi_code <-
              major_importance$Code[tolower(major_importance$Major_Importance) == tolower(habs$result$majorimportance[j])][1] # [1] deals with NA
            if(is.na(mi_code)){
              habs$result$majorimportance[j] <- major_importance$Code[is.na(major_importance$Major_Importance)]
            }else{
              habs$result$majorimportance[j] <- mi_code
            }
            habs$result$suitability[j] <-
              paste0(
                habs$result$suitability[j],
                habs$result$majorimportance[j]
              )
          }

          habs$result <-
            habs$result[order(habs$result$season), ]

          #adding habitat suitability values to relevant columns
          for (j in 1:length(unique(habs$result$season))) {
            this.season <- as.numeric(as.character(unique(habs$result$season)[j]))
            df[j, 2] = this.season
            temp <-
              habs$result[which(as.numeric(as.character(habs$result$season)) ==
                                  this.season), ]
            for (k in 1:nrow(temp)) {
              hab_column <-
                paste("iucn", paste(unlist(
                  strsplit(temp$code[k], split = "[_.]")
                ), collapse = "_"), sep = "_")
              df[j, hab_column] = temp$suitability[k]
            }
          }
        }else{
          df<-df[1,]
          df[,2]=999
          df[,cols_to_check] <-
            66
        }

        #and now the rest
        #brief sleep
        Sys.sleep(sample(stats::rnorm(100, sleep_dur, 0.1), 1))
        taxon <- assessment$taxon
        supplementary_info <- assessment$supplementary_info
        df$iucn_id <- redlistManipulatr:::.rl_assessment_taxon_id(assessment)
        df$kingdom <- as.character(redlistManipulatr:::.rl_assessment_field_value(taxon$kingdom_name))
        df$class <- as.character(redlistManipulatr:::.rl_assessment_field_value(taxon$class_name))
        df$binomial <- redlistManipulatr:::.rl_assessment_taxon_name(assessment)
        df$min_alt <- as.numeric(redlistManipulatr:::.rl_assessment_field_value(
          supplementary_info$lower_elevation_limit,
          default = NA_real_
        ))
        df$max_alt <- as.numeric(redlistManipulatr:::.rl_assessment_field_value(
          supplementary_info$upper_elevation_limit,
          default = NA_real_
        ))
        df$iucn_category <- as.character(redlistManipulatr:::.rl_assessment_field_value(
          assessment$red_list_category$code
        ))
        #if NA lets make it clear that's because of a lack of data
        if (is.na(df$min_alt[1])) {
          df$min_alt = -99999
        }
        if (is.na(df$max_alt[1])) {
          df$max_alt = 99999
        }
        #to stop the redlist api getting annoyed
        df <- df[which(!is.na(df$season)),, drop = F]
        df <- df
      },
      error = function(err) {
        lookup.label <- if (query == "name") {
          paste0("species '", species, "'")
        } else {
          paste0("assessment ID '", species, "'")
        }
        warning(
          paste0(
            "Unable to retrieve or process habitat data for ", lookup.label, ": ",
            conditionMessage(err),
            ". Returning missing habitat and elevation values for this record."
          ),
          call. = FALSE
        )
        df<-df[1,]
        #but if this fails then just fill all the hab columns with 6s
        df[,which(colnames(df) == "iucn_1_1"):length(df)] <-
          66
        if (query == "name") {
          df$binomial <- species
        } else if (query == "ID") {
          df$iucn_id <- NA_real_
        }
        df$min_alt=-99999
        df$max_alt=99999
        df[,2]=999
        df <- df
      })
      Sys.sleep(sample(stats::rnorm(100, sleep_dur, 0.1), 1))
      df
    }
    df <- do.call("cbind", ret)
    return(df)
  }
