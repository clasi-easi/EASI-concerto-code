transColumnCache <- list()
translationCache <- list()
testsCache <- NULL
translationDictionaryCache <- NULL

getTableColumns <- function(table) {
  if (is.null(transColumnCache[[table]])) {
    cols <- concerto.table.query(
      "SHOW COLUMNS FROM `{{table}}`",
      list(table = table)
    )
    transColumnCache[[table]] <<- cols$Field
  }
  transColumnCache[[table]]
}

getTranslationDictionary <- function() {
  if (is.null(translationDictionaryCache)) {
    translationDictionaryCache <<- concerto.table.query(
      "SELECT * FROM EASI_translation_dictionary"
    )
  }
  translationDictionaryCache
}

getTests <- function() {
  if (is.null(testsCache)) {
    testsCache <<- concerto.table.query(
      "
    SELECT
    *
    FROM EASI_tests ORDER BY orderIndex ASC"
    )
  }
  testsCache
}

isValid <- function(value) {
  !is.null(value) &&
    length(value) > 0 &&
    !is.na(value) &&
    value != ""
}

getParticipantMonths <- function(dateOfBirth, assessmentDate) {
  days <- as.numeric(difftime(
    as.POSIXct(assessmentDate, tz = "UTC"),
    as.POSIXct(dateOfBirth, tz = "UTC")
  ))
  round(days / 30.4375)
}

getAgeYears <- function(dateOfBirth, assessmentDate) {
  dateOfBirth <- as.Date(dateOfBirth)
  assessmentDate <- as.Date(assessmentDate)
  age <- round(
    as.numeric(assessmentDate - dateOfBirth) / 365.25,
    3
  )
  age
}

getSettings <- function(test, participantId, participantMonths, ageInYears) {
  settings <- list(
    itemsperpage = test$itemsPerPage,
    scoringalgo = test$scoringAlgo,
    itemselectionalgo = test$itemSelectionAlgo,
    stopalgo = test$stopAlgo,
    cangoback = test$canGoBack,
    participantId = participantId,
    childsAge = ageInYears
  )

  settingsTable <- paste0(test$code, "_settings")
  extraSettings <- concerto.table.query(
    "
    SELECT * FROM {{settingsTable}}
    WHERE (minParticipantMonths<='{{months}}' OR minParticipantMonths IS NULL) AND
    (maxParticipantMonths>='{{months}}' OR maxParticipantMonths IS NULL)",
    list(settingsTable = settingsTable, months = participantMonths)
  )

  for (i in seq_len(nrow(extraSettings))) {
    extraSetting <- as.list(extraSettings[i, ])
    settings[[tolower(extraSetting$name)]] <- extraSetting$value
  }
  if (isValid(test$scoringAlgo) && ((test$scoringAlgo == "new") || (test$scoringAlgo == "VN"))) {
    settingsTableNew <- paste0(test$code, "_settings_new")
    extraSettingsNew <- concerto.table.query(
      "SELECT * FROM {{settingsTableNew}}",
      list(settingsTableNew = settingsTableNew)
    )
    settings$scoreSettings <- list()

    for (i in seq_len(nrow(extraSettingsNew))) {
      row <- as.list(extraSettingsNew[i, ])
      row$id <- NULL
      names(row) <- tolower(names(row))
      settings$scoreSettings[[i]] <- row
    }
  }
  settings
}

getAgeFilteredItems <- function(childsAge, items) {

  maximumAges <- items$maximumAge[!is.na(items$maximumAge)]

  if (length(maximumAges) > 0 &&
      childsAge > max(maximumAges)) {
    return(list(
      selectedItems = items,
      ageExcludedItemIds = items$id[FALSE]
    ))
  }

  isAgeApplicable <-
    (is.na(items$minimumAge) | items$minimumAge <= childsAge) &
    (is.na(items$maximumAge) | items$maximumAge >= childsAge)

  list(
    selectedItems = items[isAgeApplicable, , drop = FALSE],
    ageExcludedItemIds = items$id[!isAgeApplicable]
  )
}

recalculateParticipantScores <- function(participant) {
  tests <- getTests()
  compositesToRecalculate <- list()

  for (i in seq_len(nrow(tests))) {
    test <- tests[i, ]
    if (is.null(test$scoringAlgo) || is.na(test$scoringAlgo)) {
      next
    }
    testCode <- test$code
    scoringAlgo <- test$scoringAlgo

    if (testCode != "OMPR") {
      next
    }
    if (is.na(testCode) || testCode == "") {
      next
    }
    sessionTable <- paste0(testCode, "_sessions")
    responseTable <- paste0(testCode, "_responses")
    itemsTable <- paste0(testCode, "_items")

    # get sessions for these participants
    sessions <- concerto.table.query(
      paste0(
        "SELECT * FROM ",
        sessionTable,
        " WHERE participant_id='{{id}}' and status = '2'"
      ),
      list(id = participant$id)
    )
    # No completed sessions for this test — move to next test
    if (is.null(sessions) || nrow(sessions) == 0) {
      next
    }
    items <- concerto.table.query(
      paste0(
        "SELECT * FROM ",
        itemsTable,
        " WHERE enabled = 1 and excludeFromScoring = 0"
      )
    )

    for (i in seq_len(nrow(sessions))) {
      session <- sessions[i, ]

      # test has been administered, update this one
      ageInYears <- getAgeYears(participant$dateOfBirth, session$dateAssessment)
      participantMonths <- getParticipantMonths(
        participant$dateOfBirth,
        session$dateAssessment
      )
      concerto.table.query("UPDATE {{sessionTable}} SET participantMonths='{{participantMonths}}' WHERE id='{{id}}'", list(
        sessionTable = sessionTable,
        participantMonths = participantMonths,
        id = session$id
      ))
      settings <- getSettings(test, participant$id, participantMonths, ageInYears)
      if (isValid(test$compositeGroup)) {
        alreadyAdded <- any(vapply(
          compositesToRecalculate,
          function(x) {
            x$compositeGroup == test$compositeGroup &&
              x$testIteration == session$testIteration
          },
          logical(1)
        ))

        if (!alreadyAdded) {
          settings$sessionId <- session$id
          settings$discontinued <- session$discontinued
          settings$discontinueReason <- session$discontinueReason
          compositesToRecalculate[[length(compositesToRecalculate) + 1]] <- list(
            compositeGroup = test$compositeGroup,
            testIteration = session$testIteration,
            settings = settings
          )
        }
      }
      params <- list(
        sessionId = session$id
      )
      responses <- concerto.table.query(
        paste0(
          "SELECT * FROM ",
          responseTable,
          " WHERE session_id = {{sessionId}}"
        ),
        params
      )

      items$test <- testCode
      items$itemWeighting <- 1
      responses$test <- testCode

      concerto.log(
        jsonlite::toJSON(settings, pretty = TRUE, auto_unbox = TRUE)
      )
      scores <- list()
      hasCompleteResponses <- all(items$id %in% responses$item_id) && !any(responses$skipped == 1, na.rm = TRUE)
      #if (test$allowIncomplete || hasCompleteResponses) {
        scores <- calcScores(responses, items, settings)
      #} else {
      #  concerto.log("test doesnt allow incomplete and dont have complete responses")
      #}
      if (is.null(scores)) {
        concerto.log("No scores returned from scoring module")
      }
      updateScoreTable(testCode, session$id, participant$id, scores)
    }
  }

  compositesToRecalculate <- unique(compositesToRecalculate)
  if (length(compositesToRecalculate) > 0) {
    for (composite in compositesToRecalculate) {
      if (composite$compositeGroup == "PRAXIS") {
        composite$settings$testIteration <- composite$testIteration
        scoringModuleName <- "EASI-scoring-composite"
        scoringResult <- concerto.test.run(scoringModuleName, list(
          settings = composite$settings,
          participant_id = participant$id,
          compositeGroup = composite$compositeGroup
        ))
      } else if (composite$compositeGroup == "REACTIVITY") {
        composite$settings$testCode <- NULL
        composite$settings$testIteration <- composite$testIteration
        scoringModuleName <- "EASI-scoring-reactivity"
        scoringResult <- concerto.test.run(scoringModuleName, list(
          settings = composite$settings,
          participant_id = participant$id
        ))
      }
    }
  }
}

calcScores <- function(responses, items, settings) {
  if (is.null(responses) || nrow(responses) == 0) {
    stop("calcScores: no responses found")
  }

  items$test <- test$code

  responses$test <- test$code
  if (is.null(items) || nrow(items) == 0) {
    stop("calcScores: no test items found")
  }
  if (is.null(items$itemWeighting)) {
    items$itemWeighting <- rep(1, nrow(items))
  }

  scoringModuleName <- paste0("EASI-scoring-", settings$scoringalgo)
  scoringResult <- concerto.test.run(scoringModuleName, list(
    items = items,
    responses = responses,
    settings = settings
  ))
  scoringResult$scores
}

updateScoreTable <- function(testCode, sessionId, participantId, scores) {
  scoresTable <- paste0(testCode, "_scores")
  concerto.table.query("DELETE FROM {{scoresTable}} WHERE session_id='{{session_id}}'", list(scoresTable = scoresTable, session_id = sessionId))

  if (is.list(scores) && length(scores) > 0) {
    insertSql <- concerto.table.insertParams("INSERT INTO {{scoresTable}} (session_id, name, value, timeCreated, participant_id) VALUES ", list(scoresTable = scoresTable))

    scoreValuesSqlArray <- NULL
    for (scoreName in names(scores)) {
      scoreValuesSql <- concerto.table.insertParams("('{{session_id}}', '{{name}}', IF('{{value}}'='', NULL, '{{value}}'), NOW(), '{{participant_id}}')", list(
        session_id = sessionId,
        name = scoreName,
        value = scores[[scoreName]],
        participant_id = participantId
      ))
      scoreValuesSqlArray <- c(scoreValuesSqlArray, scoreValuesSql)
    }
    insertSql <- paste0(insertSql, paste0(scoreValuesSqlArray, collapse = ","))
    concerto.table.query(insertSql)
    result <- concerto.table.query(
      "
    SELECT *
    FROM {{scoresTable}}
    WHERE session_id = '{{sessionId}}'",
      list(
        scoresTable = scoresTable,
        sessionId = sessionId
      )
    )

    concerto.log(result, "Scores immediately after INSERT")
  }
}

lib <- list(
  getParticipantMonths = getParticipantMonths,
  getSettings = getSettings,
  getAgeYears = getAgeYears,
  calcScores = calcScores,
  recalculateParticipantScores = recalculateParticipantScores,
  isValid = isValid,
  getAgeFilteredItems = getAgeFilteredItems,
  updateScoreTable = updateScoreTable,
  getTests = getTests,
  getPropName = function(trait, name, includeTraitInScoreName = FALSE) {
    if (isValid(trait) && includeTraitInScoreName) {
      paste0(trait, " - ", name)
    } else {
      name
    }
  },
  getScorableItems = function(responses, items, trait = NULL) {
    scoringResponses <- if (
      is.null(trait) ||
        length(trait) == 0 ||
        is.na(trait) ||
        !nzchar(trait)
    ) {
      responses
    } else {
      responses[responses$trait == trait, ]
    }

    scoreableItems <- items[
      is.na(items$excludeFromScoring) |
        items$excludeFromScoring != 1, ,
      drop = FALSE
    ]

    responseKeys <- paste(
      scoringResponses$test,
      scoringResponses$item_id
    )

    itemKeys <- paste(
      scoreableItems$test,
      scoreableItems$id
    )
    scoreableResponses <- scoringResponses[
      responseKeys %in% itemKeys &
        scoringResponses$scoreStatus %in% c("scored", "imputed"),
    ]
    scoreableResponses
  },
  translate = function(entryKey, languageCode) {
    if (is.null(languageCode) || languageCode == "") {
      languageCode <- "en"
    }

    dict <- getTranslationDictionary()

    if (!(languageCode %in% names(dict))) {
      languageCode <- "en"
    }

    row <- dict[dict$entryKey == entryKey, ]

    if (nrow(row) == 0) {
      return(entryKey)
    }

    translation <- row[[languageCode]]

    if (is.null(translation) || is.na(translation) || translation == "") {
      translation <- row[["en"]]
    }

    if (is.null(translation) || is.na(translation) || translation == "") {
      entryKey
    } else {
      translation
    }
  },

  # translate data frame
  transDF = function(tdf, language, cols) {
    if (nrow(tdf) > 0) {
      for (col in cols) {
        transColName <- paste0(col, "_trans")
        tdf[, transColName] <- NA
      }

      for (i in seq_len(nrow(tdf))) {
        row <- tdf[i, ]
        for (col in cols) {
          langColName <- paste0(col, "_", language)
          transColName <- paste0(col, "_trans")
          langColValue <- row[[langColName]]
          if (!is.null(langColValue) && !is.na(langColValue)) {
            row[[transColName]] <- langColValue
          } else {
            row[[transColName]] <- row[[col]]
          }
        }

        tdf[i, ] <- data.frame(row)
      }
    }

    tdf
  },
  getTransCol = function(table, col, language) {
    tableCols <- getTableColumns(table)

    transColName <- paste0(col, "_", language)
    if (transColName %in% tableCols) {
      transColName
    } else {
      col
    }
  }
)
