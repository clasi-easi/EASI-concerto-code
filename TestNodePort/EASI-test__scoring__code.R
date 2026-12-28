concerto.log("hi from EASI-test__scoring__code.R")

runPraxisCompositeScoring <- function(settings, participant_id) {
  scoringModuleName <- "EASI-scoring-composite"
  scoringResult <- concerto.test.run(scoringModuleName, list(
    settings = settings,
    participant_id = participant_id
  ))
}

# updated discontinue/discontinueReason for the current test
runReactivityCompositeScoring <- function(settings, participant_id) {
  scoringModuleName <- "EASI-scoring-reactivity"
  scoringResult <- concerto.test.run(scoringModuleName, list(
    settings = settings,
    participant_id = participant_id
  ))
}


getCompositeGroups <- function(compositeGroup) {
  if (is.null(compositeGroup) ||
    length(compositeGroup) == 0 ||
    is.na(compositeGroup) ||
    compositeGroup == "") {
    return(character(0))
  }

  trimws(strsplit(compositeGroup, ",")[[1]])
}

items$test <- test$code
responses$test <- test$code

settings$testIteration <- session$testIteration
settings$testCode <- test$code
settings$sessionId <- session$id

hasCompleteResponses <- all(items$id %in% responses$item_id) &&
  !any(responses$skipped == 1, na.rm = TRUE)

scores <- list()

if (concerto$globals$easi$lib$isValid(settings$scoringalgo)) {
  if (test$allowIncomplete || hasCompleteResponses) {
    scores <- concerto$globals$easi$lib$calcScores(responses, items, settings)
  } else {
    concerto.log("Incomplete or skipped responses - removing existing scores")
  }
}
if (is.null(scores)) {
  concerto.log("No scores returned from scoring module")
}
concerto$globals$easi$lib$updateScoreTable(test$code, session$id, settings$participantId, scores)

compositeGroups <- getCompositeGroups(test$compositeGroup)

if ("PRAXIS" %in% compositeGroups) {
  # PRAXIS
  runPraxisCompositeScoring(settings, session$participant_id)
}

if ("REACTIVITY" %in% compositeGroups) {
  settings$discontinued <- testStatus$discontinued
  settings$discontinueReason <- testStatus$discontinueReason
  runReactivityCompositeScoring(settings, session$participant_id)
}
