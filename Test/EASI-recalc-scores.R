concerto$globals$easi <<- list(
    lib = lib
)


# participantIds <- c(1540, 1541, 1542, 1543, 1544)
participantIds <- c(1540)

for (participantId in participantIds) {
    tryCatch(
        {
            concerto.table.query("START TRANSACTION")
            concerto.log(
                concerto.table.query("SELECT CONNECTION_ID() AS connectionId"),
                "START TRANSACTION connection"
            )
            participant <- concerto.table.query(
                "SELECT * FROM EASI_participants
                WHERE id = '{{id}}'",
                list(id = participantId)
            )

            if (is.null(participant) || nrow(participant) == 0) {
                stop(paste("Unable to uniquely identify participant:", id))
            }

            concerto$globals$easi$lib$recalculateParticipantScores(participant)
            concerto.log("Recalculation completed")

            concerto.log("About to COMMIT")
            concerto.log(
                concerto.table.query("SELECT CONNECTION_ID() AS connectionId"),
                "COMMIT connection"
            )
            concerto.table.query("COMMIT")
            concerto.log("COMMIT completed")
        },
        error = function(e) {
            errorMessage <- conditionMessage(e)
            concerto.log(errorMessage, "my life is ruined")
            concerto.log(
                paste(deparse(conditionCall(e)), collapse = "\n"),
                "Failing function call"
            )
            concerto.table.query("ROLLBACK")
        }
    )
}
