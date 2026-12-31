# Helpers specific to vijMulti. The ones shared with vijPlots are in utils.R

# Save columns in the data set, through the Output result and option called `name`
# columns: a matrix, or a list of vectors; only the first length(titles) ones are saved
# rowNums: row numbers of the values in the data set
# keys: identify the columns from one run to the next
vijSaveColumns = function(self, name, columns, rowNums, titles, description,
                          keys = seq_along(titles), measureType = "continuous") {
    output <- self$results[[name]]
    if (!self$options[[name]] || !output$isNotFilled())
        return()

    n <- length(titles)
    output$set(keys = keys, titles = titles, descriptions = rep(description, n),
               measureTypes = rep(measureType, n))
    output$setRowNums(rowNums)
    for (i in seq_len(n))
        output$setValues(index = i, if (is.matrix(columns)) unname(columns[, i]) else columns[[i]])
}
