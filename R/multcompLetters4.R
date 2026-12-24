"multcompLetters4" <- 
function (object, comp, ...) {
    #Extract needed data from object
    formula <- terms(object)
    Terms <- colnames(attr(terms(object), "factors"))
    data <- model.frame(object)
    fm <- as.character(formula)
    fm <- fm[-1]
    if(is.character(comp) | is.symbol(comp)) {
      comp <- match.fun(comp)
      comp <- comp(object)
    }
    comp <- extract_p(comp)
    ans <- list()
    for (term in Terms) {
      if (is.list(comp) && term %in% names(comp) && !is.null(comp[[term]])) {
        ans[[term]] <- list(
          formula = formula(paste(fm[1], "~", term)),
          p = comp[[term]]
        )
      }
    }
    if (length(ans) == 0L) {
      stop("no element of 'comp' is named after a model term (",
           paste(Terms, collapse = ", "), ")", call. = FALSE)
    }
    lapply(ans, function(x) multcompLetters2(x$formula, x$p, data, ...))
}

