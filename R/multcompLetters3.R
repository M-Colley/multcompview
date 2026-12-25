"multcompLetters3" <- 
function (z, y , x, data, ...) {
  #Keep the rows and levels with an observed response
  data <- as.data.frame(data)
  data <- droplevels(data[!is.na(data[, y]), ])
  y.z  <- tapply(data[, y], data[, z], 
    function(x) do.call(mean, list(x=x)))
  oz <- order(y.z, decreasing= T )
  #This is to handle interactions
  if (length(z > 1)) {
    Lvls <- levels(interaction(data[, z], sep = ":"))[oz]
  } else {
    Lvls <- levels(data[, z])[oz]
  }
  value <- vec2mat(x)
  value <- value[Lvls, Lvls]
  multcompLetters(value, ...)
}