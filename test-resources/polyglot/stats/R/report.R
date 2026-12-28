# Reports how much of a recording lies in one band.
library(ggplot2)

share <- function(power, name = NULL) {
  limits <- band_of(name %||% "alpha")
  inside <- power$hertz >= limits[1] & power$hertz < limits[2]
  sum(power$value[inside]) / sum(power$value)
}

shown <- function(power) ggplot(power, aes(hertz, value)) + geom_line()
