library(stringr)

# Load the classifier without downloading articles or writing the incident database.
script <- parse("R/03_verify_merge_label.R", encoding = "UTF-8")
classifier <- Filter(function(expr) {
  is.call(expr) && identical(expr[[1L]], quote(`<-`)) &&
    identical(expr[[2L]], quote(classify_segment))
}, as.list(script))
stopifnot(length(classifier) == 1L)
eval(classifier[[1L]])

stopifnot(
  classify_segment("A report on satellite research", "Unknown") == "Space Segment",
  classify_segment("The ground station exposed a network port", "Unknown") == "Ground Segment",
  classify_segment("A vessel lost its satellite signal near a seaport", "Unknown") == "Maritime Segment",
  classify_segment("GPS interference affected ships at sea", "Unknown") == "Maritime Segment"
)
