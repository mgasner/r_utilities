library(testthat)

root <- normalizePath(file.path(dirname(sys.frame(1)$ofile), ".."))

source(file.path(root, "knn.R"))
source(file.path(root, "memoize.R"))
source(file.path(root, "time.series.R"))
source(file.path(root, "random.R"))
source(file.path(root, "movie.R"))
source(file.path(root, "plot.predictions.R"))

test_dir(file.path(root, "tests"), reporter = "summary")
