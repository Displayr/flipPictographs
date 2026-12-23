# Read a value from the JSON config of a pictograph widget.
numImages <- function(widget) as.numeric(sub('.*"numImages":([0-9.]+).*', "\\1", widget$x))
proportion <- function(widget) as.numeric(sub('.*"proportion":([0-9.]+).*', "\\1", widget$x))
