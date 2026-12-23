# All exported functions of year, ignoring any method
holidays <- Filter(
  function(name) {
    f <- getExportedValue("calcal", name)
    is.function(f) &&
      identical(sub("t_", "", setdiff(names(formals(f)), "method")), "year")
  },
  getNamespaceExports("calcal")
)
