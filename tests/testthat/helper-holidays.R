# All exported functions of year only
holidays <- Filter(
  function(name) {
    f <- getExportedValue("calcal", name)
    is.function(f) && identical(sub("t_", "", names(formals(f))), "year")
  },
  getNamespaceExports("calcal")
)
