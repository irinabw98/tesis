repo <- if (dir.exists("R")) "." else file.path("..", "..")
invisible(lapply(list.files(file.path(repo, "R"), pattern = "\\.R$", full.names = TRUE), source))
