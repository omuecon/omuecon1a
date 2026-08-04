
read_config <- function(config) {
  the$cfg <- if (!is.null(config)) {
    yaml::read_yaml(config)
  } else if (file.exists("project.yml")) {
    yaml::read_yaml("project.yml")
  } else {
    NULL
  }

  # 旧形式: 一律定員は project.yml の slots: で指定されていた
  if (!is.null(the$cfg[["slots"]])) {
    warning("project.yml の slots: は使われなくなりました。",
            "定員は faculty.xlsx の定員列で指定してください。",
            call. = FALSE)
  }

  invisible(the$cfg)
}


