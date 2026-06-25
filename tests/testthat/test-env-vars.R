# Tests for env var fallback feature.
# Precedence: CLI > env var > default.
# Default env var name: RAPP_<OPTION> (uppercase, dashes -> underscores).
# Annotation override: #| env_var: CUSTOM_NAME

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

app_env <- function(lines, args = character()) {
  app_path <- local_rapp_app(lines)
  capture_app_env(app_path, args)
}

# ---------------------------------------------------------------------------
# Unset env var falls back to default
# ---------------------------------------------------------------------------

test_that("unset env var uses default value", {
  withr::local_envvar(list(RAPP_NAME = NA_character_))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    'name <- "world"'
  ))
  expect_identical(env$name, "world")
})

# ---------------------------------------------------------------------------
# Precedence: CLI > env var > default
# ---------------------------------------------------------------------------

test_that("env var overrides default", {
  withr::local_envvar(list(RAPP_NAME = "from_env"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    'name <- "default_val"'
  ))
  expect_identical(env$name, "from_env")
})

test_that("CLI value overrides env var", {
  withr::local_envvar(list(RAPP_NAME = "from_env"))
  env <- app_env(
    c(
      "#!/usr/bin/env Rapp",
      'name <- "default_val"'
    ),
    args = c("--name", "from_cli")
  )
  expect_identical(env$name, "from_cli")
})

# ---------------------------------------------------------------------------
# Type coercion
# ---------------------------------------------------------------------------

test_that("string env var coerces correctly", {
  withr::local_envvar(list(RAPP_LABEL = "hello"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    'label <- "default"'
  ))
  expect_identical(env$label, "hello")
})

test_that("bool env var coerces correctly", {
  withr::local_envvar(list(RAPP_VERBOSE = "true"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "verbose <- FALSE"
  ))
  expect_identical(env$verbose, TRUE)
})

test_that("integer env var coerces correctly", {
  withr::local_envvar(list(RAPP_COUNT = "42"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "count <- 1L"
  ))
  expect_identical(env$count, 42L)
})

test_that("float env var coerces correctly", {
  withr::local_envvar(list(RAPP_RATE = "3.14"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "rate <- 1.0"
  ))
  expect_equal(env$rate, 3.14)
})

test_that("float env var accepts integer input (coerced to double)", {
  withr::local_envvar(list(RAPP_RATE = "5"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "rate <- 1.0"
  ))
  expect_identical(typeof(env$rate), "double")
  expect_equal(env$rate, 5.0)
})

test_that("any env var coerces via YAML with raw string fallback", {
  withr::local_envvar(list(RAPP_ITEMS = "hello"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "items <- list()"
  ))
  # list() default has action=append; env var appends one element -> list("hello")
  expect_identical(env$items, list("hello"))
})

# ---------------------------------------------------------------------------
# Type mismatch errors name the env var, not the CLI flag
# ---------------------------------------------------------------------------

test_that("integer type mismatch error names the env var", {
  withr::local_envvar(list(RAPP_COUNT = "not_a_number"))
  expect_error(
    app_env(c(
      "#!/usr/bin/env Rapp",
      "count <- 1L"
    )),
    regexp = "RAPP_COUNT",
    fixed = TRUE
  )
})

test_that("float type mismatch error names the env var", {
  withr::local_envvar(list(RAPP_RATE = "bad"))
  expect_error(
    app_env(c(
      "#!/usr/bin/env Rapp",
      "rate <- 1.0"
    )),
    regexp = "RAPP_RATE",
    fixed = TRUE
  )
})

test_that("annotation env_var mismatch error names the custom env var", {
  withr::local_envvar(list(MY_COUNT = "oops"))
  expect_error(
    app_env(c(
      "#!/usr/bin/env Rapp",
      "#| env_var: MY_COUNT",
      "count <- 1L"
    )),
    regexp = "MY_COUNT",
    fixed = TRUE
  )
})

test_that("CLI type mismatch error still names the flag", {
  expect_error(
    app_env(
      c(
        "#!/usr/bin/env Rapp",
        "count <- 1L"
      ),
      args = c("--count", "bad")
    ),
    regexp = "--count",
    fixed = TRUE
  )
})

test_that("coerce_opt_value internal guard fires when source=env but env_name missing", {
  spec <- list(val_type = "integer", action = "replace")
  expect_error(
    Rapp:::coerce_opt_value("1", spec, "count", source = "env", env_name = NULL),
    regexp = "Internal error",
    fixed = TRUE
  )
})

# ---------------------------------------------------------------------------
# Bool alias normalization
# ---------------------------------------------------------------------------

test_that("bool aliases: true/1/yes/on all set TRUE", {
  for (alias in c("true", "True", "TRUE", "1", "yes", "Yes", "YES", "on", "On", "ON")) {
    withr::local_envvar(list(RAPP_FLAG = alias))
    env <- app_env(c(
      "#!/usr/bin/env Rapp",
      "flag <- FALSE"
    ))
    expect_identical(env$flag, TRUE, label = paste0("alias=", alias))
  }
})

test_that("bool aliases: false/0/no/off all set FALSE", {
  for (alias in c("false", "False", "FALSE", "0", "no", "No", "NO", "off", "Off", "OFF")) {
    withr::local_envvar(list(RAPP_FLAG = alias))
    env <- app_env(c(
      "#!/usr/bin/env Rapp",
      "flag <- TRUE"
    ))
    expect_identical(env$flag, FALSE, label = paste0("alias=", alias))
  }
})

# ---------------------------------------------------------------------------
# Switch (logical scalar default) — distinct from bool option:
# switch arg_type means bare --flag sets TRUE; env var path tested here.
# ---------------------------------------------------------------------------

test_that("switch env var sets FALSE (overrides TRUE default)", {
  withr::local_envvar(list(RAPP_VERBOSE = "false"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "verbose <- TRUE"
  ))
  expect_identical(env$verbose, FALSE)
})

# ---------------------------------------------------------------------------
# Append action (c() / list() defaults)
# ---------------------------------------------------------------------------

test_that("env var for c() default appends one element", {
  withr::local_envvar(list(RAPP_PATTERNS = "foo"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "patterns <- c()"
  ))
  expect_identical(env$patterns, "foo")
})

test_that("env var for list() default appends one element", {
  withr::local_envvar(list(RAPP_ITEMS = "bar"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "items <- list()"
  ))
  # list() default has action=append; env var appends one element -> list("bar")
  expect_identical(env$items, list("bar"))
})

# ---------------------------------------------------------------------------
# Annotation override: #| env_var: CUSTOM_NAME
# ---------------------------------------------------------------------------

test_that("annotation env_var overrides default RAPP_ prefix", {
  withr::local_envvar(list(
    MY_CUSTOM_VAR = "from_custom",
    RAPP_OUTPUT = NA_character_
  ))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "#| env_var: MY_CUSTOM_VAR",
    'output <- "default"'
  ))
  expect_identical(env$output, "from_custom")
})

test_that("annotation env-var (dash form) also works via normalize_anno_keys", {
  withr::local_envvar(list(
    MY_DASH_VAR = "dash_val",
    RAPP_OUTPUT = NA_character_
  ))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "#| env-var: MY_DASH_VAR",
    'output <- "default"'
  ))
  expect_identical(env$output, "dash_val")
})

test_that("RAPP_ default not used when annotation env_var set but unset", {
  withr::local_envvar(list(
    MY_CUSTOM_VAR = NA_character_,
    RAPP_OUTPUT = "should_not_use"
  ))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "#| env_var: MY_CUSTOM_VAR",
    'output <- "default"'
  ))
  expect_identical(env$output, "default")
})

# ---------------------------------------------------------------------------
# Default prefix is always RAPP_ (not derived from launcher name)
# ---------------------------------------------------------------------------

test_that("default env var prefix is always RAPP_", {
  withr::local_envvar(list(
    RAPP_OPTION = "rapp_val",
    MYAPP_OPTION = "myapp_val"
  ))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "#| launcher:",
    "#|   name: myapp",
    'option <- "default"'
  ))
  expect_identical(env$option, "rapp_val")
})

# ---------------------------------------------------------------------------
# Dashes in option names -> underscores in env var
# ---------------------------------------------------------------------------

test_that("option with dashes maps to RAPP_DRY_RUN env var", {
  withr::local_envvar(list(RAPP_DRY_RUN = "true"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    "dry_run <- FALSE"
  ))
  expect_identical(env$dry_run, TRUE)
})

# ---------------------------------------------------------------------------
# Command-scoped options
# ---------------------------------------------------------------------------

test_that("command-scoped option uses env var when CLI not provided", {
  withr::local_envvar(list(RAPP_FORMAT = "json"))
  env <- app_env(
    c(
      "#!/usr/bin/env Rapp",
      "#| required: false",
      'switch(cmd <- "",',
      "  export = {",
      '    format <- "csv"',
      "  }",
      ")"
    ),
    args = "export"
  )
  expect_identical(env$format, "json")
})

test_that("CLI overrides env var for command-scoped option", {
  withr::local_envvar(list(RAPP_FORMAT = "json"))
  env <- app_env(
    c(
      "#!/usr/bin/env Rapp",
      "#| required: false",
      'switch(cmd <- "",',
      "  export = {",
      '    format <- "csv"',
      "  }",
      ")"
    ),
    args = c("export", "--format", "xml")
  )
  expect_identical(env$format, "xml")
})

# ---------------------------------------------------------------------------
# Empty string env var
# ---------------------------------------------------------------------------

test_that("string option accepts empty string env var", {
  withr::local_envvar(list(RAPP_NAME = ""))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    'name <- "default"'
  ))
  expect_identical(env$name, "")
})

test_that("integer option with empty env var errors and names the env var", {
  withr::local_envvar(list(RAPP_COUNT = ""))
  expect_error(
    app_env(c(
      "#!/usr/bin/env Rapp",
      "count <- 1L"
    )),
    regexp = "RAPP_COUNT",
    fixed = TRUE
  )
})

# ---------------------------------------------------------------------------
# Non-scalar env_var annotation guard
# ---------------------------------------------------------------------------

test_that("vector env_var annotation errors with clear message", {
  expect_error(
    app_env(c(
      "#!/usr/bin/env Rapp",
      "#| env_var: [A, B]",
      'name <- "default"'
    )),
    regexp = "env_var",
    fixed = TRUE
  )
})

# ---------------------------------------------------------------------------
# Two env var options set simultaneously
# ---------------------------------------------------------------------------

test_that("two env var options set simultaneously both apply", {
  withr::local_envvar(list(RAPP_HOST = "myhost", RAPP_PORT = "9000"))
  env <- app_env(c(
    "#!/usr/bin/env Rapp",
    'host <- "localhost"',
    "port <- 8080L"
  ))
  expect_identical(env$host, "myhost")
  expect_identical(env$port, 9000L)
})
