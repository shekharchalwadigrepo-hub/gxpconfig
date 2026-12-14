#' Capture a locked LLM + R configuration snapshot
#'
#' Creates a configuration object that records model identity, generation
#' parameters, system prompt (optional), and a lightweight environment snapshot.
#' Intended for GxP evidence packages.
#'
#' @param provider Character. LLM provider or client (e.g. "ellmer", "openai").
#' @param model Character. Model name or identifier.
#' @param temperature Numeric. Generation temperature. Default 0 for reproducibility.
#' @param seed Integer or NULL. Optional random seed.
#' @param system_prompt Character or NULL. Optional system prompt (hashed and stored).
#' @param project Character or NULL. Optional project or study identifier.
#' @param user Character. User identifier. Defaults to `Sys.getenv("USER")`.
#' @param notes Character or NULL. Free-text notes about the intended use.
#'
#' @return An object of class `gxp_config`.
#' @importFrom rlang %||%
#' @importFrom stats setNames
#' @export
#' @examples
#' \dontrun{
#' cfg <- capture_config(
#'   provider = "ellmer",
#'   model = "claude-3-5-sonnet",
#'   temperature = 0,
#'   seed = 42,
#'   project = "STUDY-001"
#' )
#' }
capture_config <- function(
  provider,
  model,
  temperature = 0,
  seed = NULL,
  system_prompt = NULL,
  project = NULL,
  user = Sys.getenv("USER", unset = "unknown"),
  notes = NULL
) {
  if (missing(provider) || missing(model)) {
    cli::cli_abort("Both {.arg provider} and {.arg model} are required")
  }

  config_id <- paste0(
    format(Sys.time(), "%Y-%m-%d-%H-%M-%S"),
    "-",
    substr(digest::digest(paste(provider, model, Sys.time(), user), algo = "xxhash64"), 1, 8)
  )

  prompt_hash <- if (!is.null(system_prompt)) {
    digest::digest(system_prompt, algo = "sha256")
  } else {
    NULL
  }

  cfg <- list(
    config_id = config_id,
    created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    provider = as.character(provider),
    model = as.character(model),
    temperature = as.numeric(temperature),
    seed = seed,
    system_prompt_hash = prompt_hash,
    system_prompt_preview = if (!is.null(system_prompt)) substr(system_prompt, 1, 120) else NULL,
    project = project,
    user = user,
    notes = notes,
    r_version = R.version.string,
    environment = capture_environment_gxp()
  )

  structure(cfg, class = "gxp_config")
}

#' Capture environment information for a configuration certificate
#'
#' @return A list with R version, platform, and key package details.
#' @keywords internal
capture_environment_gxp <- function() {
  env <- list(
    r_version = R.version.string,
    platform = R.version$platform,
    os = Sys.info()[["sysname"]],
    captured_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )

  if (requireNamespace("renv", quietly = TRUE)) {
    try({
      if (file.exists("renv.lock")) {
        env$renv_lock_present <- TRUE
        env$renv_lock_hash <- digest::digest(file = "renv.lock", algo = "sha256")
      } else {
        env$renv_lock_present <- FALSE
      }
    }, silent = TRUE)
  } else {
    env$renv_lock_present <- FALSE
  }

  # Capture versions of important packages
  key_pkgs <- c(
    "ellmer", "auditllm", "clinChat", "gxpconfig",
    "renv", "jsonlite", "dplyr", "cli", "digest"
  )
  installed <- utils::installed.packages()
  present <- intersect(key_pkgs, rownames(installed))
  if (length(present) > 0) {
    env$key_packages <- stats::setNames(installed[present, "Version"], present)
  }

  # Also record a short sessionInfo summary
  si <- utils::sessionInfo()
  env$session_info_summary <- list(
    r_version = si$R.version$version.string,
    platform = si$platform,
    locale = si$locale,
    base_packages = si$basePkgs
  )

  env
}

#' Recommend or enforce safer generation settings
#'
#' Returns a list of recommended settings. If `enforce = TRUE` and the
#' supplied values differ, a warning is issued.
#'
#' @param temperature Numeric. Current temperature.
#' @param seed Integer or NULL. Current seed.
#' @param enforce Logical. If `TRUE`, warn when settings are not safe.
#'
#' @return A list with `temperature` and `seed` recommendations.
#' @export
enforce_safe_settings <- function(temperature = 0.7, seed = NULL, enforce = FALSE) {
  recommended <- list(
    temperature = 0,
    seed = if (is.null(seed)) 42L else as.integer(seed)
  )

  issues <- character()
  if (!isTRUE(all.equal(temperature, 0))) {
    issues <- c(issues, glue::glue("temperature is {temperature} (recommended 0)"))
  }
  if (is.null(seed)) {
    issues <- c(issues, "seed is not set (recommended for reproducibility)")
  }

  if (enforce && length(issues) > 0) {
    cli::cli_warn(c(
      "Configuration does not match recommended GxP settings:",
      setNames(issues, rep("!", length(issues)))
    ))
  }

  list(
    recommended = recommended,
    issues = issues,
    is_safe = length(issues) == 0
  )
}

#' Export a configuration certificate (JSON + Markdown)
#'
#' Writes a machine-readable JSON file and a human-readable Markdown certificate
#' suitable for inclusion in a validation or audit package.
#'
#' @param config A `gxp_config` object from [capture_config()].
#' @param dir Character. Directory in which to write the files.
#'   Defaults to `"gxpconfig"`.
#' @param study_id Character or NULL. Optional study identifier to include.
#'
#' @return Invisibly, a list with paths to the JSON and Markdown files.
#' @export
export_certificate <- function(config, dir = "gxpconfig", study_id = NULL) {
  if (!inherits(config, "gxp_config")) {
    cli::cli_abort("{.arg config} must be a {.cls gxp_config} object")
  }

  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  json_path <- file.path(dir, paste0(config$config_id, ".json"))
  md_path   <- file.path(dir, paste0(config$config_id, ".md"))

  jsonlite::write_json(unclass(config), json_path, pretty = TRUE, auto_unbox = TRUE)

  md <- c(
    "---",
    "title: LLM Configuration Certificate",
    glue::glue("config_id: {config$config_id}"),
    "---",
    "",
    "# LLM Configuration Certificate",
    "",
    "## 1. Identification",
    "",
    glue::glue("- **Config ID:** `{config$config_id}`"),
    glue::glue("- **Created:** {config$created_at}"),
    glue::glue("- **User:** {config$user}"),
    glue::glue("- **Project:** {rlang::`%||%`(config$project, 'N/A')}"),
    if (!is.null(study_id)) glue::glue("- **Study ID:** {study_id}") else NULL,
    "",
    "## 2. Model Configuration",
    "",
    glue::glue("- **Provider:** {config$provider}"),
    glue::glue("- **Model:** {config$model}"),
    glue::glue("- **Temperature:** {config$temperature}"),
    glue::glue("- **Seed:** {rlang::`%||%`(as.character(config$seed), 'not set')}"),
    if (!is.null(config$system_prompt_hash)) {
      glue::glue("- **System prompt SHA-256:** `{config$system_prompt_hash}`")
    } else {
      "- **System prompt:** not recorded"
    },
    "",
    "## 3. Environment",
    "",
    glue::glue("- R version: {config$r_version}"),
    glue::glue("- Platform: {config$environment$platform}"),
    glue::glue("- renv.lock present: {isTRUE(config$environment$renv_lock_present)}"),
    ""
  )

  if (!is.null(config$environment$key_packages)) {
    md <- c(md, "### Key packages", "")
    for (nm in names(config$environment$key_packages)) {
      md <- c(md, glue::glue("- {nm}: {config$environment$key_packages[[nm]]}"))
    }
    md <- c(md, "")
  }

  if (!is.null(config$notes)) {
    md <- c(md, "## 4. Notes", "", config$notes, "")
  }

  md <- c(
    md,
    "## Declaration",
    "",
    "This certificate was generated by the `gxpconfig` package to document the",
    "LLM configuration and R environment used for AI-assisted work.",
    "The human user remains accountable for any outputs derived from the model.",
    "",
    glue::glue("Generated: {format(Sys.time(), '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC')}")
  )

  writeLines(md, md_path)

  cli::cli_alert_success("Certificate written:")
  cli::cli_li("JSON: {.path {json_path}}")
  cli::cli_li("Markdown: {.path {md_path}}")

  invisible(list(json = json_path, markdown = md_path))
}

#' Print method for gxp_config objects
#'
#' @param x A `gxp_config` object.
#' @param ... Ignored.
#' @export
print.gxp_config <- function(x, ...) {
  cli::cli_h1("gxp_config")
  cli::cli_li("ID: {.val {x$config_id}}")
  cli::cli_li("Provider: {x$provider} / {x$model}")
  cli::cli_li("Temperature: {x$temperature}")
  cli::cli_li("Seed: {rlang::`%||%`(as.character(x$seed), 'not set')}")
  cli::cli_li("Project: {rlang::`%||%`(x$project, 'N/A')}")
  invisible(x)
}

#' Compare two configuration snapshots
#'
#' Highlights differences between two `gxp_config` objects.
#' Useful when checking whether a later run used the same locked settings.
#'
#' @param config1 A `gxp_config` object.
#' @param config2 A `gxp_config` object.
#'
#' @return A list with `identical` (logical) and `differences` (character vector).
#' @export
compare_configs <- function(config1, config2) {
  if (!inherits(config1, "gxp_config") || !inherits(config2, "gxp_config")) {
    cli::cli_abort("Both arguments must be {.cls gxp_config} objects")
  }

  fields <- c("provider", "model", "temperature", "seed", "system_prompt_hash")
  diffs <- character()

  for (f in fields) {
    v1 <- config1[[f]]
    v2 <- config2[[f]]
    if (!identical(v1, v2)) {
      diffs <- c(diffs, glue::glue("{f}: {rlang::`%||%`(as.character(v1), 'NULL')} vs {rlang::`%||%`(as.character(v2), 'NULL')}"))
    }
  }

  list(
    identical = length(diffs) == 0,
    differences = diffs
  )
}

#' Attach a configuration certificate to an auditllm session (optional)
#'
#' If the `auditllm` package is available, this writes the certificate
#' into the session directory for unified archiving.
#'
#' @param config A `gxp_config` object.
#' @param session An `audit_session` object from the auditllm package.
#'
#' @return Invisibly, the paths written (or `NULL` if auditllm is not available).
#' @export
attach_to_audit_session <- function(config, session) {
  if (!requireNamespace("auditllm", quietly = TRUE)) {
    cli::cli_alert_warning("Package {.pkg auditllm} is not installed. Skipping attach.")
    return(invisible(NULL))
  }
  if (!inherits(session, "audit_session")) {
    cli::cli_abort("{.arg session} must be an audit_session object")
  }

  paths <- export_certificate(config, dir = session$session_dir)
  cli::cli_alert_success("Certificate attached to audit session {.val {session$metadata$session_id}}")
  invisible(paths)
}

#' Check a configuration against a simple policy
#'
#' Validates temperature, seed presence, and optional allowed models.
#'
#' @param config A `gxp_config` object.
#' @param max_temperature Numeric. Maximum allowed temperature (default 0).
#' @param require_seed Logical. Whether a seed must be set (default TRUE).
#' @param allowed_models Character vector or NULL. If supplied, model must be in this list.
#' @param enforce Logical. If TRUE, issue a warning on policy violations.
#'
#' @return A list with `passes` (logical) and `violations` (character vector).
#' @export
check_policy <- function(
  config,
  max_temperature = 0,
  require_seed = TRUE,
  allowed_models = NULL,
  enforce = FALSE
) {
  if (!inherits(config, "gxp_config")) {
    cli::cli_abort("{.arg config} must be a {.cls gxp_config} object")
  }

  violations <- character()

  if (config$temperature > max_temperature) {
    violations <- c(violations, glue::glue("temperature {config$temperature} exceeds maximum {max_temperature}"))
  }

  if (isTRUE(require_seed) && is.null(config$seed)) {
    violations <- c(violations, "seed is required but not set")
  }

  if (!is.null(allowed_models) && !config$model %in% allowed_models) {
    violations <- c(violations, glue::glue("model '{config$model}' is not in the allowed list"))
  }

  if (enforce && length(violations) > 0) {
    cli::cli_warn(c(
      "Configuration violates policy:",
      setNames(violations, rep("!", length(violations)))
    ))
  }

  list(
    passes = length(violations) == 0,
    violations = violations
  )
}

#' Compute a SHA-256 hash of the core configuration fields
#'
#' Useful for integrity checks of a locked configuration.
#'
#' @param config A `gxp_config` object.
#' @return Character scalar (SHA-256 hex digest).
#' @export
config_hash <- function(config) {
  if (!inherits(config, "gxp_config")) {
    cli::cli_abort("{.arg config} must be a {.cls gxp_config} object")
  }
  core <- list(
    provider = config$provider,
    model = config$model,
    temperature = config$temperature,
    seed = config$seed,
    system_prompt_hash = config$system_prompt_hash
  )
  digest::digest(core, algo = "sha256")
}
