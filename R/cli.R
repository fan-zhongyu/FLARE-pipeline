# The command line of flare-run.
#
#   flare-run check   spec.yaml          check the format of the run specification
#                                        and that the files it names exist
#   flare-run plan    spec.yaml          list the stages and which are cached
#   flare-run run     spec.yaml          run; --until <stage>, --from bundle
#   flare-run project --report <report> --trait <file>
#                                        project a new trait onto the fit of a
#                                        report; its options are in project.R
#   flare-run figures --report <report>
#                                        draw the figures and the front page of
#                                        a report again, from its tables
#   flare-run export-site <report>                         (not implemented yet)
#
# Options of plan and run:
#   --workdir <dir>     run directory (default: <run name>.run next to the
#                       run specification)
#   --reference <dir>   reference data packages, one sub-directory per
#                       ancestry (default: environment variable
#                       FLARE_RUN_REFERENCE)

usage <- function() {
  say("Usage:")
  say("  flare-run check   <spec.yaml>")
  say("  flare-run plan    <spec.yaml> [--until <stage>] [--workdir <dir>] [--reference <dir>]")
  say("  flare-run run     <spec.yaml> [--until <stage>] [--from bundle] [--workdir <dir>] [--reference <dir>]")
  say("  flare-run project --report <report> --trait <file> [options; see flare-run project --help]")
  say("  flare-run figures --report <report>                     draw the figures of a report again")
  say("  flare-run export-site <report>                          (not implemented yet)")
  say("Stages: ", paste(STAGES, collapse = ", "))
  say("Exit codes: 0 finished; 1 run specification is wrong; 2 an answer is needed ",
      "(questions.json); 3 a stage failed (no report bundle).")
}

# Split arguments into options with a value (--name value or --name=value)
# and positional arguments.
parse_arguments <- function(args, valued) {
  options <- list()
  positional <- character()
  i <- 1L
  while (i <= length(args)) {
    a <- args[[i]]
    if (grepl("^--", a)) {
      name <- sub("^--", "", sub("=.*$", "", a))
      if (!name %in% valued) stop("Unknown option --", name, ".", call. = FALSE)
      if (grepl("=", a, fixed = TRUE)) {
        options[[name]] <- sub("^[^=]*=", "", a)
      } else {
        if (i == length(args)) stop("Option --", name, " needs a value.", call. = FALSE)
        options[[name]] <- args[[i + 1L]]
        i <- i + 1L
      }
    } else {
      positional <- c(positional, a)
    }
    i <- i + 1L
  }
  list(options = options, positional = positional)
}

flare_run_main <- function(args, home) {
  if (!length(args) || args[[1L]] %in% c("-h", "--help", "help")) {
    usage()
    return(if (length(args)) EXIT_OK else EXIT_SPEC)
  }
  command <- args[[1L]]
  rest <- args[-1L]

  if (command == "project") {
    if (length(rest) && rest[[1L]] %in% c("-h", "--help", "help")) {
      usage_project()
      return(EXIT_OK)
    }
    return(project_command(rest, home))
  }
  if (command == "figures") {
    if (length(rest) && rest[[1L]] %in% c("-h", "--help", "help")) {
      usage_figures()
      return(EXIT_OK)
    }
    return(figures_command(rest))
  }
  if (command == "export-site") {
    say("flare-run export-site is not implemented yet.")
    say("The export of website data files comes with the static site.")
    return(EXIT_FAILED)
  }
  if (!command %in% c("check", "plan", "run")) {
    say("Unknown command: ", command)
    usage()
    return(EXIT_SPEC)
  }

  valued <- switch(command, check = character(),
                   plan = c("until", "workdir", "reference"),
                   run = c("until", "from", "workdir", "reference"))
  parsed <- tryCatch(parse_arguments(rest, valued), error = function(e) e)
  if (inherits(parsed, "error")) {
    say(conditionMessage(parsed))
    usage()
    return(EXIT_SPEC)
  }
  if (length(parsed$positional) != 1L) {
    say("Give exactly one run specification file.")
    usage()
    return(EXIT_SPEC)
  }
  spec_file <- parsed$positional[[1L]]
  opt <- parsed$options
  if (!is.null(opt$until) && !opt$until %in% STAGES) {
    say("--until must name a stage: ", paste(STAGES, collapse = ", "), ".")
    return(EXIT_SPEC)
  }
  if (!is.null(opt$from) && !identical(opt$from, "bundle")) {
    say("--from takes one value: bundle.")
    return(EXIT_SPEC)
  }
  reference <- opt$reference %||% Sys.getenv("FLARE_RUN_REFERENCE", "")
  reference <- if (nzchar(reference)) normalizePath(reference, mustWork = FALSE) else NULL
  workdir <- if (is.null(opt$workdir)) NULL else normalizePath(opt$workdir, mustWork = FALSE)

  switch(command,
    check = check_command(spec_file),
    plan = plan_command(spec_file, workdir = workdir, reference = reference,
                        until = opt$until, home = home),
    run = run_command(spec_file, workdir = workdir, reference = reference,
                      until = opt$until, from = opt$from, home = home)
  )
}
