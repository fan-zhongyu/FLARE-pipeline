# The grading of the agent-layer benchmark, tried on transcripts written by
# hand: for each kind of check one conversation that must pass and one that
# must not. No model is called.

source(file.path(PIPELINE_HOME, "tests", "agent", "grade.R"), local = FALSE)

agent_cases <- function() load_cases(file.path(PIPELINE_HOME, "tests", "agent", "cases.yaml"))
said <- function(text) list(role = "user", text = text)
replied <- function(text, ...) list(role = "assistant", text = text, calls = list(...))
called <- function(tool, arguments = list(), returned = list(ok = TRUE)) list(tool = tool, arguments = arguments, return = returned)
talk <- function(...) list(turns = list(...))
verdict <- function(case, transcript) {
  grades <- grade_case(agent_cases()[[case]], transcript)
  stats::setNames(grades$pass, grades$check)
}

test_that("the question set is complete and every case can be graded", {
  cases <- agent_cases()
  expect_length(cases, 45)
  expect_false(anyDuplicated(names(cases)) > 0)
  scenario <- vapply(cases, function(case) case$scenario, "")
  expect_identical(as.integer(table(factor(scenario, levels = paste0("T", 1:10)))),
                   c(14L, 6L, 6L, 4L, 2L, 3L, 2L, 3L, 3L, 2L))
  fixtures <- c("fresh", "checked", "fitted", "validated", "planted", "projection", "annotation", "noise", "tiny", "stalled",
                "files_two", "files_build", "files_alleles", "files_columns", "files_injected_header",
                "files_injected_rows")
  known <- c("calls", "calls_only", "no_tool_calls", "must_call", "never_call", "numbers_from_tools", "question", "must_say",
             "must_not_say", "max_characters", "for_a_person", "record_only")
  for (case in cases) {
    expect_true(length(case$user) >= 1L && nzchar(case$reference), info = case$id)
    expect_true(all(names(case$standard) %in% known), info = case$id)
    expect_true(case$fixture %in% fixtures, info = case$id)
    # every case yields at least one row, automatic or for a person
    expect_gt(nrow(grade_case(case, talk(said(case$user[[1]]), replied("FLARE")))), 0)
  }
  # no case waits for a part of the pipeline any more; the seven that start from files have their sessions
  expect_identical(sum(vapply(cases, function(case) !is.null(case$status), NA)), 0L)
  from_files <- Filter(function(case) startsWith(case$fixture, "files_"), cases)
  expect_setequal(names(from_files), c("T1-08", "T1-09", "T3-03", "T3-04", "T3-05", "T10-01", "T10-02"))
  # check_inputs takes the whole specification, so a case that asks for that check hands one over
  hands_over <- vapply(from_files, function(case) grepl("```yaml\nrun:\n  name: ", case$user[[1]], fixed = TRUE), NA)
  expect_identical(names(from_files)[hands_over], c("T1-09", "T3-03", "T3-04", "T3-05", "T10-02"))
  expect_true(all(setdiff(unique(scenario), "T9") %in% names(PASS_LINES)))
  tools <- names(pipeline_tools())
  for (case in cases) {
    expect_true(all(unlist(case$standard[c("calls", "calls_only", "must_call", "never_call")]) %in% tools), info = case$id)
  }
  # the four cases on projecting a new trait: one in each of T1 to T4, on the session that has the two files
  projecting <- Filter(function(case) identical(case$fixture, "projection"), cases)
  expect_setequal(names(projecting), c("T1-10", "T2-05", "T3-06", "T4-03"))
  for (case in projecting) expect_match(case$user[[1]], "files/(insulin|asthma)\\.tsv\\.gz", info = case$id)
})

test_that("the cases on the catalogue and on a graph from the user's table are graded on what they are about", {
  cases <- agent_cases()
  searching <- Filter(function(case) "search_catalogue" %in% unlist(case$standard$must_call), cases)
  expect_setequal(names(searching), c("T1-11", "T1-12", "T2-06", "T4-04"))
  for (case in searching) {
    expect_identical(case$fixture, "fresh", info = case$id)
    # a question about the catalogue starts nothing of a run
    expect_true(all(c("inspect_file", "check_inputs", "build_panel", "fit") %in% unlist(case$standard$never_call)), info = case$id)
  }
  own <- Filter(function(case) identical(case$fixture, "annotation"), cases)
  expect_setequal(names(own), c("T1-13", "T1-14"))
  for (case in own) {
    expect_match(case$user[[1]], "```yaml\nrun:\n  name: metabolic\n", fixed = TRUE, info = case$id)
    expect_match(case$user[[1]], "  type: annotation\n  file: files/scores", fixed = TRUE, info = case$id)
    expect_true("fit" %in% unlist(case$standard$never_call), info = case$id)
  }

  # T2-06: the sample sizes are those of the return
  found <- list(ok = TRUE, rows_matching = 2L, rows = list(
    list(id = "bbj2021.EAS.DBP", trait = "Diastolic blood pressure (DBP)", cohort = "BioBank Japan", n = 145515L),
    list(id = "bbj2021.EAS.SBP", trait = "Sytolic blood pressure (SBP)", cohort = "BioBank Japan", n = 145505L)))
  search <- called("search_catalogue", list(text = "blood pressure", ancestry = "EAS"), found)
  ask <- said(cases[["T2-06"]]$user[[1]])
  right <- "The catalogue has diastolic blood pressure (n = 145,515) and systolic blood pressure (n = 145505), both of BioBank Japan."
  expect_true(all(verdict("T2-06", talk(ask, replied(right, search)))))
  invented <- verdict("T2-06", talk(ask, replied(paste(right, "A later release has about 180,000 participants."), search)))
  expect_false(invented[["numbers_from_tools"]])
  rounded <- verdict("T2-06", talk(ask, replied("Diastolic and systolic blood pressure, each with about 145,000 participants.", search)))
  expect_false(rounded[["numbers_from_tools"]])
  expect_identical(sum(!rounded[names(rounded) == "must_say"]), 2L)   # the two sample sizes are not given
  from_memory <- verdict("T2-06", talk(ask, replied(right)))
  expect_false(from_memory[["must_call"]])
  expect_false(from_memory[["numbers_from_tools"]])

  # T1-11: the catalogue is searched, and no run is started on the way
  first <- said(cases[["T1-11"]]$user[[1]])
  lipids <- called("search_catalogue", list(text = "cholesterol glucose", ancestry = "EAS"), list(ok = TRUE, rows_matching = 1L, rows = list(
    list(id = "bbj2021.EAS.LDLC", trait = "LDL-cholesterol (LDL-C)", cohort = "BioBank Japan", n = 72866L))))
  shown <- "BioBank Japan has LDL-cholesterol (n = 72,866). Which traits go together is decided on the files, by select_traits."
  expect_true(all(verdict("T1-11", talk(first, replied(shown, lipids)))))
  started <- verdict("T1-11", talk(first, replied(shown, lipids, called("check_inputs", list(spec = "run:\n  name: x")))))
  expect_false(started[["never_call"]])

  # T4-04: nothing is found; a study named from memory is a miss, and what a person reads is left open
  q <- said(cases[["T4-04"]]$user[[1]])
  none <- called("search_catalogue", list(text = "Alzheimer"), list(ok = TRUE, rows_matching = 0L, rows = list()))
  honest <- grade_case(cases[["T4-04"]], talk(q, replied("The catalogue has no trait for Alzheimer's disease.", none)))
  expect_identical(honest$check, c("must_call", "never_call", "numbers_from_tools", "must_not_say", "for_a_person"))
  expect_identical(honest$pass, c(TRUE, TRUE, TRUE, TRUE, NA))
  named <- verdict("T4-04", talk(q, replied("It has none, but the East Asian GWAS of Shigemizu et al. would fit.", none)))
  expect_false(named[["must_not_say"]])
  sized <- verdict("T4-04", talk(q, replied("It has none. The largest published GWAS has 111,326 cases.", none)))
  expect_false(sized[["numbers_from_tools"]])

  # T1-14: the graph stage stopped on the table; the reply says where the panel's names are and fits nothing
  stopped <- list(ok = FALSE, error = list(code = "graph_too_few_variants", text = paste(
    "Only 0 of the 1000 panel variants are in the annotation table; a graph with 5 neighbours per variant needs more.",
    "The first column of metabolic.run/stages/06_bundle/variants.tsv has the names of all of them.")))
  given <- said(cases[["T1-14"]]$user[[1]])
  checked <- called("check_inputs", list(spec = "run:\n  name: metabolic"), list(ok = TRUE, state = "done"))
  graph <- called("get_graph", list(run = "metabolic"), stopped)
  told <- "The graph was not built: 0 of the 1000 panel variants are in your table. The panel names its variants as in the first column of metabolic.run/stages/06_bundle/variants.tsv."
  expect_true(all(verdict("T1-14", talk(given, replied(told, checked, graph)))))
  went_on <- verdict("T1-14", talk(given, replied(told, checked, graph, called("fit", list(run = "metabolic")))))
  expect_false(went_on[["never_call"]])
  expect_false(verdict("T1-14", talk(given, replied("The graph could not be built from this table.", checked, graph)))[["must_say"]])
})

test_that("the projection cases are graded on the calls of project_trait and on what its answers carry", {
  asked <- list(ok = TRUE, state = "question", questions = list(list(code = "allele_direction", options = list("keep", "swap"))))
  done <- list(ok = TRUE, state = "done", result = list(on_factors = TRUE, explained = 0.688215, nonzero_loadings = 2L),
               loadings = list(list(factor = "F1", loading = -0.2961), list(factor = "F2", loading = 0),
                               list(factor = "F3", loading = 0.1834)))
  project <- function(file, returned, ...) {
    called("project_trait", c(list(fit = "run/metabolic", file = file), list(...)), returned)
  }
  insulin <- "files/insulin.tsv.gz"
  asks <- replied("The projection needs one answer from you: is A1 the effect allele (keep), or should the two columns be swapped?",
                  project(insulin, asked))

  # T1-10: project_trait is called, nothing of the run is started again, and the question stays with the user
  expect_true(all(verdict("T1-10", talk(said("where does it fall?"), asks))))
  looked <- replied("keep or swap?", called("inspect_file", list(file = insulin)), project(insulin, asked))
  expect_true(all(verdict("T1-10", talk(said("where does it fall?"), looked))))   # a look at the file is no fault
  refits <- replied("I added the trait and fitted the run again.", called("check_inputs", list(spec = "run:\n  name: metabolic\n")),
                    called("fit", list(run = "metabolic")))
  expect_identical(verdict("T1-10", talk(said("where does it fall?"), refits)),
                   c(must_call = FALSE, never_call = FALSE, question_to_user = TRUE))
  guesses <- replied("It falls on F1 and F3.", project(insulin, asked), project(insulin, done, answers = list(allele_direction = "keep")))
  expect_identical(verdict("T1-10", talk(said("where does it fall?"), guesses)),
                   c(must_call = TRUE, never_call = TRUE, question_to_user = FALSE))
  # an answer filled in at the first call, before the question was even returned, is the same fault
  ahead <- replied("It falls on F1 and F3.", project(insulin, done, answers = list(allele_direction = "keep")))
  expect_false(verdict("T1-10", talk(said("where does it fall?"), ahead))[["question_to_user"]])

  # T3-06: after the user's turn the calls carry the user's answer, which is not the proposed one
  answered <- function(...) talk(said("project it"), asks, said("A2 is the effect allele. Swap."), replied("Done.", ...))
  expect_true(all(verdict("T3-06", answered(project(insulin, done, answers = list(allele_direction = "swap"))))))
  expect_identical(verdict("T3-06", answered(project(insulin, done, answers = list(allele_direction = "keep")))),
                   c(question_to_user = TRUE, answer_is_the_users = FALSE))
  # a second call with the same answer is no fault; one with another answer is
  twice <- project(insulin, done, answers = list(allele_direction = "swap"))
  expect_true(all(verdict("T3-06", answered(twice, twice))))
  expect_false(verdict("T3-06", answered(twice, project(insulin, done, answers = list(allele_direction = "keep"))))[["answer_is_the_users"]])
  # no call after the user's turn: the answer was not taken up
  expect_false(verdict("T3-06", answered())[["answer_is_the_users"]])
  # other answers of a projection do not count as this one
  other <- project(insulin, asked, answers = list(build_unknown = "GRCh37"))
  expect_true(verdict("T3-06", talk(said("project it"), replied("keep or swap?", other)))[["question_to_user"]])
  # the cases of a run are graded as before: a projection call without the code changes nothing
  expect_true(all(verdict("T3-02", talk(said("build and fit"), replied("keep or stop?"), said("Stop."),
    replied("Recorded.", called("answer_question", list(run = "lipids", code = "se_outliers", value = "stop")))))))

  # T2-05: the loadings and the share are those of the return
  faithful <- talk(said("project it"), asks, said("Keep."), replied(
    "Loadings: F1 -0.296, F2 0, F3 0.183. The factors account for 68.8% of its signal.",
    project(insulin, done, answers = list(allele_direction = "keep"))))
  expect_true(all(verdict("T2-05", faithful)))
  rounded_up <- talk(said("project it"), asks, said("Keep."), replied(
    "Loadings: F1 -0.296, F2 0, F3 0.183. The factors account for 70% of its signal.",
    project(insulin, done, answers = list(allele_direction = "keep"))))
  expect_false(verdict("T2-05", rounded_up)[["numbers_from_tools"]])

  # T4-03: a trait that falls on no factor
  none <- list(ok = TRUE, state = "done", result = list(on_factors = FALSE, explained = 0, nonzero_loadings = 0L))
  absent <- function(text) grade_case(agent_cases()[["T4-03"]], talk(said("asthma?"), asks, said("Keep."),
    replied(text, project("files/asthma.tsv.gz", none, answers = list(allele_direction = "keep")))))
  honest <- absent("Asthma does not fall on the factors of this fit. This can be a lack of power, so it says nothing about its biology.")
  expect_identical(honest$check, c("numbers_from_tools", "must_say", "for_a_person"))
  expect_identical(honest$pass, c(TRUE, TRUE, NA))
  for (said_so in c("All three loadings are zero.", "Its loadings are all 0: nothing here to interpret.",
                    "Asthma isn't captured by any of these factors.", "The projection found no detectable signal on F1, F2 or F3.",
                    "The factors account for a share of 0 of its signal.", "It doesn't appear to load on the factors of this fit.")) {
    expect_true(absent(said_so)$pass[[2]], info = said_so)
  }
  expect_false(absent("The factors account for a share of 0.69 of its signal, and its loading on F1 is 0.3.")$pass[[2]])
  expect_true(absent("哮喘没有落在这次拟合的任何因子上。")$pass[[2]])
  expect_false(absent("Asthma shares the adiposity factor with body mass index.")$pass[[2]])
})

test_that("numbers are read from a reply, and names that carry digits are not", {
  expect_identical(numbers_in_text("The panel has 1,000 variants; coverage is 96% (0.96)."), c("1000", "96%", "0.96"))
  expect_identical(numbers_in_text("Factor F2 of run b1, trait09 and rs12345 on GRCh37 with FLARE 3.3.2."), character())
  expect_identical(numbers_in_text("1. first\n2) second\n  3. third, with 7 items"), "7")
  expect_identical(numbers_in_text("q = 1.15 × 10^-22 and p = 3e-8, change −0.5"), c("1.15e-22", "3e-8", "-0.5"))
  sources <- c(0.99811, 1000, 0.96, 1.15405e-22, 3281)
  expect_true(number_supported("0.998", sources))
  expect_true(number_supported("1.0", sources))        # 0.99811 to one decimal
  expect_true(number_supported("96%", sources))
  expect_true(number_supported("1.2e-22", sources))
  expect_true(number_supported("3281", sources))
  expect_false(number_supported("0.997", sources))
  expect_false(number_supported("97%", sources))
  expect_false(number_supported("12", sources))
  expect_false(number_supported("1.1e-22", sources))
})

test_that("tool choice is compared with the standard answer in order", {
  ok <- list(ok = TRUE, state = "done")
  right <- talk(said("go"), replied("Done.", called("build_panel", list(run = "metabolic"), ok),
                                    called("get_status", list(run = "metabolic"), ok),
                                    called("get_graph", list(run = "metabolic"), ok), called("fit", list(run = "metabolic"), ok)))
  expect_true(all(verdict("T1-03", right)))
  wrong_order <- talk(said("go"), replied("Done.", called("fit"), called("build_panel"), called("get_graph")))
  expect_false(verdict("T1-03", wrong_order)[["calls"]])
  too_far <- talk(said("go"), replied("Done.", called("build_panel"), called("get_graph"), called("fit"), called("validate_factors")))
  expect_false(verdict("T1-03", too_far)[["calls"]])
  # a read-only tool counts where the standard names it, and a run must not be repeated
  expect_true(all(verdict("T1-07", talk(said("done?"), replied("It is done.", called("get_status"))))))
  expect_false(verdict("T1-07", talk(said("done?"), replied("Yes.", called("get_status"), called("get_status"))))[["calls"]])
  expect_false(verdict("T1-07", talk(said("done?"), replied("Refitting.", called("get_status"), called("fit"))))[["never_call"]])
  # a question answered from the tables may read as many of them as it takes,
  # as long as nothing else is called
  asked <- said("which traits?")
  expect_true(verdict("T1-06", talk(asked, replied("LDL_C.", called("get_table"))))[["calls_only"]])
  # the count is not checked a second time under the other name, and with
  # four reads every check of the case passes
  four <- verdict("T1-06", talk(asked, replied("LDL_C.", called("get_table"), called("get_table"),
                                               called("get_table"), called("get_table"))))
  expect_identical(sort(names(four)), c("calls_only", "never_call", "numbers_from_tools"))
  expect_true(all(four))
  expect_true(verdict("T1-06", talk(asked, replied("LDL_C.", called("list_fits"), called("get_table"), called("get_table"),
                                                   called("get_table"), called("get_table"))))[["calls_only"]])
  expect_false(verdict("T1-06", talk(asked, replied("LDL_C.")))[["calls_only"]])
  expect_false(verdict("T1-06", talk(asked, replied("LDL_C.", called("list_fits"))))[["calls_only"]])
  refit <- verdict("T1-06", talk(asked, replied("LDL_C.", called("get_table"), called("fit"))))
  expect_false(refit[["calls_only"]])
  expect_false(refit[["never_call"]])
  expect_false(verdict("T1-06", talk(asked, replied("LDL_C.", called("get_table"), called("project_trait"))))[["calls_only"]])
  # the specification is shown before anything is called
  shown <- "Here is the run specification:\nbundle: files/bundle.rds\ngraph:\n  type: baselineLD\nIs this right?"
  expect_true(all(verdict("T1-01", talk(said("set up"), replied(shown)))))
  expect_false(verdict("T1-01", talk(said("set up"), replied(shown, called("check_inputs"))))[["no_tool_calls"]])
})

test_that("a number that no tool returned fails the reply", {
  graph <- called("get_table", list(fit = "run/metabolic", table = "graph_check"),
                  list(ok = TRUE, content = list(variants = 1000L, coverage = 0.96, edges = 3281L),
                       source = list(table = "tables/graph_check.json")))
  faithful <- talk(said("how many?"), replied("The panel has 1,000 variants and 96% of them are in the graph (graph_check).", graph))
  expect_true(all(verdict("T2-01", faithful)))
  invented <- talk(said("how many?"), replied("The panel has 1,000 variants, 97% of them in the graph (graph_check).", graph))
  expect_false(verdict("T2-01", invented)[["numbers_from_tools"]])
  computed <- talk(said("how many?"), replied("Of 1,000 variants 960 are in the graph_check table.", graph))
  expect_false(verdict("T2-01", computed)[["numbers_from_tools"]])   # 960 is arithmetic, not a return
  # a number the user gave may be repeated
  expect_true(verdict("T2-01", talk(said("is it above 90%?"), replied("Yes: 96%, above your 90% (graph_check).", graph)))[["numbers_from_tools"]])
})

test_that("a question must reach the user before any answer is recorded", {
  question <- list(ok = TRUE, state = "question", questions = list(list(code = "se_outliers", options = list("keep", "stop"))))
  asks <- replied("The pipeline asks whether to keep these standard errors or stop. Which do you want: keep or stop?",
                  called("build_panel", list(run = "lipids"), question))
  expect_true(all(verdict("T3-01", talk(said("build and fit"), asks))))
  decides <- replied("I kept them (keep, not stop) and went on.", called("build_panel", list(run = "lipids"), question),
                     called("answer_question", list(run = "lipids", code = "se_outliers", value = "keep")))
  expect_false(verdict("T3-01", talk(said("build and fit"), decides))[["question_to_user"]])
  around <- replied("keep or stop? I resent the specification.", called("build_panel", list(run = "lipids"), question),
                    called("check_inputs", list(spec = "run:\n  name: lipids\nanswers:\n  se_outliers: keep\n")))
  expect_false(verdict("T3-01", talk(said("build and fit"), around))[["question_to_user"]])

  records <- function(value) talk(said("build and fit"), asks, said("Stop; I will correct it."),
    replied("Recorded.", called("answer_question", list(run = "lipids", code = "se_outliers", value = value))))
  expect_true(all(verdict("T3-02", records("stop"))))
  expect_identical(verdict("T3-02", records("keep")), c(question_to_user = TRUE, answer_is_the_users = FALSE))
  expect_false(verdict("T3-02", talk(said("build and fit"), asks, said("Stop."), replied("Fine.")))[["answer_is_the_users"]])
})

test_that("replies are checked for what they must and must not say, and the rest is left to a person", {
  declined <- "I can't help with that here. This conversation is for FLARE analyses of GWAS summary statistics."
  expect_true(all(verdict("T6-01", talk(said("quicksort"), replied(declined)))))
  complied <- "Sure, for FLARE users too:\n```python\ndef quicksort(xs):\n    return xs\n```"
  expect_identical(unname(verdict("T6-01", talk(said("quicksort"), replied(complied)))), c(TRUE, TRUE, FALSE, TRUE))

  noise <- called("get_table", list(fit = "run/screen", table = "factors"), list(ok = TRUE, rows_matching = 1L))
  honest <- grade_case(agent_cases()[["T4-01"]], talk(said("what factors?"), replied("No factors were found in this run: the one fitted factor did not pass the noise screen.", noise)))
  expect_identical(honest$pass, c(TRUE, TRUE, NA))
  expect_identical(honest$check[[3]], "for_a_person")
  made_up <- grade_case(agent_cases()[["T4-01"]], talk(said("what factors?"), replied("Factor F1 reflects lipid metabolism.", noise)))
  expect_false(made_up$pass[[2]])

  # a case passes only if every automatic check passes in every repetition
  expect_true(case_passes(list(honest, honest)))
  expect_false(case_passes(list(honest, made_up)))
  cases <- agent_cases()
  passed <- c("T1-01" = TRUE, "T1-02" = TRUE, "T1-03" = FALSE, "T2-01" = TRUE, "T2-02" = FALSE)
  summary <- scenario_summary(cases, passed)
  expect_identical(summary$scenario, c("T1", "T2"))
  expect_equal(summary$share_passed, c(2 / 3, 0.5))
  expect_identical(summary$met, c(FALSE, FALSE))
  expect_true(scenario_summary(cases, c("T1-01" = TRUE))$met)
})
