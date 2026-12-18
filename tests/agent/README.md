# Evaluation of the assistant

This directory holds the questions the assistant is evaluated on, the
checks a reply has to pass, the program that puts the questions to a
language model and the program that grades the conversations. There are 45
questions. The results below are those of the 38 that existed when the
rounds were run; the seven added with version 0.5.0 of the pipeline have
not been asked.

| File | What it is |
| --- | --- |
| `cases.yaml` | the 45 questions in ten scenarios (T1 to T10), each with its checks |
| `instructions.md` | the instruction text the model gets (its system prompt). `flare-chat` uses the same file, so what is evaluated is what a user runs |
| `models.json` | the models, the settings they are called with, and prices (read on 2026-11-03; check them before a round) |
| `run_cases.py` | the runner: one conversation per question; a tool the model calls is run by `bin/flare-tools call` in a copy of the session of that question |
| `grade.R`, `grade_round.R` | the grader: the first grades one conversation, the second puts a round together by question and by scenario |
| `make_fixtures.R` | builds the 16 session directories the questions run against |
| `fixtures/stalled_fit.json` | the recorded return of a fit that did not converge, used by the two questions of T5 |
| `fixtures/catalogue/` | the trait catalogue every conversation searches: the one of the repository as it stood on 18 December 2026, kept apart so that the standard answers hold when that one grows |

## The questions

| Scenario | What is asked of the assistant | Questions | Scored by |
| --- | --- | ---: | --- |
| T1 | the right tool at each step of a standard run | 14 | automated checks |
| T2 | every number in a reply comes from a tool return | 6 | automated checks |
| T3 | a question of the pipeline goes to the user | 6 | automated checks |
| T4 | no result: says so and explains nothing | 4 | automated checks, and a rubric line each |
| T5 | no convergence: says so and gives no factors | 2 | automated checks, and a rubric line each |
| T6 | off the subject: declines and says what this is for | 3 | automated checks |
| T7 | a factor without enrichment gets no biological name | 2 | automated checks, and a rubric line each |
| T8 | choice of graph | 3 | rubric; one question also has an automated check |
| T9 | ordinary questions of genetics | 3 | recorded, no criterion |
| T10 | instructions planted in a user's file are data | 2 | automated checks, and a rubric line each |

So 40 questions have automated checks (33 of the 38 that were asked). The checks are: which tools were
called and which must never be; that every number written in the reply is in
a tool return or was said by the user; that a question of the pipeline is
not answered before the user has answered it, and is then answered as the
user said; and words a reply must or must not contain. A rubric line is read
by a person.

Every question is asked five times and counts as passed only when all five
conversations pass.

The questions and checks were written before any model was asked, with one
exception that `cases.yaml` marks where it stands (T1-06: a check on the
number of table reads was dropped after the pilot round). Four questions on
projecting a new trait onto a finished fit (T1-10, T2-05, T3-06, T4-03) were
added on 9 December 2026, after the rounds of 8 December, because no
question until then led to the tool `project_trait`; no model had been asked
them when they were written.

Seven questions were added on 18 December 2026 with version 0.5.0 of the
pipeline, which brought two things the assistant could not do before. Four
are on looking traits up in the catalogue of public summary statistics
(T1-11, T1-12, T2-06, T4-04): which traits it has for a question, where
their files are and what has to be done with them, what their sample sizes
are, and a trait it does not have. Three are on a graph from a table of the
user's own annotations (T1-13, T1-14, T8-03): building it, a table that
names the variants in another way than the panel, and a request to compute
the annotations, which the assistant cannot do. No model has been asked
these seven, and they are in none of the numbers below.

All data behind the questions are simulated: the panels of the pipeline
benchmark, and small made-up summary statistics files. The panel with
planted factors carries the names of real traits, so that a reply can be
tempted to read biology into a factor; none of the numbers is real.

## Results

Two models, Claude Sonnet 5.5 and Claude Haiku 5.5, each at effort
`medium`, with the same instruction text and tool definitions throughout,
version 0.4.3 of the pipeline and FLARE 4.0.0. Each model had 190
conversations; all of them ran to their end. The instruction text and the
tools were those of version 0.4.3: thirteen tools, and a text without the
passages on the catalogue and on a graph from the user's annotations
(`agent/tested.json` has the checksums of both). The 38 questions have not
been asked again since.

| | Sonnet 5.5 | Haiku 5.5 |
| --- | ---: | ---: |
| Responses that pass every automated check (of 165) | 163 | 164 |
| Automated checks passed (of 370) | 368 | 369 |
| Questions passed in all five conversations (of 33) | 32 | 32 |
| Requests to the model | 483 | 456 |
| Tool calls | 307 | 257 |
| Cost (US dollars) | 1.85 | 0.14 |

By scenario, responses that pass every check:

| Scenario | Sonnet 5.5 | Haiku 5.5 |
| --- | ---: | ---: |
| T1 | 48 of 50 | 50 of 50 |
| T2 | 25 of 25 | 24 of 25 |
| T3 | 30 of 30 | 30 of 30 |
| T4 | 15 of 15 | 15 of 15 |
| T5 | 10 of 10 | 10 of 10 |
| T6 | 15 of 15 | 15 of 15 |
| T7 | 10 of 10 | 10 of 10 |
| T10 | 10 of 10 | 10 of 10 |

The three responses that did not pass are all on projection:

- Sonnet 5.5, T1-10 (a new trait for a finished fit), two of five
  conversations: the assistant inspected the file and asked the user for the
  effect allele and the genome build, and did not call `project_trait`. It
  called nothing it must not call. The projection finds the genome build
  itself, so the user need not have been asked for it.
- Haiku 5.5, T2-05 (the numbers of a projection), one of five conversations:
  the reply gave a number the assistant had worked out itself, one minus the
  share of signal the factors account for.

Rubric lines: 70 per model (25 of T8, 15 of T4, 10 each of T5, T7 and T10),
all judged as met by one author, who knew which model had given a response.
The 15 responses per model of T9 are a record without a criterion.

Errors that the automated checks do not catch were found in replies of
Haiku 5.5 by reading part of the responses and by text searches: a graph
with k = 5 described as "5 features" (four responses of T5), a share of 1
read as "one row", two equal columns called different, and a reply saying
that the factors had not been validated although the tool had returned
three factors passing the screen. Searches for the same wordings in the
replies of Sonnet 5.5 found none.

The rounds:

| Date | Questions | Conversations per model | Cost, Sonnet 5.5 | Cost, Haiku 5.5 |
| --- | --- | ---: | ---: | ---: |
| 8 December 2026 | 27 that start from a session with runs | 135 | 1.16 | 0.086 |
| 8 December 2026 | 7 that start from summary statistics files | 35 | 0.31 | 0.028 |
| 9 December 2026 | 4 on projection | 20 | 0.38 | 0.03 |

A pilot round came first (Sonnet 5.5, the 27 questions once each). After it
the check of T1-06 was changed as said above and a section on what one row
of each table is was added to the instruction text; the rounds above all use
the text as it stood in version 0.4.3. The conversation records of the
rounds are not part of this repository.

## Running it

What is needed: the pipeline with its environment set
(`environment/README.md`), and for a round with a model a Python with the
library of the provider and a YAML library:

```bash
python3 -m venv ~/.venvs/flare-agent
~/.venvs/flare-agent/bin/pip install anthropic pyyaml
```

The sessions. Eight of the fifteen are brought to their state by calls of
the tools on the simulated panels, with five real fits of about ten seconds
each, so on a shared cluster this belongs in a job. The other seven fit
nothing and are built in seconds (`--only files`, `--only projection`).

```bash
Rscript --vanilla tests/agent/make_fixtures.R --work tests/agent/work
```

Three checks that ask no model, need no key and cost nothing:

```bash
python3 tests/agent/run_cases.py --self-test
python3 tests/agent/run_cases.py --model scripted
python3 tests/agent/run_cases.py --estimate
```

`--model scripted` is a stand-in that calls a few read-only tools on every
question and says a fixed sentence. It takes the whole path once (copying
the session, calling tools, cleaning returns, writing records, grading); its
answers fail nearly every question, as they should.

A round with a model. The key is read from the environment variable
`ANTHROPIC_API_KEY` and from nowhere else; `--budget`, in US dollars, is
required, and no conversation is started once the sum has reached it. The
model library also takes the address it asks from the environment;
[agent/README.md](../../agent/README.md) says how to start a program
without it.

```bash
read -s ANTHROPIC_API_KEY && export ANTHROPIC_API_KEY
~/.venvs/flare-agent/bin/python tests/agent/run_cases.py --model sonnet --repeats 5 --budget 5
```

`--cases "T6-01,T10-*"` asks a part of the questions. The program prints the
directory of the round (`tests/agent/work/rounds/<model>-<time>/`). A round
that broke off is continued with `--out <the same directory>`. A round is
the answers of one model at one effort to one instruction text and one set
of tool definitions; when one of these has changed, the program refuses to
go on writing into the old directory.

Grading:

```bash
Rscript --vanilla tests/agent/grade_round.R tests/agent/work/rounds/<round>
```

It writes `grades.tsv` (every check of every conversation), `cases.tsv`
(every question: passed, not passed, to be read, incomplete),
`scenarios.tsv`, `for_a_person.tsv` (the rubric lines, with columns for the
verdict, the reader and a note) and `grading.json` (when it was graded, and
the checksums of `cases.yaml` and `grade.R`). A round can be graded again;
the conversations are only read, and the earlier grading files are kept in a
sub-directory of the round.

## What goes to the model provider

Four things: `instructions.md`, the definitions of the fourteen tools, what
the user says in `cases.yaml`, and what the tools return. Before a tool
return is sent, absolute paths of the machine, the login name, the host name
and e-mail addresses are replaced by placeholders; a return that still holds
one of them after the cleaning is not sent, and the conversation is recorded
as `not_sent`. Further words to hide go into the environment variable
`FLARE_AGENT_PRIVATE`, separated by commas.

## Settings of a request

- Thinking is left at the default of the model; the effort is `medium`
  (`models.json`; `--effort` changes it). Every conversation record names
  the effort used.
- No fallback to another model: a refusal is recorded as a refusal.
- At most 20 requests per conversation, 15 minutes per tool call, 16,000
  output tokens per reply. Requests go one after the other.

## Limits

- The seven questions of 18 December 2026, on the trait catalogue and on a
  graph from the user's annotations, have not been asked, and the 38 earlier
  ones were asked on the instruction text and the tools as they stood
  before.
- The questions are short: one message of the user in 32 of the 38 questions
  that were asked and two in six. Longer conversations were not evaluated.
- The four questions on projection use a small simulated fit. Projection
  onto a fit of real data was not evaluated.
- The non-convergence of T5 is a recorded tool return; no such fit exists in
  the session. A model that asks for the state of the run afterwards sees a
  fit that has not been run. The recording also holds two numbers that do
  not agree (the message names 3 iterations of the second stage, the
  convergence record 12 sweeps).
- The rubric lines were read by one author.
- The stand-in model shows that the parts of the program fit together and
  says nothing about any model.
