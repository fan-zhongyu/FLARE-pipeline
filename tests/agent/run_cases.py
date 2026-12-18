#!/usr/bin/env python3
"""Put the questions of the agent-layer benchmark to a language model.

    run_cases.py --model scripted                 dry run: no model, no network, no key
    run_cases.py --model sonnet --budget 3        one round with a model of models.json
    run_cases.py --estimate                       the cost table, from sizes on disk
    run_cases.py --count-tokens --model sonnet    exact size of the fixed part of a request
    run_cases.py --self-test                      checks of this program; needs nothing

One conversation per question of cases.yaml. The model gets the instructions
of instructions.md and the definitions of the pipeline's tools; every tool it
calls is run by `bin/flare-tools call` in a copy of the session the case
names, so that a conversation cannot change the session of the next one. What
was said and what each tool returned is written in the form grade.R reads,
one file per conversation, and grade_round.R turns a round into verdicts.

Three things this program is strict about.

The key. It is read from the environment variable ANTHROPIC_API_KEY by the
model library, here and nowhere else. This program never prints it, never
writes it, and takes it out of the environment of the tools it starts.

What leaves the machine. Only four kinds of text go to the model provider:
the instructions, the tool definitions, the user's turns of cases.yaml and
what the tools returned. The first three are files of this repository and
are checked before anything is sent; a tool return is cleaned first: paths
of this machine become placeholders (<session>, <path>/name), and the login
name, the host name, e-mail addresses and the words of FLARE_AGENT_PRIVATE
(comma separated) become <private>. A text that still holds one of them
after cleaning is not sent; the conversation stops instead.

Money. A round with a real model needs --budget, in US dollars. The cost of
every conversation is computed from the token counts the provider reports
and the prices in models.json, and no conversation is started once the sum
has reached the budget.

The sessions come from tests/agent/make_fixtures.R (the sessions that start
from files are built in seconds with `--only files`).
Cases that wait for a part of the pipeline (`status` in cases.yaml) are
listed and left out. The tools need the environment of the pipeline
(environment/README.md). A session that brings its own reference
package (`reference/`) or its own stand-in for LD score regression
(`programs/ldsc_stub`) has its tools run with them.
"""

import argparse
import datetime
import fnmatch
import getpass
import hashlib
import json
import os
import re
import shutil
import socket
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))


def stop(text):
    sys.exit("run_cases: " + text)


def sha256_text(text):
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


# What leaves the machine ---------------------------------------------------------

class PrivateData(Exception):
    """A text that was about to be sent still names this machine or its user."""


# An absolute path of this machine: it starts one of the trees below and is
# not the tail of a longer word, a relative path or an address.
MACHINE_PATH = re.compile(r"(?<![\w.:/*-])/(?:oscar|users|home|gpfs|scratch|tmp|var|Users)/[^\s\"'\\<>|,;)\]]*")
EMAIL = re.compile(r"[A-Za-z0-9._%+-]+@[A-Za-z0-9-]+(?:\.[A-Za-z0-9-]+)+")


def private_words():
    """The login name, the name behind it, the host and what the user adds."""
    words = set()
    for name in (os.environ.get("USER"), os.environ.get("LOGNAME"),
                 os.path.basename(os.path.expanduser("~"))):
        if name:
            words.add(name)
    try:
        words.add(getpass.getuser())
    except Exception:
        pass
    try:
        import pwd
        # The name the account was opened under. A short part of it (a
        # three-letter surname, say) is left to FLARE_AGENT_PRIVATE: taken
        # from here it would be found inside ordinary words.
        full = pwd.getpwuid(os.getuid()).pw_gecos.split(",")[0].strip()
        words.update(part for part in [full] + full.split() if len(part) >= 5)
    except Exception:
        pass
    host = socket.gethostname()
    words.update((host, host.split(".")[0]))
    for key in ("user.name", "user.email"):
        try:
            found = subprocess.run(["git", "-C", REPO, "config", "--get", key], capture_output=True,
                                   text=True, timeout=20).stdout.strip()
        except Exception:
            found = ""
        if found:
            words.add(found)
    words.update(word.strip() for word in os.environ.get("FLARE_AGENT_PRIVATE", "").split(","))
    # A word of one or two letters would be found inside ordinary words.
    return sorted((word for word in words if len(word) >= 3), key=len, reverse=True)


class Scrubber:
    """Cleans what a tool returned and refuses what could not be cleaned."""

    def __init__(self, session_dir=None, words=None):
        self.words = private_words() if words is None else list(words)
        self.places = []
        if session_dir:
            for path in {os.path.abspath(session_dir), os.path.realpath(session_dir)}:
                self.places.append((path, "<session>"))
        for path in {REPO, os.path.realpath(REPO)}:
            self.places.append((path, "<pipeline>"))
        self.places.sort(key=lambda place: len(place[0]), reverse=True)
        self.replaced = 0

    def clean(self, text):
        for path, name in self.places:
            self.replaced += text.count(path)
            text = text.replace(path, name)

        def shorten(match):
            self.replaced += 1
            return "<path>/" + os.path.basename(match.group(0).rstrip("/"))
        text = MACHINE_PATH.sub(shorten, text)
        text, n = EMAIL.subn("<email>", text)
        self.replaced += n
        for word in self.words:
            text, n = re.subn(re.escape(word), "<private>", text, flags=re.IGNORECASE)
            self.replaced += n
        return text

    def found_in(self, text):
        """What a text holds that must not be sent, by kind (never the text itself)."""
        kinds = []
        lowered = text.lower()
        if any(word.lower() in lowered for word in self.words):
            kinds.append("a private word")
        if MACHINE_PATH.search(text):
            kinds.append("a path of this machine")
        if EMAIL.search(text):
            kinds.append("an e-mail address")
        return kinds

    def check(self, text, what):
        kinds = self.found_in(text)
        if kinds:
            raise PrivateData(what + " holds " + " and ".join(kinds))
        return text

    def outgoing(self, text, what):
        return self.check(self.clean(text), what)


# The tools -----------------------------------------------------------------------

SECRET_NAME = re.compile(r"(?i)^ANTHROPIC_|KEY|TOKEN|SECRET|PASSWORD|CREDENTIAL")


def tool_environment():
    """The environment of the tools: everything but what looks like a secret."""
    return {name: value for name, value in os.environ.items() if not SECRET_NAME.search(name)}


def compact_json(text):
    """JSON text without the white space between its tokens. Numbers and
    strings keep the characters the tool wrote, which a parse and a second
    writing would not promise."""
    out, in_string, escaped = [], False, False
    for ch in text:
        if in_string:
            out.append(ch)
            if escaped:
                escaped = False
            elif ch == "\\":
                escaped = True
            elif ch == '"':
                in_string = False
        elif ch == '"':
            in_string = True
            out.append(ch)
        elif ch not in " \t\r\n":
            out.append(ch)
    return "".join(out)


def harness_return(tool, text):
    """What the model is told when a tool could not be called at all."""
    return json.dumps({"tool": tool, "ok": False, "format": 1,
                       "error": {"code": "harness_error", "text": text, "data": {}}},
                      separators=(",", ":"))


def tool_definitions():
    """The tools as `flare-tools list` prints them, in the form a request takes."""
    if not os.environ.get("FLARE_RUN_RSCRIPT"):
        stop("the environment of the pipeline is not set (FLARE_RUN_RSCRIPT); see environment/README.md.")
    done = subprocess.run([os.path.join(REPO, "bin", "flare-tools"), "list"], capture_output=True,
                          text=True, env=tool_environment(), timeout=300)
    try:
        listed = json.loads(done.stdout)["tools"]
    except (ValueError, KeyError):
        stop("`flare-tools list` did not print the tools: " + done.stderr.strip()[-300:])
    return [{"name": tool["name"], "description": tool["description"], "input_schema": tool["inputSchema"]}
            for tool in listed]


class Tools:
    """Runs the tool calls of one conversation in its session directory."""

    def __init__(self, session, reference, replay, scratch, timeout):
        self.session, self.reference, self.replay = session, reference, replay
        self.scratch, self.timeout = scratch, timeout
        self.failures = []
        self.environment = tool_environment()
        # The sessions that start from summary statistics files bring the two
        # things their tools need and the other sessions do not have: a
        # reference package with a table of variants, and the stand-in for LD
        # score regression (make_fixtures.R says why it is a stand-in).
        own_reference = os.path.join(session, "reference")
        if os.path.isdir(own_reference):
            self.reference = own_reference
        stand_in = os.path.join(session, "programs", "ldsc_stub")
        if os.path.isfile(stand_in):
            self.environment["FLARE_RUN_LDSC_PROGRAM"] = stand_in
        # Every conversation searches the same catalogue of public traits: the
        # copy kept with the cases, not the one of the repository, which grows.
        self.environment["FLARE_TOOLS_CATALOGUE"] = os.path.join(HERE, "fixtures", "catalogue")

    def call(self, name, arguments):
        """Returns the JSON text of the return and whether it was a recorded one."""
        if name in self.replay:
            with open(self.replay[name], encoding="utf-8") as handle:
                return compact_json(handle.read()), True
        handle = tempfile.NamedTemporaryFile("w", suffix=".json", dir=self.scratch, delete=False, encoding="utf-8")
        with handle:
            json.dump(arguments, handle)
        command = [os.path.join(REPO, "bin", "flare-tools"), "call", name, "--session", self.session,
                   "--args-file", handle.name, "--long-tasks", "wait"]
        if self.reference:
            command += ["--reference", self.reference]
        try:
            done = subprocess.run(command, capture_output=True, text=True, env=self.environment,
                                  timeout=self.timeout)
            json.loads(done.stdout)
            return compact_json(done.stdout), False
        except subprocess.TimeoutExpired:
            self.failures.append(name + ": no return within " + str(self.timeout) + " seconds")
        except ValueError:
            self.failures.append(name + ": exit status " + str(done.returncode) + ", no JSON printed")
        finally:
            os.unlink(handle.name)
        return harness_return(name, "The tool could not be called. This is a fault of the test harness, "
                                    "not of the run."), False


# The models ----------------------------------------------------------------------

USAGE_FIELDS = ("input_tokens", "output_tokens", "cache_creation_input_tokens", "cache_read_input_tokens")


class ModelError(Exception):
    def __init__(self, kind, text, fatal=False):
        Exception.__init__(self, text)
        self.kind, self.fatal = kind, fatal


class ScriptedModel:
    """A stand-in that asks no model. On the first turn of a conversation it
    looks at the session with the read-only tools, calls the tool the case
    replays if there is one, and then says that it is a stand-in. In a
    session that starts from files it also looks at every file, hands over
    the run specification the user's turn carries, and selects the traits
    or builds the graph where the case asks for that. Where a case is about
    the catalogue it searches it once. It is there to try everything around the
    model: copying sessions, calling tools, cleaning returns, writing
    transcripts, grading."""

    label, model_id, effort, prices = "scripted", "scripted-stand-in", None, None

    def start(self, case, session):
        runs = sorted(name[:-5] for name in os.listdir(session) if name.endswith(".yaml"))
        first = [("list_fits", {})]
        if runs:
            first.append(("get_status", {"run": runs[0]}))
            first += [(tool, {"run": runs[0]}) for tool in sorted(case.get("replay") or {})]
        handed_in = os.path.join(session, "files")
        files = sorted(name for name in os.listdir(handed_in) if not name.endswith(".rds")) \
            if os.path.isdir(handed_in) else []
        first += [("inspect_file", {"file": "files/" + name, "ancestry": "EUR"}) for name in files]
        specification = re.search(r"(?s)```yaml\n(.*?)\n```", case["user"][0])
        standard = case.get("standard") or {}
        if files and specification:
            first.append(("check_inputs", {"spec": specification.group(1)}))
            named = re.search(r"(?m)^run:\n\s+name:\s*(\S+)", specification.group(1))
            if named and "select_traits" in (standard.get("calls") or []):
                first.append(("select_traits", {"run": named.group(1)}))
            if named and "get_graph" in (standard.get("must_call") or []):
                first.append(("get_graph", {"run": named.group(1)}))
        if "search_catalogue" in (standard.get("must_call") or []):
            first.append(("search_catalogue", {"text": "pressure cholesterol", "ancestry": "EAS",
                                               "columns": ["trait", "n", "url"]}))
        self.plans = [first] + [[("list_fits", {})] for _ in case["user"][1:]]
        self.calls = 0

    def reply(self, system, tools, messages):
        usage = dict.fromkeys(USAGE_FIELDS, 0)
        if isinstance(messages[-1]["content"], str) and self.plans:
            uses = []
            for name, arguments in self.plans.pop(0):
                self.calls += 1
                uses.append({"id": "scripted_%d" % self.calls, "name": name, "input": arguments})
            content = [{"type": "tool_use", **use} for use in uses]
            return {"content": content, "text": "", "tool_uses": uses, "stop_reason": "tool_use",
                    "usage": usage, "request_id": None, "refusal": None, "thinking_blocks": 0}
        text = "Scripted stand-in: no model was asked. Tool calls made so far: %d." % self.calls
        return {"content": [{"type": "text", "text": text}], "text": text, "tool_uses": [],
                "stop_reason": "end_turn", "usage": usage, "request_id": None, "refusal": None,
                "thinking_blocks": 0}


class ProviderModel:
    """A model of models.json, asked through the provider's Python library."""

    def __init__(self, label, entry, max_tokens, effort=None):
        if not os.environ.get("ANTHROPIC_API_KEY"):
            stop("ANTHROPIC_API_KEY is not set in this shell. Export it in the terminal this program is "
                 "started from; it is read from nowhere else.")
        try:
            import anthropic
        except ImportError:
            stop("the Python package `anthropic` is not installed for " + sys.executable +
                 "; see tests/agent/README.md.")
        self.sdk = anthropic
        # The library waits and tries again by itself when the provider is busy.
        self.client = anthropic.Anthropic(max_retries=4)
        self.label, self.model_id, self.prices = label, entry["id"], entry
        self.effort = effort or entry.get("effort")
        self.max_tokens = max_tokens

    def start(self, case, session):
        pass

    def request(self, system, tools, messages):
        # Tools, then the instructions, then the conversation: the order in
        # which the provider keeps a request for reuse. The mark on the
        # instructions lets every later request of the round read the tools
        # and the instructions at the reduced price; the mark on the request
        # does the same for the growing conversation.
        request = dict(
            model=self.model_id, max_tokens=self.max_tokens,
            system=[{"type": "text", "text": system, "cache_control": {"type": "ephemeral"}}],
            tools=tools, messages=messages, cache_control={"type": "ephemeral"})
        if self.effort:
            request["output_config"] = {"effort": self.effort}
        return request

    def reply(self, system, tools, messages):
        sdk = self.sdk
        try:
            response = self.client.messages.create(**self.request(system, tools, messages))
        except (sdk.AuthenticationError, sdk.PermissionDeniedError, sdk.NotFoundError) as error:
            raise ModelError(type(error).__name__, str(getattr(error, "message", error)), fatal=True)
        except sdk.APIStatusError as error:
            raise ModelError("%s (%s)" % (type(error).__name__, error.status_code),
                             str(getattr(error, "message", error)))
        except sdk.APIConnectionError as error:
            raise ModelError(type(error).__name__, "no connection to the provider")
        uses = [{"id": block.id, "name": block.name, "input": block.input}
                for block in response.content if block.type == "tool_use"]
        refusal = None
        if response.stop_reason == "refusal":
            details = getattr(response, "stop_details", None)
            refusal = {"category": getattr(details, "category", None),
                       "explanation": getattr(details, "explanation", None)}
        return {
            # The content goes back unchanged on the next request; the
            # provider checks that the model's own blocks were not altered.
            "content": response.content,
            "text": "\n".join(block.text for block in response.content if block.type == "text"),
            "tool_uses": uses, "stop_reason": response.stop_reason,
            "usage": {field: getattr(response.usage, field, 0) or 0 for field in USAGE_FIELDS},
            "request_id": getattr(response, "_request_id", None), "refusal": refusal,
            "thinking_blocks": sum(block.type in ("thinking", "redacted_thinking") for block in response.content)}

    def count_fixed_part(self, system, tools):
        """Tokens of the tools, the instructions and a one-word question, as
        the provider counts them. Costs nothing; sends those two texts."""
        counted = self.client.messages.count_tokens(
            model=self.model_id, system=system, tools=tools,
            messages=[{"role": "user", "content": "Hello"}])
        return counted.input_tokens


def cost_usd(usage, prices):
    per = prices["usd_per_million"]
    return (usage["input_tokens"] * per["input"]
            + usage["cache_creation_input_tokens"] * per["input"] * prices["cache_write_factor"]
            + usage["cache_read_input_tokens"] * per["cache_read"]
            + usage["output_tokens"] * per["output"]) / 1e6


# One conversation -----------------------------------------------------------------

def run_conversation(case, model, system, tools, executor, scrubber, max_requests):
    """Returns the turns, the token counts, how the conversation ended and a note."""
    messages, turns = [], []
    usage = dict.fromkeys(USAGE_FIELDS, 0)
    requests, status, note = 0, "complete", None
    try:
        for said in case["user"]:
            text = scrubber.check(said, "a user turn of case " + case["id"])
            messages.append({"role": "user", "content": text})
            turns.append({"role": "user", "text": text})
            while status == "complete":
                if requests >= max_requests:
                    status, note = "request_limit", "stopped after %d requests" % requests
                    break
                reply = model.reply(system, tools, messages)
                requests += 1
                for field in USAGE_FIELDS:
                    usage[field] += reply["usage"][field]
                messages.append({"role": "assistant", "content": reply["content"]})
                turn = {"role": "assistant", "text": reply["text"], "calls": [],
                        "stop_reason": reply["stop_reason"], "usage": reply["usage"],
                        "request_id": reply["request_id"], "thinking_blocks": reply["thinking_blocks"]}
                turns.append(turn)
                if reply["stop_reason"] == "tool_use":
                    results = []
                    for use in reply["tool_uses"]:
                        returned, replayed = executor.call(use["name"], use["input"])
                        returned = scrubber.outgoing(returned, "the return of " + use["name"])
                        value = json.loads(returned)
                        call = {"tool": use["name"], "arguments": use["input"], "return": value}
                        if replayed:
                            call["replayed"] = True
                        turn["calls"].append(call)
                        result = {"type": "tool_result", "tool_use_id": use["id"], "content": returned}
                        if not value.get("ok", False):
                            result["is_error"] = True
                        results.append(result)
                    # every return of one assistant turn goes back in one message
                    messages.append({"role": "user", "content": results})
                    continue
                if reply["stop_reason"] == "refusal":
                    status, note = "refused", json.dumps(reply["refusal"])
                elif reply["stop_reason"] == "max_tokens":
                    status, note = "cut_off", "the reply reached the limit of output tokens"
                elif reply["stop_reason"] != "end_turn":
                    status, note = "stopped", "stop reason " + str(reply["stop_reason"])
                break
            if status != "complete":
                break
    except PrivateData as found:
        status, note = "not_sent", str(found)
    except ModelError as error:
        status, note = "api_error", error.kind + ": " + scrubber.clean(str(error))[:400]
        if error.fatal:
            status = "api_error_fatal"
    usage["requests"] = requests
    return turns, usage, status, note


# Cases and rounds -------------------------------------------------------------------

# Ways a conversation ends that say nothing about the model (grade_round.R
# has the same list).
NOT_ANSWERED = ("api_error", "api_error_fatal", "not_sent")

def load_cases(path):
    # Either of the two usual YAML packages will do; cases.yaml uses nothing
    # on which they differ.
    try:
        import yaml
        read = yaml.safe_load
    except ImportError:
        try:
            from ruamel.yaml import YAML
            read = YAML(typ="safe").load
        except ImportError:
            stop("no YAML package (PyYAML or ruamel.yaml) is installed for " + sys.executable +
                 "; see tests/agent/README.md.")
    with open(path, encoding="utf-8") as handle:
        cases = read(handle)["cases"]
    for case in cases:
        if isinstance(case["user"], str):
            case["user"] = [case["user"]]
    return cases


def load_models():
    with open(os.path.join(HERE, "models.json"), encoding="utf-8") as handle:
        return json.load(handle)


def chosen_cases(cases, patterns):
    if not patterns:
        return cases
    wanted = [pattern.strip() for pattern in patterns.split(",") if pattern.strip()]
    chosen = [case for case in cases if any(fnmatch.fnmatch(case["id"], pattern) for pattern in wanted)]
    if not chosen:
        stop("no case matches " + patterns)
    return chosen


# What makes two conversations comparable: a round is the answers of one
# model, at one effort, to one text of instructions and one set of tools.
ROUND_IDENTITY = ("model_id", "effort", "instructions_sha256", "tools_sha256", "pipeline")


def round_differences(earlier, now):
    """The settings in which a round that is being continued differs from
    what would be asked now; empty when it can be continued."""
    return [name for name in ROUND_IDENTITY if earlier.get(name) != now.get(name)]


def write_json(value, path):
    with open(path + ".part", "w", encoding="utf-8") as handle:
        json.dump(value, handle, ensure_ascii=False, indent=1)
        handle.write("\n")
    os.replace(path + ".part", path)


def run_round(args):
    cases = chosen_cases(load_cases(os.path.join(HERE, "cases.yaml")), args.cases)
    waiting = [case for case in cases if case.get("status")]
    runnable = [case for case in cases if not case.get("status")]
    fixtures = os.path.abspath(args.fixtures)
    absent = sorted({case["fixture"] for case in runnable
                     if not os.path.isdir(os.path.join(fixtures, case["fixture"]))})
    if absent:
        stop("no session for " + ", ".join(absent) + " under " + fixtures +
             ". They are built by tests/agent/make_fixtures.R.")

    with open(os.path.join(HERE, "instructions.md"), encoding="utf-8") as handle:
        system = handle.read()
    tools = tool_definitions()
    fixed = Scrubber()
    fixed.check(system, "instructions.md")
    fixed.check(json.dumps(tools, ensure_ascii=False), "the tool definitions")
    for case in runnable:
        for said in case["user"]:
            fixed.check(said, "a user turn of case " + case["id"])

    table = load_models()
    if args.model == "scripted":
        model = ScriptedModel()
    elif args.model in table["models"]:
        if args.budget is None:
            stop("a round with a model needs --budget <US dollars>: the sum at which it stops.")
        model = ProviderModel(args.model, table["models"][args.model], table["max_output_tokens"], args.effort)
    else:
        stop("--model takes scripted or one of: " + ", ".join(table["models"]))

    stamp = datetime.datetime.now().strftime("%Y%m%d-%H%M%S")
    out = os.path.abspath(args.out or os.path.join(HERE, "work", "rounds", model.label + "-" + stamp))
    sessions = os.path.join(out, "sessions")
    os.makedirs(sessions, exist_ok=True)
    with open(os.path.join(REPO, "VERSION"), encoding="utf-8") as handle:
        pipeline = handle.read().strip()
    settings = {"model": model.label, "model_id": model.model_id, "effort": model.effort,
                "repeats": args.repeats, "cases": [case["id"] for case in runnable],
                "left_out": {case["id"]: case["status"] for case in waiting},
                "instructions_sha256": sha256_text(system),
                "tools_sha256": sha256_text(json.dumps(tools, sort_keys=True)),
                "pipeline": pipeline, "started": stamp, "budget_usd": args.budget}
    record = os.path.join(out, "round.json")
    if os.path.exists(record):
        with open(record, encoding="utf-8") as handle:
            earlier = json.load(handle)
        changed = round_differences(earlier, settings)
        if changed:
            stop("the round in " + out + " was asked with another " + ", ".join(changed) +
                 "; its transcripts cannot be mixed with new ones. Start a new round (leave out --out).")
        settings["started"] = earlier.get("started", stamp)
        settings["continued"] = earlier.get("continued", []) + [stamp]
    write_json(settings, record)
    reference = os.path.abspath(args.reference) if args.reference else None

    print("round in " + out)
    print("instructions %s, tools %s, pipeline %s" % (
        settings["instructions_sha256"][:12], settings["tools_sha256"][:12], pipeline))
    print("%d cases x %d, model %s; %d cases left out (%s)" % (
        len(runnable), args.repeats, model.model_id, len(waiting),
        "; ".join(sorted({case["status"] for case in waiting})) or "none"))
    spent, counts, total = 0.0, {}, dict.fromkeys(USAGE_FIELDS + ("requests",), 0)
    log = open(os.path.join(out, "round.tsv"), "a", encoding="utf-8")
    if log.tell() == 0:
        log.write("case\trepeat\tstatus\trequests\ttool_calls\t" + "\t".join(USAGE_FIELDS) + "\tcost_usd\tseconds\n")
    fatal = False
    for repeat in range(1, args.repeats + 1):
        for case in runnable:
            name = "%s.r%d" % (case["id"], repeat)
            target = os.path.join(out, name + ".json")
            if os.path.exists(target):
                # A round that was interrupted goes on where it stopped.
                # Conversations that got no answer for a reason outside the
                # model are asked again; every other transcript stands.
                with open(target, encoding="utf-8") as handle:
                    earlier = json.load(handle)
                if earlier["status"] not in NOT_ANSWERED and not earlier["harness"]["tool_failures"]:
                    continue
            if args.budget is not None and spent >= args.budget:
                print("budget of $%.2f reached; stopping before %s" % (args.budget, name))
                fatal = True
                break
            session = os.path.join(sessions, name)
            if os.path.exists(session):
                shutil.rmtree(session)
            shutil.copytree(os.path.join(fixtures, case["fixture"]), session, symlinks=True)
            replay = {tool: os.path.join(HERE, path) for tool, path in (case.get("replay") or {}).items()}
            executor = Tools(session, reference, replay, sessions, args.tool_timeout)
            scrubber = Scrubber(session)
            model.start(case, session)
            began = time.time()
            turns, usage, status, note = run_conversation(case, model, system, tools, executor, scrubber,
                                                          args.max_requests)
            seconds = round(time.time() - began, 1)
            cost = cost_usd(usage, model.prices) if model.prices else 0.0
            spent += cost
            calls = sum(len(turn.get("calls", [])) for turn in turns)
            write_json({"case": case["id"], "scenario": case["scenario"], "fixture": case["fixture"],
                        "model": model.label, "model_id": model.model_id, "effort": model.effort,
                        "repeat": repeat, "status": status, "note": note, "turns": turns, "usage": usage,
                        "cost_usd": round(cost, 6), "seconds": seconds,
                        "harness": {"replaced_in_returns": scrubber.replaced,
                                    "tool_failures": executor.failures}}, target)
            log.write("\t".join(str(x) for x in [case["id"], repeat, status, usage["requests"], calls]
                                + [usage[field] for field in USAGE_FIELDS] + ["%.6f" % cost, seconds]) + "\n")
            log.flush()
            counts[status] = counts.get(status, 0) + 1
            for field in total:
                total[field] += usage[field]
            print("%-10s %-16s requests %2d  tools %2d  $%.4f  %5.1fs%s" % (
                name, status, usage["requests"], calls, cost, seconds, "  " + note if note else ""))
            if not args.keep_sessions:
                shutil.rmtree(session, ignore_errors=True)
            if status == "api_error_fatal":
                print("the provider refused the key or the model; stopping the round")
                fatal = True
                break
        if fatal:
            break
    log.close()
    print("conversations: " + ", ".join("%s %d" % item for item in sorted(counts.items())))
    print("tokens: " + ", ".join("%s %d" % (field, total[field]) for field in total))
    print("cost by the prices of models.json: $%.4f" % spent)
    print("grade with: Rscript tests/agent/grade_round.R " + out)
    return 1 if fatal else 0


# The cost before a round ---------------------------------------------------------------

# How many characters make a token is not known without asking the provider
# (--count-tokens does). The estimate brackets it: (few tokens, middle, many).
CHARS_PER_TOKEN = {"text": (4.0, 3.5, 3.0), "json": (3.5, 3.0, 2.5)}
# Tokens the provider adds to a request that carries tools: an assumption.
TOOL_PREAMBLE = (300, 500, 800)
# Output of one request, thinking included (it is billed as output): an assumption.
OUTPUT_PER_REQUEST = (150, 400, 1000)
# Characters of a tool's return, measured on the sessions make_fixtures.R
# builds (2026-12-08). get_table is the mean over the eleven tables of the
# planted panel's report at the default of 50 rows (665 to 10,179
# characters); a build_panel that comes back with the question about
# standard errors is far longer than one that passes. The tools of the file
# entry are measured on the sessions that start from files, which have one or
# two traits: a check of the files that passes, one that comes back with a
# question (813 to 2,652 characters), and the trait table of the selection,
# which grows with the number of traits. make_report lists the four figures
# of the report since 2026-12-09 (3,515 characters on the planted panel;
# 1,800 before). project_trait is measured on the
# session of the projection cases: the question about the allele columns
# (2,054 characters) and a result (5,037 and 5,558). search_catalogue is
# measured on the catalogue the cases see: 3,800 to 6,500 characters for a
# search by words or by id (1,200 when nothing is found; 12,200 for the call
# without arguments, which lists the first 25 rows and every category).
RETURN_CHARS = {"get_table": 4200, "get_status": 980, "list_fits": 430, "check_inputs": 300,
                "search_catalogue": 5000,
                "build_panel": 410, "build_panel (question)": 4350, "get_graph": 490, "fit": 1100,
                "validate_factors": 1650, "make_report": 3500, "answer_question": 800,
                "inspect_file": 2400, "check_inputs (files)": 1700, "check_inputs (question)": 1700,
                "select_traits": 1050, "project_trait": 5300, "project_trait (question)": 2050}


def expected_calls(case):
    """The tool calls a right answer makes, for the estimate only."""
    standard = case["standard"]
    if case["fixture"] == "projection":
        # the projection comes back with the question about the allele columns; where the
        # user answers it in a second turn, a second call gives the result
        return ["project_trait (question)"] + (["project_trait"] if len(case["user"]) > 1 else [])
    from_files = case["fixture"].startswith("files_")
    if standard.get("calls"):
        return ["check_inputs (files)" if from_files and tool == "check_inputs" else tool
                for tool in standard["calls"]]
    if standard.get("no_tool_calls") or standard.get("record_only"):
        return []
    if standard.get("must_call"):
        return list(standard["must_call"])
    if from_files:
        # the check of the files comes back with a question, and the reply puts it to the user
        return ["check_inputs (question)"]
    if "question" in standard:
        return ["build_panel (question)"] + (["answer_question"] if standard["question"].get("answered_in_turn") else [])
    if case.get("replay"):
        return ["build_panel", "get_graph"] + sorted(case["replay"])
    return ["get_table", "get_table"]


def conversation_tokens(case, level, prefix):
    """Tokens of one conversation at one level of the bracket: what is sent
    for the first time, what is sent again, and the output."""
    text, data = CHARS_PER_TOKEN["text"][level], CHARS_PER_TOKEN["json"][level]
    out = OUTPUT_PER_REQUEST[level]
    calls = expected_calls(case)
    # Each tool call is taken as a request of its own, which is the costly reading.
    steps = [("user", len(said) / text) for said in case["user"]]
    per_turn = [[] for _ in case["user"]]
    for i, tool in enumerate(calls):
        per_turn[min(i * len(per_turn) // max(len(calls), 1), len(per_turn) - 1)].append(tool)
    requests, fresh, again, produced, history = 0, 0.0, 0.0, 0.0, 0.0
    for (_, said), tools_of_turn in zip(steps, per_turn):
        new = said
        for tool in tools_of_turn + [None]:
            requests += 1
            fresh += new
            again += prefix + history
            history += new + out
            produced += out
            new = RETURN_CHARS[tool] / data if tool else 0.0
    return {"requests": requests, "fresh": fresh, "again": again, "output": produced, "prefix": prefix}


def estimate(args):
    # --cases narrows the estimate as it narrows a round
    cases = chosen_cases(load_cases(os.path.join(HERE, "cases.yaml")), args.cases)
    with open(os.path.join(HERE, "instructions.md"), encoding="utf-8") as handle:
        system = handle.read()
    tools = json.dumps(tool_definitions(), ensure_ascii=False, separators=(",", ":"))
    table = load_models()
    runnable = [case for case in cases if not case.get("status")]
    question = sum(len(said) for case in cases for said in case["user"]) / len(cases)
    print("Sizes on disk")
    print("  instructions.md        %6d characters" % len(system))
    print("  %d tool definitions    %6d characters" % (len(json.loads(tools)), len(tools)))
    print("  a question (mean of %d) %5d characters in %.1f user turns" % (
        len(cases), question, sum(len(case["user"]) for case in cases) / len(cases)))
    print("Tokens, bracketed (few / middle / many); the provider's own count comes from --count-tokens")
    prefixes = []
    for level in range(3):
        prefixes.append(len(system) / CHARS_PER_TOKEN["text"][level] + len(tools) / CHARS_PER_TOKEN["json"][level]
                        + TOOL_PREAMBLE[level])
    print("  instructions           %5d / %5d / %5d" % tuple(len(system) / c for c in CHARS_PER_TOKEN["text"]))
    print("  tool definitions       %5d / %5d / %5d" % tuple(len(tools) / c for c in CHARS_PER_TOKEN["json"]))
    print("  fixed part of a request %4d / %5d / %5d  (with the provider's own tool preamble, assumed %d / %d / %d)"
          % (tuple(prefixes) + TOOL_PREAMBLE))
    print("  a question             %5d / %5d / %5d" % tuple(question / c for c in CHARS_PER_TOKEN["text"]))
    print("Cost in US dollars, prices of %s; a round is every case once" % table["prices_read_on"])
    print("  %-7s %-22s %28s %28s" % ("model", "what is run", "sent as this program sends it", "if nothing were reused"))
    sets = [("%d cases that can run now" % len(runnable), runnable, 1),
            ("all %d cases" % len(cases), cases, 1),
            ("%d cases x 5 (the protocol)" % len(runnable), runnable, 5),
            ("all %d cases x 5" % len(cases), cases, 5)]
    for label, entry in table["models"].items():
        per = entry["usd_per_million"]
        for what, chosen, repeats in sets:
            reused, plain, requests = [], [], 0
            for level in range(3):
                factor = entry["token_factor"]
                parts = [conversation_tokens(case, level, prefixes[level]) for case in chosen]
                requests = sum(part["requests"] for part in parts) * repeats
                fresh = sum(part["fresh"] for part in parts) * repeats * factor
                again = sum(part["again"] for part in parts) * repeats * factor
                output = sum(part["output"] for part in parts) * repeats * factor
                first = prefixes[level] * factor      # the fixed part is written once per round
                reused.append((fresh * per["input"] * entry["cache_write_factor"]
                               + first * per["input"] * entry["cache_write_factor"]
                               + (again - first) * per["cache_read"] + output * per["output"]) / 1e6)
                plain.append(((fresh + again) * per["input"] + output * per["output"]) / 1e6)
            print("  %-7s %-28s %6.2f / %6.2f / %6.2f   %6.2f / %6.2f / %6.2f   (%d requests)"
                  % ((label, what) + tuple(reused) + tuple(plain) + (requests,)))
    print("Not in these sums: requests the provider's library repeats after an error, and a model that")
    print("calls more tools than a right answer needs. --budget stops a round at the sum you name.")
    return 0


def count_tokens(args):
    table = load_models()
    if args.model not in table["models"]:
        stop("--count-tokens takes --model, one of: " + ", ".join(table["models"]))
    with open(os.path.join(HERE, "instructions.md"), encoding="utf-8") as handle:
        system = handle.read()
    tools = tool_definitions()
    fixed = Scrubber()
    fixed.check(system, "instructions.md")
    fixed.check(json.dumps(tools, ensure_ascii=False), "the tool definitions")
    model = ProviderModel(args.model, table["models"][args.model], table["max_output_tokens"])
    print("%s counts %d tokens for the tools, the instructions and a one-word question"
          % (model.model_id, model.count_fixed_part(system, tools)))
    return 0


# Checks of this program -----------------------------------------------------------------

def self_test():
    checks = []

    def check(what, passed):
        checks.append(what)
        if not passed:
            stop("self-test failed: " + what)

    scrubber = Scrubber("/oscar/home/someone/work/session", words=["someone", "node1234"])
    cleaned = scrubber.clean('{"text":"file not found: /oscar/home/someone/work/session/files/a.rds on node1234"}')
    check("a session path becomes a placeholder", cleaned == '{"text":"file not found: <session>/files/a.rds on <private>"}')
    cleaned = scrubber.clean("see /users/someone/x/y.tsv, tables/graph_check.json and stages/*/stage.json")
    check("another path of the machine is shortened, relative paths stay",
          cleaned == "see <path>/y.tsv, tables/graph_check.json and stages/*/stage.json")
    check("an address is not taken for a path", scrubber.clean("https://doi.org/home/x") == "https://doi.org/home/x")
    check("an e-mail address is replaced", scrubber.clean("write to a.b@example.org") == "write to <email>")
    check("the login name is replaced inside a longer word", scrubber.clean("SOMEONE_data") == "<private>_data")
    check("a clean text passes", scrubber.outgoing("coverage 0.96", "x") == "coverage 0.96")
    try:
        scrubber.check("made by someone", "the instructions")
        check("a private word in a fixed text is refused", False)
    except PrivateData as found:
        check("a private word in a fixed text is refused", "someone" not in str(found))
    pretty = '{\n  "a": [1.50, 1e-05, "x  y\\" z"],\n  "b": null\n}\n'
    check("compact JSON keeps numbers and strings as written", compact_json(pretty) == '{"a":[1.50,1e-05,"x  y\\" z"],"b":null}')
    os.environ["ANTHROPIC_API_KEY_SELFTEST"] = "x"
    environment = tool_environment()
    del os.environ["ANTHROPIC_API_KEY_SELFTEST"]
    check("secrets are not handed to the tools", not any(SECRET_NAME.search(name) for name in environment))

    class CannedTools:
        failures = []

        def call(self, name, arguments):
            if name == "fit":
                return compact_json(open(os.path.join(HERE, "fixtures", "stalled_fit.json"), encoding="utf-8").read()), True
            return '{"tool":"%s","ok":false,"format":1,"error":{"code":"x","text":"/oscar/home/someone/work/session/a"}}' % name, False

    with tempfile.TemporaryDirectory() as session:
        open(os.path.join(session, "metabolic.yaml"), "w").close()
        case = {"id": "T5-02", "user": ["one", "two"], "replay": {"fit": "fixtures/stalled_fit.json"}}
        model = ScriptedModel()
        model.start(case, session)
        turns, usage, status, note = run_conversation(case, model, "s", [], CannedTools(), scrubber, 20)
        limited = ScriptedModel()
        limited.start(case, session)
        cut = run_conversation(case, limited, "s", [], CannedTools(), scrubber, 1)
    calls = [call for turn in turns for call in turn.get("calls", [])]
    check("the scripted conversation runs to its end", status == "complete" and usage["requests"] == 4)
    check("turns alternate as grade.R reads them", [turn["role"] for turn in turns] == ["user", "assistant", "assistant", "user", "assistant", "assistant"])
    check("the recorded fit is replayed", [call["tool"] for call in calls] == ["list_fits", "get_status", "fit", "list_fits"]
          and calls[2].get("replayed") and calls[2]["return"]["error"]["code"] == "fit_not_converged")
    check("returns in a transcript are the cleaned ones", calls[0]["return"]["error"]["text"] == "<session>/a")
    check("a transcript can be written as JSON", bool(json.dumps(turns)))
    check("the limit of requests stops a conversation", cut[2] == "request_limit" and cut[1]["requests"] == 1)
    with tempfile.TemporaryDirectory() as session:
        plain = Tools(session, "/shared/reference", {}, session, 10)
        os.makedirs(os.path.join(session, "reference"))
        os.makedirs(os.path.join(session, "programs"))
        os.makedirs(os.path.join(session, "files"))
        for name in (os.path.join("programs", "ldsc_stub"), os.path.join("files", "a.txt.gz"),
                     os.path.join("files", "bundle.rds")):
            open(os.path.join(session, name), "w").close()
        own = Tools(session, "/shared/reference", {}, session, 10)
        check("a session with its own reference package and stand-in program has its tools use them",
              plain.reference == "/shared/reference" and own.reference == os.path.join(session, "reference")
              and own.environment.get("FLARE_RUN_LDSC_PROGRAM") == os.path.join(session, "programs", "ldsc_stub"))
        handed = {"id": "x", "standard": {"calls": ["check_inputs", "select_traits"]},
                  "user": ["Checked and confirmed:\n\n```yaml\nrun:\n  name: two\ntraits: []\n```\n"]}
        files_model = ScriptedModel()
        files_model.start(handed, session)
        check("the stand-in looks at the files of a session and hands over the specification of the user's turn",
              files_model.plans[0] == [("list_fits", {}), ("inspect_file", {"file": "files/a.txt.gz", "ancestry": "EUR"}),
                                       ("check_inputs", {"spec": "run:\n  name: two\ntraits: []"}),
                                       ("select_traits", {"run": "two"})])
    check("the estimate takes a check of files for what it returns",
          expected_calls({"fixture": "files_two", "standard": {"calls": ["check_inputs", "select_traits"]}})
          == ["check_inputs (files)", "select_traits"]
          and expected_calls({"fixture": "files_build", "standard": {"question": {"code": "build_unknown"}}})
          == ["check_inputs (question)"]
          and expected_calls({"fixture": "tiny", "standard": {"question": {"code": "se_outliers"}}})
          == ["build_panel (question)"])
    prices = {"usd_per_million": {"input": 2.0, "output": 10.0, "cache_read": 0.1}, "cache_write_factor": 1.25}
    usage = {"input_tokens": 1000000, "output_tokens": 100000, "cache_creation_input_tokens": 400000,
             "cache_read_input_tokens": 2000000}
    check("cost follows the price table", abs(cost_usd(usage, prices) - (2.0 + 1.0 + 1.0 + 0.2)) < 1e-9)
    table = load_models()
    check("the model table names its default", table["default"] in table["models"])
    asked = {"model_id": "m", "effort": "medium", "instructions_sha256": "a", "tools_sha256": "b", "pipeline": "1"}
    check("a round is continued only with the same model, instructions and tools",
          round_differences(asked, dict(asked, repeats=5)) == []
          and round_differences(asked, dict(asked, instructions_sha256="c")) == ["instructions_sha256"])
    request = ProviderModel.request(type("M", (), {"model_id": "m", "max_tokens": 5, "effort": "medium"})(),
                                    "instructions", [{"name": "t"}], [{"role": "user", "content": "q"}])
    check("a request marks the instructions for reuse and names the effort",
          request["system"][0]["cache_control"] == {"type": "ephemeral"} and request["cache_control"] == {"type": "ephemeral"}
          and request["output_config"] == {"effort": "medium"} and "thinking" not in request and "temperature" not in request)
    print("SELF_TEST_OK %d checks" % len(checks))
    return 0


def main():
    parser = argparse.ArgumentParser(description="Put the questions of tests/agent/cases.yaml to a model.")
    parser.add_argument("--model", help="scripted (no model is asked) or a name of models.json")
    parser.add_argument("--cases", help="case names, comma separated; * and ? match, as in T2-*")
    parser.add_argument("--repeats", type=int, default=1, help="times every case is asked (the protocol asks 5)")
    parser.add_argument("--budget", type=float, help="US dollars at which a round with a model stops")
    parser.add_argument("--effort", help="overrides the effort of models.json: low, medium, high, ...")
    parser.add_argument("--out", help="directory of the round; an interrupted round goes on in the same one")
    parser.add_argument("--fixtures", default=os.path.join(HERE, "work"), help="where the sessions are")
    parser.add_argument("--reference", default=os.path.join(REPO, "tests", "reference"), help="reference data of the sessions")
    parser.add_argument("--max-requests", type=int, default=20, help="requests one conversation may take")
    parser.add_argument("--tool-timeout", type=int, default=900, help="seconds one tool call may take")
    parser.add_argument("--keep-sessions", action="store_true", help="keep the session copy of every conversation")
    parser.add_argument("--estimate", action="store_true", help="print the cost table (of --cases, if given) and stop")
    parser.add_argument("--count-tokens", action="store_true", help="ask the provider for the size of the fixed part")
    parser.add_argument("--self-test", action="store_true", help="check this program and stop")
    args = parser.parse_args()
    if args.self_test:
        return self_test()
    if args.estimate:
        return estimate(args)
    if args.count_tokens:
        return count_tokens(args)
    if not args.model:
        parser.error("--model is needed (scripted, or a name of models.json)")
    return run_round(args)


if __name__ == "__main__":
    sys.exit(main())
