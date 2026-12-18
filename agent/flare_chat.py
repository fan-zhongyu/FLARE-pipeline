#!/usr/bin/env python3
"""Talk to the FLARE pipeline in plain language, with a model account of your own.

    flare-chat --session DIR                    a conversation about the files and runs of DIR
    flare-chat --session DIR --model scripted   the same without a model: no key, no network, no cost
    flare-chat --session DIR --mcp-config       what an MCP client needs to reach the same tools
    flare-chat --self-test                      checks of this program; needs nothing

This is the assistant of the agent-layer benchmark outside the benchmark. The
model gets the instructions of tests/agent/instructions.md and the definitions
of the pipeline's tools, and every tool it calls is run by `bin/flare-tools
call` in the session directory; the model has no other way to the machine.
The parts that decide what a conversation is (how a request is made, how a
tool return goes back, what is cleaned before it is sent, what a request
costs) are the ones of tests/agent/run_cases.py, so that what was measured
there holds here. agent/tested.json says what the recorded rounds were asked
with, and this program says at its start whether it asks the same.

Four things it is strict about.

The key. It is read from the environment by the model library (agent/README.md
names the variable), here and nowhere else. This program never prints it,
never writes it, and takes it out of the environment of the tools it starts.

What leaves the machine. The instructions, the tool definitions, what the
user types and what the tools return go to the model provider. Paths of this
machine, the login name, the host name and e-mail addresses are replaced by
placeholders first, also in what the user types. What a tool returns can hold
rows of the user's files (the first rows of a file the assistant looks at)
and rows of result tables: that is what the conversation is about, and it is
sent.

Money. The cost of every request is computed from the token counts the
provider reports and the prices in tests/agent/models.json, and no request is
made once the sum has reached --budget.

The record. What was sent and what came back is written into conversations/
of the session, one file per conversation, after every turn.
"""

import argparse
import datetime
import json
import os
import re
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)
INSTRUCTIONS = os.path.join(REPO, "tests", "agent", "instructions.md")
sys.path.insert(0, os.path.join(REPO, "tests", "agent"))
sys.dont_write_bytecode = True   # leave no compiled copy of the benchmark program in the repository
import run_cases as runner  # noqa: E402  the benchmark program, whose parts are used here


def stop(text):
    sys.exit("flare-chat: " + text)


def from_runner(function, *arguments):
    """Calls a part of the benchmark program. When that part gives up, what
    it says is said under the name of this program."""
    try:
        return function(*arguments)
    except SystemExit as given_up:
        text = str(given_up.code)
        stop(text[len("run_cases: "):] if text.startswith("run_cases: ") else text)


# What leaves the machine ---------------------------------------------------------

class MachineScrubber(runner.Scrubber):
    """The cleaning of the benchmark program, made fit for machines other
    than the one the benchmark ran on. The directories the tools were pointed
    at get placeholders of their own. A path under the home directory is
    shortened wherever that directory is (the benchmark program knows a fixed
    list of trees). And a private word made of letters only is replaced where
    it stands by itself or as a part of a path or an identifier, not inside a
    longer word: a login name such as `chang` or `sam` must not turn
    `changed` or `sample` in a tool return into something else."""

    def __init__(self, session, reference=None, atlas=None, words=None, home=None):
        runner.Scrubber.__init__(self, session, words)
        for path, name in ((reference, "<reference>"), (atlas, "<atlas>")):
            if path:
                for form in {os.path.abspath(path), os.path.realpath(path)}:
                    self.places.append((form, name))
        self.places.sort(key=lambda place: len(place[0]), reverse=True)
        home = os.path.realpath(os.path.expanduser("~")) if home is None else home
        home = home.rstrip("/")
        self.home = re.compile(r"(?<![\w.:/*-])" + re.escape(home) + r"(?:/[^\s\"'\\<>|,;)\]]*)?") if home else None
        self.patterns = [re.compile(("(?<![A-Za-z])" + re.escape(word) + "(?![A-Za-z])") if word.isalpha()
                                    else re.escape(word), re.IGNORECASE) for word in self.words]

    def clean(self, text):
        # The named directories first, so that a session under the home
        # directory keeps its placeholder.
        for path, name in self.places:
            self.replaced += text.count(path)
            text = text.replace(path, name)
        if self.home:
            def shorten(match):
                self.replaced += 1
                return "<path>/" + os.path.basename(match.group(0).rstrip("/"))
            text = self.home.sub(shorten, text)
        # The trees of a machine and e-mail addresses as the benchmark program
        # cleans them; the private words by the rule of this class.
        words, self.words = self.words, []
        try:
            text = runner.Scrubber.clean(self, text)
        finally:
            self.words = words
        for pattern in self.patterns:
            text, n = pattern.subn("<private>", text)
            self.replaced += n
        return text

    def found_in(self, text):
        kinds = []
        if any(pattern.search(text) for pattern in self.patterns):
            kinds.append("a private word")
        if runner.MACHINE_PATH.search(text):
            kinds.append("a path of this machine")
        if runner.EMAIL.search(text):
            kinds.append("an e-mail address")
        return kinds


# The tools -----------------------------------------------------------------------

class SessionTools:
    """Runs the tool calls of a conversation in the session directory."""

    def __init__(self, session, reference=None, atlas=None, long_tasks="wait", timeout=1800, program=None):
        self.session = session
        self.options = ["--long-tasks", long_tasks]
        if reference:
            self.options += ["--reference", reference]
        if atlas:
            self.options += ["--atlas", atlas]
        self.timeout = timeout
        self.program = list(program) if program else [os.path.join(REPO, "bin", "flare-tools")]
        self.environment = runner.tool_environment()
        self.failures = []

    def call(self, name, arguments):
        """Returns the JSON text of the return, and False: nothing here is a
        recording (the benchmark program has recorded returns; the pair is
        what its conversations expect)."""
        with tempfile.TemporaryDirectory(prefix="flare-chat-") as scratch:
            handed = os.path.join(scratch, "arguments.json")
            with open(handed, "w", encoding="utf-8") as handle:
                json.dump(arguments, handle)
            command = self.program + ["call", name, "--session", self.session, "--args-file", handed] + self.options
            try:
                done = subprocess.run(command, capture_output=True, encoding="utf-8", errors="replace",
                                      env=self.environment, timeout=self.timeout)
                json.loads(done.stdout)
                return runner.compact_json(done.stdout), False
            except subprocess.TimeoutExpired:
                problem = "no return within %d seconds" % self.timeout
            except OSError:
                problem = "the program of the tools could not be started"
            except ValueError:
                problem = "exit status %d, no JSON printed" % done.returncode
        self.failures.append(name + ": " + problem)
        return runner.harness_return(name, "The tool could not be called (" + problem + "). This is a fault of "
                                           "the program around the tools, not of the run. Tell the user so."), False


# One conversation ------------------------------------------------------------------

def brief(arguments, width=110):
    """The arguments of a tool call on one line of the screen."""
    text = json.dumps(arguments, ensure_ascii=False, separators=(", ", ": "))
    text = " ".join(text.split())
    return text if len(text) <= width else text[:width - 1] + "…"


def outcome(value):
    if value.get("ok", False):
        return "ok"
    code = (value.get("error") or {}).get("code")
    return "not ok" + (" (" + str(code) + ")" if code else "")


class Conversation:
    """The turns of one conversation, exchanged the way the benchmark program
    exchanges them: the tools and the instructions with every request, the
    returns of all tool calls of one reply in one message, the model's own
    blocks back unchanged."""

    def __init__(self, model, system, tools, executor, scrubber, budget=None, max_requests=20, show=print):
        self.model, self.system, self.tools = model, system, tools
        self.executor, self.scrubber = executor, scrubber
        self.budget, self.max_requests, self.show = budget, max_requests, show
        self.messages, self.turns = [], []
        self.usage = dict.fromkeys(runner.USAGE_FIELDS, 0)
        self.requests = 0
        self.status, self.note = "complete", None

    def cost(self):
        return runner.cost_usd(self.usage, self.model.prices) if self.model.prices else 0.0

    def over(self, status, note):
        self.status, self.note = status, note
        return "over"

    def say(self, said):
        """A turn of the user and what the model does with it. Returns
        "answered"; "again" when a request failed for a reason that can pass
        (nothing is lost, again() repeats the request); "not sent" when the
        turn could not be cleaned and was left out; "over" when this
        conversation cannot go on (status and note say why)."""
        before = self.scrubber.replaced
        try:
            text = self.scrubber.outgoing(said, "what was typed")
        except runner.PrivateData as found:
            self.show("  not sent: " + str(found) + ". Say it without that.")
            return "not sent"
        if self.scrubber.replaced > before:
            self.show("  (%d name(s) of this machine were replaced by placeholders before sending)"
                      % (self.scrubber.replaced - before))
        self.messages.append({"role": "user", "content": text})
        self.turns.append({"role": "user", "text": text})
        return self.again()

    def again(self):
        asked = 0
        while True:
            if self.budget is not None and self.model.prices and self.cost() >= self.budget:
                return self.over("budget", "the budget of $%.2f is used up" % self.budget)
            if asked >= self.max_requests:
                return self.over("request_limit", "stopped after %d requests in one turn" % asked)
            try:
                reply = self.model.reply(self.system, self.tools, self.messages)
            except runner.ModelError as error:
                note = error.kind + ": " + self.scrubber.clean(str(error))[:400]
                if error.fatal:
                    return self.over("api_error_fatal", note)
                self.show("  the model could not be asked (" + note + ")")
                return "again"
            asked += 1
            self.requests += 1
            for field in runner.USAGE_FIELDS:
                self.usage[field] += reply["usage"][field]
            self.messages.append({"role": "assistant", "content": reply["content"]})
            turn = {"role": "assistant", "text": reply["text"], "calls": [],
                    "stop_reason": reply["stop_reason"], "usage": reply["usage"],
                    "request_id": reply["request_id"], "thinking_blocks": reply["thinking_blocks"]}
            self.turns.append(turn)
            if reply["text"].strip():
                self.show("\nassistant> " + reply["text"].strip() + "\n")
            if reply["stop_reason"] == "tool_use":
                results = []
                for use in reply["tool_uses"]:
                    self.show("  [tool] %s %s" % (use["name"], brief(use["input"])))
                    began = time.time()
                    returned, _ = self.executor.call(use["name"], use["input"])
                    try:
                        returned = self.scrubber.outgoing(returned, "the return of " + use["name"])
                    except runner.PrivateData as found:
                        return self.over("not_sent", str(found))
                    value = json.loads(returned)
                    turn["calls"].append({"tool": use["name"], "arguments": use["input"], "return": value})
                    result = {"type": "tool_result", "tool_use_id": use["id"], "content": returned}
                    if not value.get("ok", False):
                        result["is_error"] = True
                    results.append(result)
                    self.show("         %s, %.0f s" % (outcome(value), time.time() - began))
                # every return of one assistant turn goes back in one message
                self.messages.append({"role": "user", "content": results})
                continue
            if reply["stop_reason"] == "end_turn":
                return "answered"
            if reply["stop_reason"] == "refusal":
                return self.over("refused", "the model declined to go on: " + json.dumps(reply["refusal"]))
            if reply["stop_reason"] == "max_tokens":
                return self.over("cut_off", "the reply reached the limit of output tokens")
            return self.over("stopped", "stop reason " + str(reply["stop_reason"]))


# What the recorded rounds were asked with ----------------------------------------------

def identity(system, tools, model, long_tasks):
    with open(os.path.join(REPO, "VERSION"), encoding="utf-8") as handle:
        pipeline = handle.read().strip()
    return {"pipeline": pipeline, "model": model.label, "model_id": model.model_id, "effort": model.effort,
            "instructions_sha256": runner.sha256_text(system),
            "tools_sha256": runner.sha256_text(json.dumps(tools, sort_keys=True)),
            "long_tasks": long_tasks}


def compared_with_rounds(now, tested):
    """Sentences on whether this conversation is asked with what the recorded
    rounds of the benchmark were asked with; the first one says yes or no."""
    changed = [name for name, key in (("instructions", "instructions_sha256"), ("tools", "tools_sha256"),
                                      ("version of the pipeline", "pipeline")) if now[key] != tested.get(key)]
    rounds = (tested.get("models") or {}).get(now["model"])
    lines = []
    if changed:
        lines.append("Not what the benchmark measured: the " + " and the ".join(changed) + " differ from the ones "
                     "of the recorded rounds. Their results do not cover this conversation.")
    elif rounds is None:
        lines.append("Not what the benchmark measured: instructions and tools are the ones of the recorded "
                     "rounds, but no round was asked with the model `" + str(now["model"]) + "`.")
    elif rounds.get("effort") != now["effort"]:
        lines.append("Not what the benchmark measured: the recorded rounds asked this model at effort `"
                     + str(rounds.get("effort")) + "`, this conversation asks at `" + str(now["effort"]) + "`.")
    else:
        lines.append("Instructions, tools and model are the ones of the recorded benchmark rounds "
                     "(%d cases, each asked %d times)." % (rounds.get("cases", 0), rounds.get("repeats", 0)))
    if now["long_tasks"] != tested.get("long_tasks"):
        lines.append("The rounds let every step run to its end (--long-tasks " + str(tested.get("long_tasks"))
                     + "); `" + now["long_tasks"] + "` was not part of them.")
    return lines


# What an MCP client needs ---------------------------------------------------------------

def mcp_config(session, reference=None, atlas=None, long_tasks="wait", environment=None):
    """The entry with which an MCP client starts the tools of this session:
    the server, its arguments and the settings of the pipeline (a client does
    not read the environment file of the pipeline). Nothing that looks like a
    secret is among them."""
    arguments = ["serve", "--session", os.path.abspath(session), "--long-tasks", long_tasks]
    if reference:
        arguments += ["--reference", os.path.abspath(reference)]
    if atlas:
        arguments += ["--atlas", os.path.abspath(atlas)]
    environment = os.environ if environment is None else environment
    settings = {name: value for name, value in sorted(environment.items())
                if name.startswith(("FLARE_RUN_", "FLARE_TOOLS_")) and not runner.SECRET_NAME.search(name)}
    return {"mcpServers": {"flare": {"command": os.path.join(REPO, "bin", "flare-tools"),
                                     "args": arguments, "env": settings}}}


# The conversation at the terminal -----------------------------------------------------

BLOCK = '"""'

HELP = """  /cost   what this conversation has cost so far
  /quit   end the conversation; the session keeps its files and runs
  To send several lines as one turn, put a line that holds only %s before and after them.""" % BLOCK


def read_turn(read_line=input, prompt="you> "):
    """One turn of the user: a line, or the lines between two lines that hold
    only three double quotes. None at the end of the input."""
    try:
        first = read_line(prompt)
    except EOFError:
        return None
    if first.strip() != BLOCK:
        return first
    lines = []
    while True:
        try:
            line = read_line("...  ")
        except EOFError:
            break
        if line.strip() == BLOCK:
            break
        lines.append(line)
    return "\n".join(lines)


def record_path(session, stamp):
    folder = os.path.join(session, "conversations")
    os.makedirs(folder, exist_ok=True)
    path, n = os.path.join(folder, "chat-" + stamp + ".json"), 1
    while os.path.exists(path):
        n += 1
        path = os.path.join(folder, "chat-%s-%d.json" % (stamp, n))
    return path


def write_record(path, settings, conversation, executor):
    runner.write_json(dict(
        settings, status=conversation.status, note=conversation.note, turns=conversation.turns,
        usage=dict(conversation.usage, requests=conversation.requests), cost_usd=round(conversation.cost(), 6),
        harness={"replaced_before_sending": conversation.scrubber.replaced,
                 "tool_failures": executor.failures}), path)


def chat(args, read_line=input, show=print):
    session = os.path.abspath(args.session)
    os.makedirs(os.path.join(session, "files"), exist_ok=True)
    reference = args.reference or os.environ.get("FLARE_RUN_REFERENCE") or None
    atlas = args.atlas or os.environ.get("FLARE_TOOLS_ATLAS") or None
    with open(INSTRUCTIONS, encoding="utf-8") as handle:
        system = handle.read()
    tools = from_runner(runner.tool_definitions)
    table = runner.load_models()
    name = args.model or table["default"]
    if name == "scripted":
        model = runner.ScriptedModel()
        model.start({"user": [""], "replay": {}, "standard": {}}, session)
    elif name in table["models"]:
        model = from_runner(runner.ProviderModel, name, table["models"][name], table["max_output_tokens"], args.effort)
    else:
        stop("--model takes scripted or one of: " + ", ".join(table["models"]))

    executor = SessionTools(session, os.path.abspath(reference) if reference else None,
                            os.path.abspath(atlas) if atlas else None, args.long_tasks, args.tool_timeout)
    scrubber = MachineScrubber(session, reference, atlas)
    conversation = Conversation(model, system, tools, executor, scrubber, args.budget, args.max_requests, show)
    stamp = datetime.datetime.now().strftime("%Y%m%d-%H%M%S")
    settings = dict(identity(system, tools, model, args.long_tasks), program="flare-chat", started=stamp,
                    budget_usd=args.budget)
    record = None if args.no_record else record_path(session, stamp)

    show("FLARE pipeline %s, model %s%s" % (settings["pipeline"], model.model_id,
                                            ", effort " + model.effort if model.effort else ""))
    show("session " + session + "; your files go into its directory files/")
    if model.prices:
        with open(os.path.join(HERE, "tested.json"), encoding="utf-8") as handle:
            for line in compared_with_rounds(settings, json.load(handle)):
                show(line)
        show("What you type and what the tools return goes to the model provider, also the first rows of a file "
             "the assistant looks at. This conversation stops asking at $%.2f (--budget)." % args.budget)
    else:
        show("No model is asked: a stand-in looks at the session with the tools and says so. Nothing is sent.")
    show("/help lists the commands.\n")

    result, state = 0, "answered"
    try:
        while True:
            said = read_turn(read_line)
            if said is None or said.strip() in ("/quit", "/exit"):
                break
            if said.strip() == "/help":
                show(HELP)
                continue
            if said.strip() == "/cost":
                show("  %d requests, about $%.4f by the prices of %s" % (
                    conversation.requests, conversation.cost(), table["prices_read_on"]))
                continue
            if not said.strip():
                if state != "again":
                    continue
                state = conversation.again()
            else:
                state = conversation.say(said)
            if record:
                write_record(record, settings, conversation, executor)
            if state == "again":
                show("  Nothing is lost. Press Enter to ask again, or type /quit.")
            if state == "over":
                show("  This conversation ends here: " + str(conversation.note) + ".")
                if conversation.status == "budget":
                    show("  Start again with a larger --budget to go on.")
                show("  What the tools did is kept in the session; a new conversation finds it there.")
                result = 1 if conversation.status == "api_error_fatal" else 0
                break
    except KeyboardInterrupt:
        conversation.status, conversation.note = "interrupted", "stopped from the keyboard"
        show("\n  stopped.")
        result = 130
    if record and conversation.turns:
        write_record(record, settings, conversation, executor)
        show("  record: conversations/" + os.path.basename(record) + " in the session")
    if model.prices:
        show("  %d requests, about $%.4f by the prices of %s" % (
            conversation.requests, conversation.cost(), table["prices_read_on"]))
    return result


# Checks of this program -----------------------------------------------------------------

def self_test():
    checks = []

    def check(what, passed):
        checks.append(what)
        if not passed:
            stop("self-test failed: " + what)

    def reply(text="", uses=(), stop_reason="end_turn", tokens=1000, refusal=None):
        content = ([{"type": "text", "text": text}] if text else []) + [{"type": "tool_use", **use} for use in uses]
        usage = dict.fromkeys(runner.USAGE_FIELDS, 0)
        usage["input_tokens"] = tokens
        return {"content": content, "text": text, "tool_uses": list(uses), "stop_reason": stop_reason,
                "usage": usage, "request_id": None, "refusal": refusal, "thinking_blocks": 0}

    class Model:
        label, model_id, effort = "stand-in", "stand-in-model", "medium"
        prices = {"usd_per_million": {"input": 1.0, "output": 1.0, "cache_read": 1.0}, "cache_write_factor": 1.0}

        def __init__(self, script):
            self.script, self.seen = list(script), []

        def reply(self, system, tools, messages):
            self.seen.append(json.loads(json.dumps(messages)))
            step = self.script.pop(0)
            if isinstance(step, Exception):
                raise step
            return step

    class Executor:
        failures = []

        def __init__(self, returns):
            self.returns, self.called = list(returns), []

        def call(self, name, arguments):
            self.called.append((name, arguments))
            return self.returns.pop(0), False

    session = "/data/of/a/lab/session"
    words = ["someone", "node1234"]

    def scrubber():
        return MachineScrubber(session, reference="/data/of/a/lab/reference", atlas=None, words=words,
                               home="/data/homes/someone")

    cleaned = scrubber().clean("/data/of/a/lab/session/files/a.tsv and /data/of/a/lab/reference/EUR/variants.tsv")
    check("the session and the reference get placeholders of their own",
          cleaned == "<session>/files/a.tsv and <reference>/EUR/variants.tsv")
    check("a path under the home directory is shortened, wherever the home directory is",
          scrubber().clean("see /data/homes/someone/projects/lipids/x.tsv.") == "see <path>/x.tsv.")
    check("what the benchmark program cleans is still cleaned",
          scrubber().clean("a.b@example.org on node1234, /users/x/y.tsv, SOMEONE_data")
          == "<email> on <private>, <path>/y.tsv, <private>_data")
    named = MachineScrubber(session, words=["chang", "sam2"], home="/data/homes/chang")
    check("a login name is replaced as a word, in a path and in an identifier, not inside a longer word",
          named.clean("Chang asked what changed in chang_lab, /srv/chang/x and exsam2ple")
          == "<private> asked what changed in <private>_lab, /srv/<private>/x and ex<private>ple")
    check("a text with a longer word around a login name can be sent",
          named.outgoing("the sample size changed", "x") == "the sample size changed")
    try:
        named.check("a file of chang", "x")
        check("a login name that stands by itself is still refused where nothing is cleaned", False)
    except runner.PrivateData as found:
        check("a login name that stands by itself is still refused where nothing is cleaned", "chang" not in str(found))

    # one turn: a reply with a tool call, the return, the answer
    use = {"id": "u1", "name": "inspect_file", "input": {"file": "files/a.tsv"}}
    model = Model([reply("I will look at the file.", [use], "tool_use"), reply("It has 9 columns (inspect_file).")])
    executor = Executor(['{"tool":"inspect_file","ok":true,"path":"/data/of/a/lab/session/files/a.tsv"}'])
    said = []
    talk = Conversation(model, "instructions", [{"name": "inspect_file"}], executor, scrubber(), budget=1.0,
                        show=said.append)
    state = talk.say("Look at /data/homes/someone/a.tsv, I am someone@example.org")
    check("a turn ends when the model hands the word back", state == "answered" and talk.status == "complete")
    check("what the user typed is cleaned before it is sent, and the user is told",
          model.seen[0][0] == {"role": "user", "content": "Look at <path>/a.tsv, I am <email>"}
          and any("replaced by placeholders" in line for line in said))
    returned = model.seen[1][2]["content"][0]
    check("a tool return goes back cleaned, as one message after the reply that asked for it",
          model.seen[1][1]["role"] == "assistant" and returned["type"] == "tool_result"
          and returned["tool_use_id"] == "u1" and "<session>/files/a.tsv" in returned["content"]
          and "/data/of" not in returned["content"] and "is_error" not in returned)
    check("the tool was called with the arguments of the model", executor.called == [("inspect_file", {"file": "files/a.tsv"})])
    check("the screen shows the call, its outcome and both texts of the model",
          any("[tool] inspect_file" in line for line in said) and any(line.strip().startswith("ok") for line in said)
          and sum("assistant>" in line for line in said) == 2)
    check("the turns are kept the way the benchmark program writes them",
          [turn["role"] for turn in talk.turns] == ["user", "assistant", "assistant"]
          and talk.turns[1]["calls"][0]["return"]["path"] == "<session>/files/a.tsv"
          and talk.turns[1]["stop_reason"] == "tool_use")
    check("tokens are summed and priced", talk.usage["input_tokens"] == 2000 and abs(talk.cost() - 0.002) < 1e-12
          and talk.requests == 2)

    # a return that is not ok
    model = Model([reply("", [use], "tool_use"), reply("The file is not there.")])
    executor = Executor(['{"tool":"inspect_file","ok":false,"error":{"code":"file_unknown","text":"no such file"}}'])
    said = []
    talk = Conversation(model, "i", [], executor, scrubber(), show=said.append)
    talk.say("look")
    check("a return that is not ok is marked as one, and the screen names its code",
          model.seen[1][2]["content"][0].get("is_error") is True and any("not ok (file_unknown)" in line for line in said))

    # the budget
    model = Model([reply("one", tokens=600000), reply("two")])
    talk = Conversation(model, "i", [], Executor([]), scrubber(), budget=0.5, show=lambda line: None)
    first = talk.say("a question")
    second = talk.say("another")
    check("no request is made once the budget is used up",
          first == "answered" and second == "over" and talk.status == "budget" and len(model.seen) == 1)

    # a reply that keeps calling tools
    model = Model([reply("", [use], "tool_use")] * 3)
    talk = Conversation(model, "i", [], Executor(['{"ok":true}'] * 3), scrubber(), max_requests=3,
                        show=lambda line: None)
    check("a turn stops after the allowed number of requests",
          talk.say("go") == "over" and talk.status == "request_limit" and len(model.seen) == 3)

    # a request that fails for a reason that can pass, then is repeated
    model = Model([runner.ModelError("Busy (529)", "try later"), reply("here it is")])
    talk = Conversation(model, "i", [], Executor([]), scrubber(), show=lambda line: None)
    first = talk.say("a question")
    second = talk.again()
    check("a failed request can be repeated without saying the turn twice",
          first == "again" and second == "answered" and model.seen[1] == [{"role": "user", "content": "a question"}]
          and talk.status == "complete")
    model = Model([runner.ModelError("AuthenticationError", "invalid key of someone", fatal=True)])
    talk = Conversation(model, "i", [], Executor([]), scrubber(), show=lambda line: None)
    check("a refused key ends the conversation, and the note is cleaned",
          talk.say("a question") == "over" and talk.status == "api_error_fatal" and "someone" not in talk.note)
    model = Model([reply("", stop_reason="refusal", refusal={"category": None, "explanation": None})])
    talk = Conversation(model, "i", [], Executor([]), scrubber(), show=lambda line: None)
    check("a declined request ends the conversation", talk.say("a question") == "over" and talk.status == "refused")

    # the tools as a program
    with tempfile.TemporaryDirectory(prefix="flare-chat-test-") as scratch:
        def program(name, body):
            path = os.path.join(scratch, name)
            with open(path, "w", encoding="utf-8") as handle:
                handle.write("#!/bin/sh\n" + body + "\n")
            return ["/bin/sh", path]
        echo = program("echo.sh", "printf '{\"tool\": \"%s\", \"ok\": true,\\n \"called\": \"%s\", \"token\": \"%s\"}\\n' "
                                  "\"$2\" \"$*\" \"${FLARE_TEST_TOKEN-absent}\"")
        os.environ["FLARE_TEST_TOKEN"] = "not for a tool"
        tools = SessionTools("/s", reference="/r", atlas="/a", long_tasks="script", timeout=20, program=echo)
        del os.environ["FLARE_TEST_TOKEN"]
        text, recorded = tools.call("fit", {"run": "lipids"})
        value = json.loads(text)
        check("a tool is called in the session, with the directories and the way of long steps",
              value["tool"] == "fit" and recorded is False
              and "--session /s " in value["called"] and value["called"].endswith(
                  "--long-tasks script --reference /r --atlas /a") and "--args-file " in value["called"])
        check("the return is handed on without white space between its tokens", "\n" not in text and '{"tool":"fit"' in text)
        check("what looks like a secret is not in the environment of a tool", value["token"] == "absent")
        tools = SessionTools("/s", timeout=20, program=program("broken.sh", "echo not JSON; exit 3"))
        value = json.loads(tools.call("fit", {})[0])
        check("a tool that prints no JSON is reported to the model as a fault of the program",
              value["ok"] is False and value["error"]["code"] == "harness_error"
              and tools.failures == ["fit: exit status 3, no JSON printed"])
        tools = SessionTools("/s", timeout=1, program=program("slow.sh", "sleep 20"))
        value = json.loads(tools.call("fit", {})[0])
        check("a tool that does not return in time is reported too",
              value["ok"] is False and tools.failures == ["fit: no return within 1 seconds"])

        # the record of a conversation
        model = Model([reply("an answer")])
        talk = Conversation(model, "i", [], Executor([]), scrubber(), show=lambda line: None)
        talk.say("a question")
        first = record_path(scratch, "20260101-000000")
        write_record(first, {"program": "flare-chat", "model": "stand-in"}, talk, Executor([]))
        with open(first, encoding="utf-8") as handle:
            written = json.load(handle)
        check("the record of a conversation holds its turns, its tokens and its cost",
              os.path.dirname(first) == os.path.join(scratch, "conversations") and written["status"] == "complete"
              and [turn["text"] for turn in written["turns"]] == ["a question", "an answer"]
              and written["usage"]["requests"] == 1 and written["cost_usd"] == 0.001)
        check("a second conversation of the same second gets a file of its own",
              record_path(scratch, "20260101-000000") != first)

    # what the user types
    lines = iter(["one line", BLOCK, "run:", "  name: lipids", BLOCK])

    def typed(prompt):
        try:
            return next(lines)
        except StopIteration:
            raise EOFError
    check("a line is a turn", read_turn(typed) == "one line")
    check("the lines between two lines of three double quotes are one turn", read_turn(typed) == "run:\n  name: lipids")
    check("the end of the input ends the conversation", read_turn(typed) is None)

    # what an MCP client needs
    entry = mcp_config("relative/session", reference="/r", long_tasks="background",
                       environment={"FLARE_RUN_RSCRIPT": "/x/Rscript", "FLARE_RUN_SECRET_TOKEN": "t", "HOME": "/h"})
    server = entry["mcpServers"]["flare"]
    check("the entry for an MCP client names the server, the session and the settings of the pipeline",
          server["command"] == os.path.join(REPO, "bin", "flare-tools")
          and server["args"] == ["serve", "--session", os.path.abspath("relative/session"), "--long-tasks",
                                 "background", "--reference", "/r"]
          and server["env"] == {"FLARE_RUN_RSCRIPT": "/x/Rscript"})

    # what the recorded rounds were asked with
    with open(os.path.join(HERE, "tested.json"), encoding="utf-8") as handle:
        tested = json.load(handle)
    label = sorted(tested["models"])[0]
    same = {"pipeline": tested["pipeline"], "model": label, "effort": tested["models"][label]["effort"],
            "instructions_sha256": tested["instructions_sha256"], "tools_sha256": tested["tools_sha256"],
            "long_tasks": tested["long_tasks"]}
    check("a conversation asked with what the rounds were asked with is said to be covered by them",
          len(compared_with_rounds(same, tested)) == 1 and compared_with_rounds(same, tested)[0].startswith("Instructions, tools"))
    check("other instructions are said not to be covered",
          compared_with_rounds(dict(same, instructions_sha256="x"), tested)[0].startswith("Not what the benchmark measured: the instructions differ"))
    check("a model no round was asked with is named",
          "no round was asked with the model `other`" in compared_with_rounds(dict(same, model="other"), tested)[0])
    check("another effort is named", "at effort" in compared_with_rounds(dict(same, effort="high"), tested)[0])
    check("another way of long steps is named", len(compared_with_rounds(dict(same, long_tasks="script"), tested)) == 2)

    # the conversation at the terminal, with a stand-in where the model library would be asked
    class Provider(Model):
        def __init__(self, label, entry, max_tokens, effort=None):
            Model.__init__(self, [reply("An answer.")])
            self.label, self.model_id, self.prices = label, entry["id"], entry
            self.effort = effort or entry.get("effort")

    kept = runner.ProviderModel, runner.tool_definitions
    runner.ProviderModel, runner.tool_definitions = Provider, lambda: [{"name": "list_fits"}]
    try:
        with tempfile.TemporaryDirectory(prefix="flare-chat-test-") as scratch:
            args = argparse.Namespace(session=os.path.join(scratch, "lipids"), model=None, budget=0.25, effort=None,
                                      reference=None, atlas=None, long_tasks="script", tool_timeout=5,
                                      max_requests=3, no_record=False)
            lines = iter(["/help", "", "a question", "/cost"])
            shown = []
            result = chat(args, read_line=typed, show=shown.append)
            shown = "\n".join(shown)
            records = os.listdir(os.path.join(scratch, "lipids", "conversations"))
            with open(os.path.join(scratch, "lipids", "conversations", records[0]), encoding="utf-8") as handle:
                written = json.load(handle)
    finally:
        runner.ProviderModel, runner.tool_definitions = kept
    default = runner.load_models()["default"]
    check("a conversation starts by saying what differs from the recorded rounds, what is sent and where it stops",
          result == 0 and re.search(r"Not what the benchmark measured: the (.+ and the )?tools( and the .+)? differ", shown)
          and "`script` was not part of them" in shown and "goes to the model provider" in shown
          and "stops asking at $0.25" in shown)
    check("the commands answer without a request to the model, and the end names the record and the cost",
          "/quit   end the conversation" in shown and "assistant> An answer." in shown
          and shown.count("1 requests, about $") == 2 and "record: conversations/" + records[0] in shown)
    check("the record names the model of the table, the way of long steps and the budget",
          len(records) == 1 and written["model"] == default and written["long_tasks"] == "script"
          and written["budget_usd"] == 0.25 and written["program"] == "flare-chat"
          and [turn["text"] for turn in written["turns"]] == ["a question", "An answer."])
    print("SELF_TEST_OK %d checks" % len(checks))
    return 0


def main():
    parser = argparse.ArgumentParser(prog="flare-chat", description=__doc__.split("\n\n")[0])
    parser.add_argument("--session", help="the session directory; files handed in go into its files/")
    parser.add_argument("--model", help="a name of tests/agent/models.json (default: its default), or scripted")
    parser.add_argument("--budget", type=float, default=1.0, help="US dollars at which the conversation stops asking (default 1)")
    parser.add_argument("--effort", help="overrides the effort of models.json")
    parser.add_argument("--reference", help="reference data packages (or FLARE_RUN_REFERENCE)")
    parser.add_argument("--atlas", help="published report bundles (or FLARE_TOOLS_ATLAS)")
    parser.add_argument("--long-tasks", default="wait", choices=("wait", "background", "script"),
                        help="what the three long steps do: run to their end (default), run in the background, "
                             "or only write the script for you to start")
    parser.add_argument("--tool-timeout", type=int, default=1800, help="seconds one tool call may take (default 1800)")
    parser.add_argument("--max-requests", type=int, default=20, help="requests one turn of yours may take (default 20)")
    parser.add_argument("--no-record", action="store_true", help="do not write the conversation into the session")
    parser.add_argument("--mcp-config", action="store_true", help="print what an MCP client needs and stop")
    parser.add_argument("--self-test", action="store_true", help="check this program and stop")
    args = parser.parse_args()
    if args.self_test:
        return self_test()
    if not args.session:
        parser.error("--session is needed: the directory of this analysis")
    if args.mcp_config:
        reference = args.reference or os.environ.get("FLARE_RUN_REFERENCE") or None
        atlas = args.atlas or os.environ.get("FLARE_TOOLS_ATLAS") or None
        print(json.dumps(mcp_config(args.session, reference, atlas, args.long_tasks), indent=2))
        return 0
    try:
        import readline  # noqa: F401  line editing at the prompt, where the machine has it
    except ImportError:
        pass
    return chat(args)


if __name__ == "__main__":
    sys.exit(main())
