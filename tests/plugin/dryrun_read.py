#!/usr/bin/env python3
"""Read what one dry run of the client kept, and say what it shows.

    python3 dryrun_read.py <prefix of the files of the dry run> deferred|upfront

Used by run_checks.sh (step 8). The files: <prefix>_wire.jsonl (every line between the client
and the plugin's server), <prefix>_endpoint.jsonl and <prefix>_requests_full.jsonl (what the
client sent to the stand-in for a model), <prefix>_stream.jsonl (what the client printed).

`deferred` is the client as it is by default: it names the tools of a server to the model and
loads their definitions when one is needed, so the stand-in, which only knows how to ask for a
tool it was given, makes no call. `upfront` is the client told to give all definitions at once;
there the stand-in asks for list_fits and the return has to come back.
"""
import json
import os
import re
import sys


def main():
    pre, expected = sys.argv[1], sys.argv[2]

    def lines(suffix):
        path = pre + suffix
        if not os.path.exists(path):
            return []
        with open(path, encoding='utf-8') as handle:
            return [json.loads(line) for line in handle if line.strip()]

    wire = lines('_wire.jsonl')
    asked = [json.loads(w['text']).get('method') for w in wire if w['from'] == 'client']
    started = [w['text'] for w in wire if w['from'] == 'wrapper']
    endpoint = lines('_endpoint.jsonl')
    in_tools = sorted({t for r in endpoint for t in r.get('tools_offered') or [] if 'flare' in t})
    full = ''
    if os.path.exists(pre + '_requests_full.jsonl'):
        with open(pre + '_requests_full.jsonl', encoding='utf-8') as handle:
            full = handle.read()
    named = sorted(set(re.findall(r'mcp__plugin_flare_flare__[a-z_]+', full)))
    stream = lines('_stream.jsonl')
    first = next((m for m in stream if m.get('type') == 'system' and m.get('subtype') == 'init'), {})
    servers = [(s.get('name'), s.get('status')) for s in first.get('mcp_servers') or []]
    known = sorted(t for t in first.get('tools') or [] if 'flare' in t)
    called = [b for m in stream if m.get('type') == 'assistant'
              for b in m['message']['content'] if b.get('type') == 'tool_use']
    returned = [b for m in stream if m.get('type') == 'user' and isinstance(m['message'].get('content'), list)
                for b in m['message']['content'] if isinstance(b, dict) and b.get('type') == 'tool_result']
    checks = [
        ('the client started the server of the plugin and reports it as connected',
         any('serve' in s for s in started) and ('plugin:flare:flare', 'connected') in servers),
        ('the client asked the server for its tools, its prompts and its resources',
         all(m in asked for m in ('initialize', 'tools/list', 'prompts/list', 'resources/list'))),
        ('the client knows the 14 tools of the server', len(known) == 14),
        ('the client lists the skill of the plugin, and its description is in what the client sent',
         'flare:flare' in (first.get('skills') or [])
         and 'Run FLARE and read its results with the tools of the FLARE pipeline' in full),
        ('the instructions the server gives in its handshake are in what the client sent',
         'Every number you report must come from a return of these tools' in full),
        ('the requests for a model went to the stand-in on this machine', len(endpoint) >= 1),
    ]
    if expected == 'upfront':
        checks += [
            ('the 14 tools were given to the stand-in with their definitions', len(in_tools) == 14),
            ('the stand-in asked for list_fits, the client called it and passed the return on',
             len(called) >= 1 and len(returned) >= 1 and not any(b.get('is_error') for b in returned)),
        ]
    else:
        checks += [
            ('the 14 tools were named to the stand-in, to be loaded when needed (this client by default)',
             len(named) == 14 and not in_tools),
        ]
    print('what the client asked the server, in order:', asked)
    print('servers the client reports:', servers)
    print('tools of the server given with definitions: %d; named in the text of the request: %d' % (len(in_tools), len(named)))
    print('requests the stand-in answered: %d; tool calls: %d; returns passed on: %d' % (len(endpoint), len(called), len(returned)))
    for what, passed in checks:
        print('%s  %s' % ('ok  ' if passed else 'FAIL', what))
    print('DRYRUN_CHECK %d checks, %d passed' % (len(checks), sum(p for _, p in checks)))
    sys.exit(0 if all(p for _, p in checks) else 1)


if __name__ == '__main__':
    main()
