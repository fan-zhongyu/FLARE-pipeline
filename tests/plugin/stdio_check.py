#!/usr/bin/env python3
"""Speak the protocol to the FLARE tool server line by line and check what it answers.

    python3 stdio_check.py --home <pipeline> --out <result.json> --wire <wire.jsonl>
                           [--atlas <dir>] [--read-only] [--through-plugin] [--tools-list <file>]

No client program and no model is involved. The server is started behind serve_logged.py,
which keeps every line that passes between this program and the server in <wire.jsonl>.
With --through-plugin the server is started the way the plugin starts it (bash
agent/plugin/server/start.sh <project folder>, with FLARE_PIPELINE_HOME set); otherwise
as `bin/flare-tools serve`.

Checked, and written to <result.json> one by one:
  - the handshake: a method of a newer protocol version is refused as unknown, an initialize
    that asks for a version the server does not have is answered with one it has, and the
    capabilities are tools, prompts and resources;
  - the tools: all fourteen with the definitions of `flare-tools list` (or of --tools-list),
    or with --read-only the three that only read, a call of another one refused;
  - the prompts: `instructions` returns tests/agent/instructions.md byte for byte; a workflow
    returns the instructions, then the workflow file, byte for byte; with --read-only the
    note of a server that only reads stands between them and two workflows are not offered;
  - the resources: every one listed can be read and equals its file byte for byte; an address
    that is not listed is refused; a tool call returns the same over the protocol as
    `flare-tools call`.
The exit status is 0 when every check passed.
"""
import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile

READ_ONLY = ['list_fits', 'get_table', 'search_catalogue']
WORKFLOWS = {'explore_published_analysis': 'explore_published_analysis.md',
             'run_new_analysis': 'run_new_analysis.md',
             'project_new_trait': 'project_new_trait.md'}


def sha256(data):
    return hashlib.sha256(data).hexdigest()


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--home', required=True)
    parser.add_argument('--out', required=True)
    parser.add_argument('--wire', required=True)
    parser.add_argument('--atlas')
    parser.add_argument('--read-only', action='store_true')
    parser.add_argument('--through-plugin', action='store_true')
    parser.add_argument('--tools-list')
    args = parser.parse_args()
    home = os.path.abspath(args.home)
    here = os.path.dirname(os.path.abspath(__file__))
    tools_program = os.path.join(home, 'bin', 'flare-tools')

    def file_bytes(*parts):
        with open(os.path.join(home, *parts), 'rb') as handle:
            return handle.read()

    work = tempfile.mkdtemp(prefix='flare-stdio-check-')
    session = os.path.join(work, 'project', 'flare-session')
    env = dict(os.environ)
    if args.atlas:
        env['FLARE_TOOLS_ATLAS'] = os.path.abspath(args.atlas)
    if args.read_only:
        env['FLARE_TOOLS_READ_ONLY'] = '1'
    else:
        env.pop('FLARE_TOOLS_READ_ONLY', None)
    if args.through_plugin:
        env['FLARE_PIPELINE_HOME'] = home
        env.pop('FLARE_TOOLS_SESSION', None)
        os.makedirs(os.path.join(work, 'project'))
        command = ['bash', os.path.join(home, 'agent', 'plugin', 'server', 'start.sh'), os.path.join(work, 'project')]
    else:
        command = [tools_program, 'serve', '--session', session]
    server = subprocess.Popen([sys.executable, os.path.join(here, 'serve_logged.py'), args.wire] + command,
                              stdin=subprocess.PIPE, stdout=subprocess.PIPE, env=env)
    counter = [0]

    def ask(method, params=None):
        counter[0] += 1
        message = {'jsonrpc': '2.0', 'id': counter[0], 'method': method}
        if params is not None:
            message['params'] = params
        server.stdin.write((json.dumps(message) + '\n').encode())
        server.stdin.flush()
        line = server.stdout.readline()
        if not line:
            raise RuntimeError('the server ended before it answered ' + method)
        answer = json.loads(line)
        assert answer.get('id') == counter[0], 'reply to another request'
        return answer

    def notify(method):
        server.stdin.write((json.dumps({'jsonrpc': '2.0', 'method': method}) + '\n').encode())
        server.stdin.flush()

    checks = []

    def check(name, passed, detail=None):
        checks.append({'check': name, 'passed': bool(passed), 'detail': detail})

    # the handshake, as a client of a newer protocol version makes it
    probe = ask('server/discover', {})
    check('a method of a newer protocol version is refused as unknown',
          probe.get('error', {}).get('code') == -32601, probe.get('error'))
    started = ask('initialize', {'protocolVersion': '2025-11-25', 'capabilities': {},
                                 'clientInfo': {'name': 'stdio_check', 'version': '1'}})['result']
    check('initialize for a version the server does not have is answered with 2025-06-18',
          started['protocolVersion'] == '2025-06-18', started['protocolVersion'])
    check('the capabilities are tools, prompts and resources',
          sorted(started['capabilities']) == ['prompts', 'resources', 'tools'], sorted(started['capabilities']))
    with open(os.path.join(home, 'VERSION'), encoding='utf-8') as handle:
        version = handle.read().strip()
    check('the server names the version of the pipeline', started['serverInfo'] == {'name': 'flare-tools', 'version': version},
          started['serverInfo'])
    notify('notifications/initialized')

    # the tools
    if args.tools_list:
        with open(args.tools_list, encoding='utf-8') as handle:
            defined = json.load(handle)['tools']
        source = args.tools_list
    else:
        defined = json.loads(subprocess.run([tools_program, 'list'], stdout=subprocess.PIPE, check=True, env=env).stdout)['tools']
        source = 'flare-tools list'
    listed = ask('tools/list')['result']['tools']
    expected = [t for t in defined if t['name'] in READ_ONLY] if args.read_only else defined
    check('the tools listed are %s, with the definitions of %s' % (
              'the three that only read' if args.read_only else 'all %d' % len(defined), source),
          listed == expected and len(defined) == 14,
          {'listed': [t['name'] for t in listed],
           'sha256_of_definitions': sha256(json.dumps(listed, sort_keys=True).encode())})
    fits = ask('tools/call', {'name': 'list_fits', 'arguments': {}})['result']
    direct = json.loads(subprocess.run(
        [tools_program, 'call', 'list_fits', '--session', session if not args.through_plugin else os.path.join(work, 'project', 'flare-session')],
        stdout=subprocess.PIPE, check=True, env=env).stdout)
    check('list_fits returns the same over the protocol as flare-tools call',
          fits['structuredContent'] == direct and json.loads(fits['content'][0]['text']) == direct and fits['isError'] is False,
          {'fits': [f['fit'] for f in direct.get('fits', [])]})
    if args.through_plugin:
        check('the plugin put the session into flare-session of the project folder',
              os.path.isdir(os.path.join(work, 'project', 'flare-session', 'files')))
    if args.read_only:
        refused = ask('tools/call', {'name': 'fit', 'arguments': {'run': 'x'}})
        check('a call of a tool that is not served is refused', refused.get('error', {}).get('code') == -32602, refused.get('error'))
        refused = ask('tools/call', {'name': 'inspect_file', 'arguments': {'file': 'files/x'}})
        check('a call of inspect_file is refused too', refused.get('error', {}).get('code') == -32602, refused.get('error'))
    catalogue = ask('tools/call', {'name': 'search_catalogue', 'arguments': {}})['result']
    check('search_catalogue answers', catalogue['isError'] is False, {'keys': sorted(catalogue['structuredContent'])})

    # the prompts
    instructions = file_bytes('tests', 'agent', 'instructions.md')
    note = file_bytes('agent', 'workflows', 'read_only_server.md')
    prompts = ask('prompts/list')['result']['prompts']
    names = [p['name'] for p in prompts]
    expected_names = ['instructions', 'explore_published_analysis'] if args.read_only else ['instructions'] + list(WORKFLOWS)
    check('the prompts listed', names == expected_names and all(p.get('description') and p.get('title') for p in prompts), names)

    def texts(name):
        messages = ask('prompts/get', {'name': name})['result']['messages']
        assert all(m['role'] == 'user' and m['content']['type'] == 'text' for m in messages)
        return [m['content']['text'].encode('utf-8') for m in messages]

    lead = [instructions, note] if args.read_only else [instructions]
    check('the prompt instructions is the instruction file, byte for byte%s' % (
              ', followed by the note of a server that only reads' if args.read_only else ''),
          texts('instructions') == lead,
          {'sha256_of_instructions': sha256(instructions), 'bytes': len(instructions)})
    for name in expected_names[1:]:
        workflow = file_bytes('agent', 'workflows', WORKFLOWS[name])
        check('the prompt %s is the instructions and then its workflow file, byte for byte' % name,
              texts(name) == lead + [workflow], {'sha256_of_workflow': sha256(workflow), 'bytes': len(workflow)})
    for name in [n for n in WORKFLOWS if n not in expected_names] + ['no_such_prompt']:
        refused = ask('prompts/get', {'name': name})
        check('the prompt %s is refused' % name, refused.get('error', {}).get('code') == -32602, refused.get('error'))

    # the resources
    resources = ask('resources/list')['result']['resources']
    uris = [r['uri'] for r in resources]
    check('the catalogue is listed as a resource',
          'flare://catalogue/traits.tsv' in uris and 'flare://catalogue/sources.json' in uris, uris)
    if args.atlas:
        fit_names = sorted(n for n in os.listdir(args.atlas) if os.path.isfile(os.path.join(args.atlas, n, 'manifest.json')))
        wanted = ['flare://atlas/%s/%s' % (n, f) for n in fit_names for f in ('manifest.json', 'tables/factors.tsv')]
        check('every fit of the atlas has its manifest and its factor table listed',
              bool(fit_names) and all(u in uris for u in wanted), {'fits': fit_names})
    for resource in resources:
        uri = resource['uri']
        if uri.startswith('flare://catalogue/'):
            path = os.path.join(home, 'catalogue', uri[len('flare://catalogue/'):])
        else:
            path = os.path.join(args.atlas, uri[len('flare://atlas/'):])
        with open(path, 'rb') as handle:
            on_disk = handle.read()
        contents = ask('resources/read', {'uri': uri})['result']['contents']
        check('the resource %s equals its file, byte for byte' % uri,
              len(contents) == 1 and contents[0]['uri'] == uri and contents[0]['text'].encode('utf-8') == on_disk
              and resource['size'] == len(on_disk) and contents[0]['mimeType'] == resource['mimeType'],
              {'bytes': len(on_disk), 'sha256': sha256(on_disk), 'mimeType': resource['mimeType']})
    for uri in ('flare://atlas/../../etc/passwd', 'flare://catalogue/README.md', 'file:///etc/passwd'):
        refused = ask('resources/read', {'uri': uri})
        check('the address %s, which is not listed, is refused' % uri, refused.get('error', {}).get('code') == -32002,
              refused.get('error'))
    check('there are no resource templates', ask('resources/templates/list')['result'] == {'resourceTemplates': []})
    unknown = ask('sampling/createMessage', {})
    check('another method is refused as unknown', unknown.get('error', {}).get('code') == -32601, unknown.get('error'))

    server.stdin.close()
    code = server.wait(timeout=60)
    check('the server ended with status 0 when its input ended', code == 0, code)

    shutil.rmtree(work, ignore_errors=True)   # the session the server made for this check

    passed = sum(c['passed'] for c in checks)
    result = {'what': 'stdio_check.py', 'pipeline': version, 'read_only': args.read_only,
              'through_plugin': args.through_plugin, 'atlas': bool(args.atlas),
              'checks': len(checks), 'passed': passed, 'results': checks}
    with open(args.out, 'w', encoding='utf-8') as handle:
        json.dump(result, handle, indent=2)
        handle.write('\n')
    for c in checks:
        print('%s  %s' % ('ok  ' if c['passed'] else 'FAIL', c['check']))
    print('STDIO_CHECK %d checks, %d passed%s%s' % (len(checks), passed, ', read-only' if args.read_only else '',
                                                    ', through the plugin' if args.through_plugin else ''))
    sys.exit(0 if passed == len(checks) else 1)


if __name__ == '__main__':
    main()
