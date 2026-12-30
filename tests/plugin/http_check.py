#!/usr/bin/env python3
"""Check the HTTP entry of the tool server (agent/hosted/gateway.py) on this machine.

    python3 http_check.py --home <pipeline> --out <result.json> --log <gateway.log> [--atlas <dir>]

Starts the gateway on 127.0.0.1, on a port that is free, in front of
`flare-tools serve --read-only`, sends it requests the way a client does, and stops it again.
Nothing leaves this machine, and no client program and no model is involved.

Checked:
  - the pages: GET / and /health answer, GET /mcp is refused with 405, another path with 404;
  - the protocol over POST /mcp: the handshake, a notification (202, no body), the list of
    tools (the three that only read), a call of each of them, a call of a tool that is not
    served (refused), the prompts and a resource; every reply is what the server gives when it
    is spoken to directly on standard input and output;
  - what is refused: a body that is not JSON, a body that is too large, a request from a page
    of another site;
  - many requests at once are each answered with their own reply;
  - a server process that was killed is replaced, and the next request is answered.
The exit status is 0 when every check passed.
"""
import argparse
import json
import os
import shutil
import socket
import subprocess
import sys
import tempfile
import threading
import time
import urllib.error
import urllib.request


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--home', required=True)
    parser.add_argument('--out', required=True)
    parser.add_argument('--log', required=True)
    parser.add_argument('--atlas')
    args = parser.parse_args()
    home = os.path.abspath(args.home)
    tools_program = os.path.join(home, 'bin', 'flare-tools')
    work = tempfile.mkdtemp(prefix='flare-http-check-')
    server_command = [tools_program, 'serve', '--read-only', '--session', os.path.join(work, 'session')]
    if args.atlas:
        server_command += ['--atlas', os.path.abspath(args.atlas)]

    with socket.socket() as probe:
        probe.bind(('127.0.0.1', 0))
        port = probe.getsockname()[1]
    base = 'http://127.0.0.1:%d' % port
    log = open(args.log, 'w', encoding='utf-8')
    gateway = subprocess.Popen([sys.executable, os.path.join(home, 'agent', 'hosted', 'gateway.py'),
                                '--host', '127.0.0.1', '--port', str(port), '--workers', '2', '--timeout', '60', '--']
                               + server_command, stderr=log, stdout=log)

    def http(method, path, body=None, headers=None):
        request = urllib.request.Request(base + path, data=body, method=method, headers=headers or {})
        try:
            with urllib.request.urlopen(request, timeout=120) as answer:
                return answer.status, dict(answer.headers), answer.read()
        except urllib.error.HTTPError as problem:
            return problem.code, dict(problem.headers), problem.read()

    def post(message, headers=None):
        merged = {'Content-Type': 'application/json', 'Accept': 'application/json, text/event-stream'}
        merged.update(headers or {})
        status, got_headers, raw = http('POST', '/mcp', json.dumps(message).encode(), merged)
        return status, got_headers, (json.loads(raw) if raw else None)

    checks = []

    def check(name, passed, detail=None):
        checks.append({'check': name, 'passed': bool(passed), 'detail': detail})

    try:
        for _ in range(100):        # the gateway needs a moment to listen
            try:
                if http('GET', '/health')[0] == 200:
                    break
            except (urllib.error.URLError, ConnectionError):
                time.sleep(0.2)
        # the same requests to the server directly, to compare with
        direct_in = [
            {'jsonrpc': '2.0', 'id': 1, 'method': 'initialize', 'params': {'protocolVersion': '2025-06-18'}},
            {'jsonrpc': '2.0', 'id': 2, 'method': 'tools/list'},
            {'jsonrpc': '2.0', 'id': 3, 'method': 'tools/call', 'params': {'name': 'list_fits', 'arguments': {}}},
            {'jsonrpc': '2.0', 'id': 4, 'method': 'tools/call', 'params': {'name': 'search_catalogue', 'arguments': {'text': 'cholesterol', 'limit': 3}}},
            {'jsonrpc': '2.0', 'id': 5, 'method': 'tools/call', 'params': {'name': 'fit', 'arguments': {'run': 'x'}}},
            {'jsonrpc': '2.0', 'id': 6, 'method': 'prompts/list'},
            {'jsonrpc': '2.0', 'id': 7, 'method': 'prompts/get', 'params': {'name': 'explore_published_analysis'}},
            {'jsonrpc': '2.0', 'id': 8, 'method': 'resources/list'},
            {'jsonrpc': '2.0', 'id': 9, 'method': 'resources/read', 'params': {'uri': 'flare://catalogue/sources.json'}},
            {'jsonrpc': '2.0', 'id': 10, 'method': 'server/discover', 'params': {}},
        ]
        direct = subprocess.run(server_command, input=''.join(json.dumps(m) + '\n' for m in direct_in).encode(),
                                stdout=subprocess.PIPE, check=True)
        direct_out = [json.loads(line) for line in direct.stdout.decode().splitlines()]

        status, headers, raw = http('GET', '/')
        check('GET / says what this is', status == 200 and b'/mcp' in raw, raw.decode()[:80])
        status, headers, raw = http('GET', '/health')
        check('GET /health answers', status == 200 and json.loads(raw) == {'status': 'ok', 'workers': 2})
        status, headers, raw = http('GET', '/mcp', headers={'Accept': 'text/event-stream'})
        check('GET /mcp is refused with 405', status == 405 and 'POST' in headers.get('Allow', ''), status)
        check('DELETE /mcp is refused with 405', http('DELETE', '/mcp')[0] == 405)
        check('another path is not found', http('GET', '/files/x')[0] == 404 and http('POST', '/other', b'{}')[0] == 404)

        same = True
        for message, expected in zip(direct_in, direct_out):
            status, headers, got = post(message)
            if status != 200 or got != expected or not headers.get('Content-Type', '').startswith('application/json'):
                same = False
                check('reply to %s over HTTP equals the reply of the server itself' % message['method'], False,
                      {'status': status})
        check('ten requests over HTTP are each answered as the server itself answers them', same,
              [m['method'] for m in direct_in])
        opening = direct_out[0]['result'].get('instructions', '')
        check('the server opens by saying that it only reads and where the pipeline is',
              'This server only reads' in opening and opening.endswith('https://github.com/fan-zhongyu/FLARE-pipeline'),
              opening[-120:])
        listed = [t['name'] for t in direct_out[1]['result']['tools']]
        check('the tools listed over HTTP are the three that only read',
              sorted(listed) == ['get_table', 'list_fits', 'search_catalogue'], listed)
        check('a call of a tool that is not served is refused over HTTP',
              direct_out[4].get('error', {}).get('code') == -32602, direct_out[4].get('error'))
        fits = [f['fit'] for f in direct_out[2]['result']['structuredContent'].get('fits', [])]
        if fits:
            status, headers, got = post({'jsonrpc': '2.0', 'id': 20, 'method': 'tools/call', 'params': {
                'name': 'get_table', 'arguments': {'fit': fits[0], 'table': 'factors', 'limit': 3}}})
            check('get_table reads a table of a fit of the atlas over HTTP',
                  status == 200 and got['result']['isError'] is False and got['result']['structuredContent']['rows_returned'] == 3,
                  {'fit': fits[0]})
        status, headers, got = post({'jsonrpc': '2.0', 'method': 'notifications/initialized'})
        check('a notification is taken with 202 and no body', status == 202 and got is None, status)
        status, headers, got = post([{'jsonrpc': '2.0', 'id': 30, 'method': 'ping'},
                                     {'jsonrpc': '2.0', 'method': 'notifications/initialized'},
                                     {'jsonrpc': '2.0', 'id': 31, 'method': 'tools/list'}])
        check('several messages in one body are answered in order',
              status == 200 and [r['id'] for r in got] == [30, 31], status)
        status, headers, got = post({'jsonrpc': '2.0', 'id': 32, 'method': 'ping'},
                                    {'MCP-Protocol-Version': '2025-06-18', 'Mcp-Session-Id': 'none'})
        check('the headers a client adds after the handshake do no harm', status == 200 and got['result'] == {})

        status, headers, raw = http('POST', '/mcp', b'not json', {'Content-Type': 'application/json'})
        check('a body that is not JSON is refused with 400', status == 400 and json.loads(raw)['error']['code'] == -32700)
        status, headers, raw = http('POST', '/mcp', b'"text"', {'Content-Type': 'application/json'})
        check('a body that is no message is refused with 400', status == 400)
        try:
            status = http('POST', '/mcp', b' ' * ((1 << 20) + 1), {'Content-Type': 'application/json'})[0]
        except (urllib.error.URLError, ConnectionError):
            status = 413        # the gateway closed the connection before the body was sent in full
        check('a body that is too large is refused', status == 413, status)
        status, headers, got = post({'jsonrpc': '2.0', 'id': 40, 'method': 'ping'}, {'Origin': 'https://elsewhere.example'})
        check('a request from a page of another site is refused with 403', status == 403, status)
        status, headers, got = post({'jsonrpc': '2.0', 'id': 41, 'method': 'ping'}, {'Origin': 'http://localhost:6274'})
        check('a request from a page of this machine is served',
              status == 200 and headers.get('Access-Control-Allow-Origin') == 'http://localhost:6274', status)

        # many at once
        results = {}

        def one(number):
            results[number] = post({'jsonrpc': '2.0', 'id': 1000 + number, 'method': 'tools/call',
                                    'params': {'name': 'search_catalogue', 'arguments': {'limit': 1, 'offset': number}}})
        threads = [threading.Thread(target=one, args=(n,)) for n in range(16)]
        for thread in threads:
            thread.start()
        for thread in threads:
            thread.join()
        fine = all(results[n][0] == 200 and results[n][2]['id'] == 1000 + n and results[n][2]['result']['isError'] is False
                   for n in range(16))
        check('sixteen requests at once are each answered with their own reply', fine)

        # a server process that dies is replaced
        children = subprocess.run(['pgrep', '-P', str(gateway.pid)], stdout=subprocess.PIPE).stdout.decode().split()
        for child in children:
            subprocess.run(['pkill', '-KILL', '-P', child])     # the R process behind the launcher script
            subprocess.run(['kill', '-KILL', child])
        time.sleep(1)
        answers = [post({'jsonrpc': '2.0', 'id': 50 + n, 'method': 'tools/list'}) for n in range(4)]
        check('after its server processes were killed the gateway starts new ones and answers',
              sum(a[0] == 200 and len(a[2]['result']['tools']) == 3 for a in answers) >= 3 and answers[-1][0] == 200,
              [a[0] for a in answers])
    finally:
        gateway.terminate()
        try:
            code = gateway.wait(timeout=30)
        except subprocess.TimeoutExpired:
            gateway.kill()
            code = None
        log.close()
        shutil.rmtree(work, ignore_errors=True)
    left = subprocess.run(['pgrep', '-f', os.path.join(work, 'session')], stdout=subprocess.PIPE).stdout.decode().split()
    check('the gateway stopped when asked, and none of its server processes is left', code is not None and not left,
          {'exit': code, 'left': left})

    passed = sum(c['passed'] for c in checks)
    with open(args.out, 'w', encoding='utf-8') as handle:
        json.dump({'what': 'http_check.py', 'address': '127.0.0.1 only', 'atlas': bool(args.atlas),
                   'checks': len(checks), 'passed': passed, 'results': checks}, handle, indent=2)
        handle.write('\n')
    for c in checks:
        print('%s  %s' % ('ok  ' if c['passed'] else 'FAIL', c['check']))
    print('HTTP_CHECK %d checks, %d passed' % (len(checks), passed))
    sys.exit(0 if passed == len(checks) else 1)


if __name__ == '__main__':
    main()
