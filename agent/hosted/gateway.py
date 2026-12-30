#!/usr/bin/env python3
"""The FLARE tools over HTTP: an entry for clients that reach a tool server by its address.

    gateway.py [--host 127.0.0.1] [--port 8080] [--workers 2] [--timeout 60]
               [--allow-origin ORIGIN ...] -- <server command ...>

<server command> is the tool server on standard input and output, for example

    bin/flare-tools serve --read-only --session DIR --atlas DIR

The gateway starts it `--workers` times and hands every message that arrives by HTTP to one of
them: one line in, one line out. It adds nothing to a message and takes nothing away, so a
client gets over HTTP what it would get from the server directly, and which tools exist is
decided by the server command alone (with --read-only, the three that only read). The R code of
the pipeline is not touched and not loaded here. Only the Python standard library is used.

What is spoken is the Streamable HTTP transport of the Model Context Protocol, in its plainest
form:

    POST /mcp     one JSON-RPC message as the body. A request is answered with its reply as
                  application/json; a notification with 202 and no body.
    GET /mcp      405: the server never speaks first, so there is no stream to open.
    GET /         a few lines that say what this is; GET /health for a check by a machine.

No session is kept between requests and nothing is stored. A request that waits longer than
--timeout seconds for its reply gets an error, and the server process it waited for is replaced.

Origin: a browser names the page a request comes from. Without --allow-origin (or the variable
FLARE_GATEWAY_ORIGINS, a list with commas), a request that names an origin is taken only from a
page of this machine, which keeps a page somewhere else from reaching a gateway that runs on
someone's own computer. A program that is not a browser names no origin and is always served.
`*` allows every origin; that is right only where everything the server holds is public.

The log (standard error) has one line per request: the time, the method, the name of the tool,
prompt or resource asked for, the status and the milliseconds. It has no address of a client
and no argument of a call.
"""
import argparse
import json
import os
import queue
import signal
import subprocess
import sys
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import urlsplit

MAX_BODY = 1 << 20          # bytes of one request; a call of a tool is a few hundred
QUEUE_WAIT = 30             # seconds a request waits for a free server process
LOCAL_HOSTS = {'localhost', '127.0.0.1', '::1', '[::1]'}


def log(*parts):
    print(time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime()), *parts, file=sys.stderr, flush=True)


class Worker:
    """One server process, spoken to a line at a time."""

    def __init__(self, command):
        self.command = command
        self.start()

    def start(self):
        self.process = subprocess.Popen(self.command, stdin=subprocess.PIPE, stdout=subprocess.PIPE)
        self.replies = queue.Queue()
        threading.Thread(target=self._read, args=(self.process, self.replies), daemon=True).start()

    @staticmethod
    def _read(process, replies):
        for raw in iter(process.stdout.readline, b''):
            replies.put(raw)
        replies.put(None)       # the process ended

    def alive(self):
        return self.process.poll() is None

    def stop(self):
        try:
            self.process.kill()
            self.process.wait(timeout=10)
        except (OSError, subprocess.TimeoutExpired):
            pass

    def send(self, line, wants_reply, timeout):
        """Write one message; return the reply line, or None for a message that gets none.
        Raises RuntimeError when the process is gone or too slow; it is then replaced."""
        if not self.alive():
            self.stop()
            self.start()
        try:
            self.process.stdin.write(line + b'\n')
            self.process.stdin.flush()
            if not wants_reply:
                return None
            reply = self.replies.get(timeout=timeout)
        except (OSError, ValueError, queue.Empty) as problem:
            self.stop()
            self.start()
            raise RuntimeError('timeout' if isinstance(problem, queue.Empty) else 'server process lost')
        if reply is None:
            self.stop()
            self.start()
            raise RuntimeError('server process ended')
        return reply.rstrip(b'\n')


class Gateway:
    def __init__(self, command, workers, timeout, origins):
        self.timeout = timeout
        self.origins = origins
        self.workers = [Worker(command) for _ in range(workers)]
        self.free = queue.Queue()
        for worker in self.workers:
            self.free.put(worker)

    def origin_allowed(self, origin):
        if origin is None:
            return True
        if '*' in self.origins or origin in self.origins:
            return True
        if self.origins:
            return False
        return (urlsplit(origin).hostname or '') in LOCAL_HOSTS

    def exchange(self, messages):
        """Replies to a list of parsed messages, in order; None for one that gets no reply."""
        try:
            worker = self.free.get(timeout=QUEUE_WAIT)
        except queue.Empty:
            raise RuntimeError('busy')
        try:
            out = []
            for message in messages:
                wants_reply = isinstance(message, dict) and 'method' in message and message.get('id') is not None
                is_answer = isinstance(message, dict) and 'method' not in message
                if is_answer:           # the server asks nothing, so there is nothing to answer
                    out.append(None)
                    continue
                line = json.dumps(message, separators=(',', ':')).encode('ascii')
                out.append(worker.send(line, wants_reply, self.timeout))
            return out
        finally:
            self.free.put(worker)

    def stop(self):
        for worker in self.workers:
            worker.stop()


def describe(message):
    """What a request asks for, for the log: the method and a name, never an argument."""
    if not isinstance(message, dict):
        return 'not-a-request'
    method = message.get('method')
    if not isinstance(method, str):
        return 'answer'
    params = message.get('params') if isinstance(message.get('params'), dict) else {}
    name = params.get('name') if method in ('tools/call', 'prompts/get') else params.get('uri') if method == 'resources/read' else None
    return method + (' ' + name[:80] if isinstance(name, str) else '')


def make_handler(gateway, about):
    class Handler(BaseHTTPRequestHandler):
        protocol_version = 'HTTP/1.1'
        server_version = 'flare-gateway'
        sys_version = ''

        def log_message(self, *args):
            pass

        def _origin(self):
            origin = self.headers.get('Origin')
            return origin, gateway.origin_allowed(origin)

        def _send(self, status, body=b'', content_type='application/json', extra=()):
            origin, allowed = self._origin()
            self.send_response(status)
            if body or status not in (202, 204):
                self.send_header('Content-Type', content_type)
            self.send_header('Content-Length', str(len(body)))
            self.send_header('Cache-Control', 'no-store')
            if origin and allowed:
                self.send_header('Access-Control-Allow-Origin', origin)
                self.send_header('Vary', 'Origin')
            for name, value in extra:
                self.send_header(name, value)
            self.end_headers()
            if body and self.command != 'HEAD':
                self.wfile.write(body)

        def _error(self, status, code, text, extra=()):
            body = json.dumps({'jsonrpc': '2.0', 'id': None, 'error': {'code': code, 'message': text}}).encode()
            self._send(status, body, extra=extra)

        def _path(self):
            return urlsplit(self.path).path.rstrip('/') or '/'

        def do_OPTIONS(self):
            origin, allowed = self._origin()
            if not allowed:
                return self._error(403, -32600, 'This origin is not allowed.')
            self._send(204, extra=(('Access-Control-Allow-Methods', 'POST, GET, OPTIONS'),
                                   ('Access-Control-Allow-Headers',
                                    'Content-Type, Accept, Mcp-Session-Id, MCP-Protocol-Version, Last-Event-ID'),
                                   ('Access-Control-Max-Age', '86400')))

        def do_GET(self):
            started = time.time()
            path = self._path()
            if path == '/mcp':
                status = 405
                self._error(405, -32600, 'This server offers no stream; send a message with POST.', (('Allow', 'POST, OPTIONS'),))
            elif path == '/health':
                status = 200
                self._send(200, json.dumps({'status': 'ok', 'workers': len(gateway.workers)}).encode())
            elif path == '/':
                status = 200
                self._send(200, about.encode('utf-8'), 'text/plain; charset=utf-8')
            else:
                status = 404
                self._send(404, b'Not found.\n', 'text/plain; charset=utf-8')
            log('GET', path[:60], status, '%dms' % ((time.time() - started) * 1000))

        do_HEAD = do_GET

        def do_DELETE(self):
            self._error(405, -32600, 'This server keeps no session.', (('Allow', 'POST, OPTIONS'),))

        def do_POST(self):
            started = time.time()
            what = '-'
            status = self._post()
            if isinstance(status, tuple):
                status, what = status
            log('POST', what, status, '%dms' % ((time.time() - started) * 1000))

        def _post(self):
            if self._path() != '/mcp':
                self._send(404, b'Not found.\n', 'text/plain; charset=utf-8')
                return 404
            if not self._origin()[1]:
                self._error(403, -32600, 'This origin is not allowed.')
                return 403
            try:
                length = int(self.headers.get('Content-Length') or '')
            except ValueError:
                self._error(411, -32600, 'A Content-Length is needed.', (('Connection', 'close'),))
                self.close_connection = True
                return 411
            if length > MAX_BODY:
                self._error(413, -32600, 'The message is too large.', (('Connection', 'close'),))
                self.close_connection = True
                return 413
            try:
                message = json.loads(self.rfile.read(length).decode('utf-8'))
            except ValueError:
                self._error(400, -32700, 'The body is not JSON.')
                return 400
            many = isinstance(message, list)
            messages = message if many else [message]
            if not messages or not all(isinstance(m, dict) for m in messages):
                self._error(400, -32600, 'The body is not a JSON-RPC message.')
                return 400
            what = describe(messages[0]) + (' (+%d)' % (len(messages) - 1) if len(messages) > 1 else '')
            try:
                replies = [r for r in gateway.exchange(messages) if r is not None]
            except RuntimeError as problem:
                if str(problem) == 'busy':
                    self._error(503, -32000, 'The server is busy; try again in a moment.', (('Retry-After', '5'),))
                    return 503, what
                ids = [m.get('id') for m in messages if m.get('id') is not None]
                body = json.dumps({'jsonrpc': '2.0', 'id': ids[0] if ids else None,
                                   'error': {'code': -32603, 'message': 'The tool server gave no answer (%s).' % problem}}).encode()
                self._send(504 if str(problem) == 'timeout' else 502, body)
                return (504 if str(problem) == 'timeout' else 502), what
            if not replies:
                self._send(202)
                return 202, what
            self._send(200, b'[' + b','.join(replies) + b']' if many else replies[0])
            return 200, what

    return Handler


def main():
    arguments = sys.argv[1:]
    if '--' not in arguments:
        sys.exit(__doc__)
    split = arguments.index('--')
    parser = argparse.ArgumentParser(add_help=False)
    parser.add_argument('--host', default=os.environ.get('FLARE_GATEWAY_HOST', '127.0.0.1'))
    parser.add_argument('--port', type=int, default=int(os.environ.get('FLARE_GATEWAY_PORT', '8080')))
    parser.add_argument('--workers', type=int, default=int(os.environ.get('FLARE_GATEWAY_WORKERS', '2')))
    parser.add_argument('--timeout', type=float, default=float(os.environ.get('FLARE_GATEWAY_TIMEOUT', '60')))
    parser.add_argument('--allow-origin', action='append', default=[])
    options = parser.parse_args(arguments[:split])
    command = arguments[split + 1:]
    if not command or options.workers < 1:
        sys.exit(__doc__)
    origins = set(options.allow_origin) | {o.strip() for o in os.environ.get('FLARE_GATEWAY_ORIGINS', '').split(',') if o.strip()}
    about = ('FLARE tools: a tool server of the FLARE pipeline (Model Context Protocol).\n'
             'Its address for a client is the path /mcp of this site; messages are sent there with POST.\n'
             'The pipeline and what the tools are: https://github.com/fan-zhongyu/FLARE-pipeline\n')
    gateway = Gateway(command, options.workers, options.timeout, origins)
    server = ThreadingHTTPServer((options.host, options.port), make_handler(gateway, about))
    server.daemon_threads = True

    def stop(*_):
        threading.Thread(target=server.shutdown, daemon=True).start()
    signal.signal(signal.SIGTERM, stop)
    signal.signal(signal.SIGINT, stop)
    log('listening on %s:%d, %d server process(es), origins: %s' % (
        options.host, server.server_address[1], options.workers, ', '.join(sorted(origins)) or 'this machine only'))
    try:
        server.serve_forever()
    finally:
        gateway.stop()
        server.server_close()
        log('stopped')


if __name__ == '__main__':
    main()
