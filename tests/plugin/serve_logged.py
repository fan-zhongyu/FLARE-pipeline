#!/usr/bin/env python3
"""Keep a copy of everything an MCP client and a local MCP server say to each other.

    python serve_logged.py <log.jsonl> <server program> [arguments ...]

The client starts this program in place of the server.  It starts the server, passes every
line from the client to the server and every line from the server to the client without
changing a byte, and appends each line to the log with the time and the direction.  The log
is the record of the conversation on the side of the server: it does not depend on what the
client chooses to keep.

One line of the log: {"time": UTC time, "from": "client" | "server" | "wrapper", "text": the line}.
Lines "from wrapper" mark the start (with the command) and the end (with the exit code).
"""
import json
import signal
import subprocess
import sys
import threading
import time


def main():
    if len(sys.argv) < 3:
        sys.exit(__doc__)
    log_path, command = sys.argv[1], sys.argv[2:]
    log = open(log_path, 'a', encoding='utf-8')
    lock = threading.Lock()

    def note(who, text):
        now = time.time()
        stamp = time.strftime('%Y-%m-%dT%H:%M:%S', time.gmtime(now)) + '.%03dZ' % (now % 1 * 1000)
        with lock:
            log.write(json.dumps({'time': stamp, 'from': who, 'text': text}, ensure_ascii=False) + '\n')
            log.flush()

    note('wrapper', 'start: ' + json.dumps(command))
    server = subprocess.Popen(command, stdin=subprocess.PIPE, stdout=subprocess.PIPE)

    def stop(*_):
        server.terminate()
    signal.signal(signal.SIGTERM, stop)
    signal.signal(signal.SIGINT, stop)

    def to_server():
        for raw in iter(sys.stdin.buffer.readline, b''):
            note('client', raw.decode('utf-8', 'replace').rstrip('\n'))
            try:
                server.stdin.write(raw)
                server.stdin.flush()
            except (BrokenPipeError, ValueError):
                break
        try:
            server.stdin.close()
        except (BrokenPipeError, ValueError):
            pass

    threading.Thread(target=to_server, daemon=True).start()
    for raw in iter(server.stdout.readline, b''):
        note('server', raw.decode('utf-8', 'replace').rstrip('\n'))
        try:
            sys.stdout.buffer.write(raw)
            sys.stdout.buffer.flush()
        except BrokenPipeError:
            server.terminate()
            break
    code = server.wait()
    note('wrapper', 'end: exit code %d' % code)
    sys.exit(code)


if __name__ == '__main__':
    main()
