#!/usr/bin/env python3
"""A stand-in for the model, on this machine only, for a dry run of an MCP client.

    python scripted_model_endpoint.py <port> <log.jsonl> [first line of the instruction text] [file for the full requests]

Listens on 127.0.0.1.  When the last thing the "model" said in the conversation was not a tool
call, it answers with one call of the tool whose name ends in "list_fits", taken from the tools
the client offered; when it was a tool call, the return has come back, and it answers with one
sentence and ends the turn.  It never asks for more than four calls in all.  No model
and no provider is involved, and nothing here says anything about what a model would do.  It
shows whether the client reaches the server, is allowed to call its tools and passes the
return on.

For every request the log keeps: the path, the model name asked for, the names of the tools
offered, the length of the system text and whether it contains the first line of the FLARE
instruction text, and the kinds of content of the last message.  With a fourth argument every
request is also kept in full, to show what the client adds of its own to what it sends.
"""
import json
import sys
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

PORT, LOG = int(sys.argv[1]), sys.argv[2]
MARK = sys.argv[3] if len(sys.argv) > 3 else ''
FULL = sys.argv[4] if len(sys.argv) > 4 else ''
CALLS = [0]          # tool calls asked for so far; never more than four
SEEN = [0]           # requests answered so far


def system_text(body):
    s = body.get('system') or ''
    if isinstance(s, list):
        s = '\n'.join(b.get('text', '') for b in s if isinstance(b, dict))
    return s


class Handler(BaseHTTPRequestHandler):
    protocol_version = 'HTTP/1.1'

    def log_message(self, *a):
        pass

    def _json(self, code, obj):
        raw = json.dumps(obj).encode()
        self.send_response(code)
        self.send_header('content-type', 'application/json')
        self.send_header('content-length', str(len(raw)))
        self.end_headers()
        self.wfile.write(raw)

    def do_GET(self):
        self._note({'path': self.path, 'method': 'GET'})
        self._json(404, {'type': 'error', 'error': {'type': 'not_found_error', 'message': 'dry run'}})

    def _note(self, rec):
        rec['time'] = time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())
        with open(LOG, 'a', encoding='utf-8') as f:
            f.write(json.dumps(rec, ensure_ascii=False) + '\n')

    def do_POST(self):
        n = int(self.headers.get('content-length') or 0)
        try:
            body = json.loads(self.rfile.read(n).decode() or '{}')
        except ValueError:
            body = {}
        path = self.path.split('?')[0]
        tools = [t.get('name') for t in body.get('tools') or []]
        last = (body.get('messages') or [{}])[-1]
        kinds = [b.get('type') for b in last.get('content')] if isinstance(last.get('content'), list) else ['text']
        sys_text = system_text(body)
        SEEN[0] += 1
        if FULL and SEEN[0] <= 8:      # the first requests are enough to show what the client adds
            with open(FULL, 'a', encoding='utf-8') as f:
                f.write(json.dumps({'path': path, 'body': body}, ensure_ascii=False) + '\n')
        self._note({'path': path, 'method': 'POST', 'model': body.get('model'), 'stream': bool(body.get('stream')),
                    'tools_offered': tools, 'system_characters': len(sys_text),
                    'system_has_instruction_text': bool(MARK) and MARK in sys_text,
                    'messages': len(body.get('messages') or []), 'last_message_role': last.get('role'),
                    'last_message_kinds': kinds})
        if not path.endswith('/v1/messages'):
            if path.endswith('/count_tokens'):
                return self._json(200, {'input_tokens': 1})
            return self._json(404, {'type': 'error', 'error': {'type': 'not_found_error', 'message': 'dry run'}})
        target = [t for t in tools if t and t.endswith('list_fits')]
        said = [m for m in body.get('messages') or [] if m.get('role') == 'assistant']
        called = bool(said) and isinstance(said[-1].get('content'), list) and any(
            b.get('type') == 'tool_use' for b in said[-1]['content'])
        if called or not target or CALLS[0] >= 4:
            blocks = [{'type': 'text', 'text': 'Dry run: the call returned.' if called
                       else 'Dry run: no tool call was made.'}]
            stop = 'end_turn'
        else:
            CALLS[0] += 1
            blocks = [{'type': 'tool_use', 'id': 'toolu_dryrun%02d_%d' % (CALLS[0], int(time.time() * 1000)),
                       'name': target[0], 'input': {}}]
            stop = 'tool_use'
        message = {'id': 'msg_dryrun%d' % int(time.time() * 1000), 'type': 'message', 'role': 'assistant',
                   'model': body.get('model') or 'scripted', 'content': blocks, 'stop_reason': stop,
                   'stop_sequence': None, 'usage': {'input_tokens': 1, 'output_tokens': 1}}
        if not body.get('stream'):
            return self._json(200, message)
        events = [('message_start', {'type': 'message_start', 'message': dict(message, content=[], stop_reason=None)})]
        for i, b in enumerate(blocks):
            if b['type'] == 'text':
                events.append(('content_block_start', {'type': 'content_block_start', 'index': i,
                                                       'content_block': {'type': 'text', 'text': ''}}))
                events.append(('content_block_delta', {'type': 'content_block_delta', 'index': i,
                                                       'delta': {'type': 'text_delta', 'text': b['text']}}))
            else:
                events.append(('content_block_start', {'type': 'content_block_start', 'index': i,
                                                       'content_block': dict(b, input={})}))
                events.append(('content_block_delta', {'type': 'content_block_delta', 'index': i,
                                                       'delta': {'type': 'input_json_delta', 'partial_json': '{}'}}))
            events.append(('content_block_stop', {'type': 'content_block_stop', 'index': i}))
        events.append(('message_delta', {'type': 'message_delta', 'delta': {'stop_reason': stop, 'stop_sequence': None},
                                         'usage': {'output_tokens': 1}}))
        events.append(('message_stop', {'type': 'message_stop'}))
        raw = ''.join('event: %s\ndata: %s\n\n' % (e, json.dumps(d)) for e, d in events).encode()
        self.send_response(200)
        self.send_header('content-type', 'text/event-stream')
        self.send_header('cache-control', 'no-cache')
        self.send_header('content-length', str(len(raw)))
        self.end_headers()
        self.wfile.write(raw)


if __name__ == '__main__':
    ThreadingHTTPServer(('127.0.0.1', PORT), Handler).serve_forever()
