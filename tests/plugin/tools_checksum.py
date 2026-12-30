#!/usr/bin/env python3
"""The checksum of the tool definitions as flare-chat and the benchmark runner take it.

    python3 tools_checksum.py <output of `flare-tools list`>

Both programs send the definitions as name, description and input_schema, and record the
SHA-256 of their JSON text with sorted keys (tools_sha256 of a round and of agent/tested.json).
"""
import hashlib
import json
import sys

with open(sys.argv[1], encoding='utf-8') as handle:
    listed = json.load(handle)['tools']
tools = [{'name': t['name'], 'description': t['description'], 'input_schema': t['inputSchema']} for t in listed]
print(hashlib.sha256(json.dumps(tools, sort_keys=True).encode('utf-8')).hexdigest())
print('tools: %d' % len(tools))
