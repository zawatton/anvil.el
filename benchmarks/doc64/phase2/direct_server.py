#!/usr/bin/env python3
"""Expose the Phase 2 read-only tools directly over MCP stdio."""
import json
from pathlib import Path
import resource
import sys
import tempfile
import time

sys.path.insert(0, str(Path(__file__).resolve().parents[3] / 'code-mode'))
import policy
import server
from tool_host import HostError, ToolHost

CALL_LOG = 'calls.jsonl'
TIMEOUT = 30
MAX_BYTES = 2 * 1024 * 1024


def tool_schema(name, roots):
    returns_json, rules = policy.TOOLS[name]
    properties = {}
    required = []
    for argument, (rule, needed, _) in rules.items():
        schema = {'type': 'string'}
        if rule in (policy.FILE, policy.DIR):
            schema['description'] = 'ROOT:relative path. Roots: ' + ', '.join(sorted(roots))
        elif rule == policy.BOOL:
            schema['type'] = 'boolean'
        elif isinstance(rule, tuple):
            if isinstance(rule[0], int):
                schema.update(type='integer', minimum=rule[0], maximum=rule[1])
            else:
                schema['enum'] = list(rule)
        properties[argument] = schema
        if needed:
            required.append(argument)
    # generate.py publishes DOCS in CATALOG. Importing generate.py rewrites files.
    description = next(entry['description'] for entry in server.CATALOG
                       if entry.get('tool') and entry['name'] == name)
    description = description.replace('NO_MERGES t', 'NO_MERGES true')
    if name in ('git-log', 'git-diff-names', 'defs-search'):
        # The same row fields and revision arguments apply to direct JSON calls.
        shapes = server.NESTED_HELP.split('Data is alists and vectors: ', 1)[1]
        rows, listing = shapes.split(' List all files: ', 1)
        shape = next(part.strip(' .') for part in rows.split(';') if name in part)
        description += '\n' + shape.replace('a vector', 'an array') + '.'
        if name == 'git-diff-names':
            description += (' List all files: ' + listing.replace(':from ', 'with from ')
                            .replace(':to ', 'and to '))
    if returns_json:
        description += '\nThe MCP text content contains JSON.'
    return {'name': name, 'description': description,
            'inputSchema': {'type': 'object', 'properties': properties,
                            'required': required, 'additionalProperties': False}}


class DirectServer:
    def __init__(self, config):
        self.roots = {name: grant['path'] for name, grant in config['roots'].items()
                      if grant.get('export') is True}
        self.state = Path(config['state_root'])
        self.state.mkdir(mode=0o700, parents=True, exist_ok=True)
        self.host = None
        self.scratch = None

    def close(self):
        if self.host is not None:
            self.host.close()
            self.host = None
        if self.scratch is not None:
            self.scratch.cleanup()
            self.scratch = None

    def call(self, name, arguments):
        deadline = time.monotonic() + TIMEOUT
        try:
            if self.host is None:
                self.scratch = tempfile.TemporaryDirectory(prefix='host-', dir=self.state)
                self.host = ToolHost(self.roots, self.scratch.name)
                self.host.start(deadline)
            value = self.host.call(name, arguments, deadline, MAX_BYTES)
        except policy.Denied as error:
            value = {'ok': False, 'text': str(error)}
        except (HostError, OSError, ValueError) as error:
            self.close()
            value = {'ok': False, 'text': str(error)}
        # Native host code mode may combine multiple MCP requests in one item.
        with (self.state / CALL_LOG).open('a', encoding='utf-8') as log:
            log.write(json.dumps({'arguments': arguments, 'text': value['text']}) + '\n')
        return {'content': [{'type': 'text', 'text': value['text']}],
                'isError': not value['ok']}

    def request(self, method, params):
        if method == 'initialize':
            return {'protocolVersion': '2024-11-05', 'capabilities': {'tools': {}},
                    'serverInfo': {'name': 'phase2-direct', 'version': '1'}}
        if method == 'ping':
            return {}
        if method == 'tools/list':
            return {'tools': [tool_schema(name, self.roots) for name in policy.TOOLS]}
        if method == 'tools/call':
            return self.call(params['name'], params.get('arguments', {}))
        raise KeyError(method)


def serve(config, source=sys.stdin, sink=sys.stdout):
    bridge = DirectServer(config)
    try:
        for line in source:
            response = {'jsonrpc': '2.0', 'id': None}
            try:
                request = json.loads(line)
                if not isinstance(request, dict):
                    raise ValueError('request object required')
                if 'id' not in request:
                    continue
                response['id'] = request['id']
                method = request['method']
                params = request.get('params', {})
                if not isinstance(params, dict):
                    raise ValueError('params object required')
                if method not in ('initialize', 'ping', 'tools/list', 'tools/call'):
                    response['error'] = {'code': -32601, 'message': 'Method not found'}
                else:
                    response['result'] = bridge.request(method, params)
            except (ValueError, KeyError, TypeError):
                response['error'] = {'code': -32600, 'message': 'Invalid request'}
            print(json.dumps(response), file=sink, flush=True)
    finally:
        bridge.close()


if __name__ == '__main__':
    _, hard = resource.getrlimit(resource.RLIMIT_AS)
    cap = 8388608 * 1024
    resource.setrlimit(resource.RLIMIT_AS, (cap if hard < 0 else min(cap, hard), hard))
    serve(json.loads(Path(sys.argv[1]).read_text(encoding='utf-8')))
