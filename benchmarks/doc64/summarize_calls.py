#!/usr/bin/env python3
"""Stream Codex JSONL; one compact line per completed call, never dump bodies."""
import json
import sys
from pathlib import Path

for name in sys.argv[1:]:
    for line in Path(name).open():
        event = json.loads(line)
        item = event.get('item', {})
        if event.get('type') != 'item.completed' or item.get('type') not in (
                'tool_call', 'mcp_tool_call', 'command_execution', 'custom_tool_call'):
            continue
        result = item.get('result')
        detail = {}
        if isinstance(result, dict):
            for block in result.get('content', []):
                if block.get('type') == 'text':
                    try:
                        detail = json.loads(block['text'])
                    except (ValueError, TypeError):
                        pass
        error = item.get('error')
        arguments = item.get('arguments', item.get('command', 'not recorded'))
        if isinstance(arguments, dict):
            arguments = {key: value[:160] + '…' if isinstance(value, str) and len(value)>160 else value
                         for key, value in arguments.items()}
        elif isinstance(arguments, str):
            arguments = arguments[:160]
        print(json.dumps(dict(
            log=Path(name).name, id=item.get('id'),
            tool=item.get('tool', item.get('type')),
            arguments=arguments,
            response_bytes=len(json.dumps(result, ensure_ascii=False).encode()) if result is not None else None,
            status=detail.get('status', item.get('status', 'not recorded')),
            truncated=detail.get('truncated'), error=error), ensure_ascii=False))
