"""Allowlist for nested tool calls.  The caller is hostile: every argument of
every tool has a rule, and anything without one is denied.

check(tool, args, roots) returns (mcp_arguments, git_root_name_or_None).
ROOTS maps a granted name to its resolved host directory; only roots with
export:true may be passed in.  Paths in the result are sandbox paths.
"""
import json
import os
from pathlib import Path
import re


class Denied(Exception):
    """A refused call.  The message is static and safe to return."""


# name -> (returns_json, {argument: (rule, required, default)})
FILE, DIR, TEXT, KIND, BOOL, REV, SPEC = 'file dir text kind bool rev spec'.split()
TOOLS = {
    'file-read': (False, {'path': (FILE, True, None),
                          'offset': ((0, 10_000_000), False, None),
                          'limit': ((1, 5000), False, 2000)}),
    'file-outline': (False, {'path': (FILE, True, None),
                             'format': (('elisp', 'org', 'markdown'), False, None)}),
    'code-extract-pattern': (False, {'path': (FILE, True, None),
                                     'spec-json': (SPEC, True, None)}),
    'sexp-read-file': (True, {'file': (FILE, True, None)}),
    'defs-search': (True, {'name': (TEXT, True, None), 'kind': (KIND, False, None),
                           'fuzzy': (BOOL, False, None), 'limit': ((1, 500), False, 50)}),
    'defs-references': (True, {'symbol': (TEXT, True, None), 'kind': (KIND, False, None),
                               'limit': ((1, 500), False, 100)}),
    'git-log': (True, {'path': (DIR, True, None), 'limit': ((1, 500), False, 20),
                       'no_merges': (BOOL, False, None)}),
    'git-diff-names': (True, {'path': (DIR, True, None), 'from': (REV, False, None),
                              'to': (REV, False, None)}),
}
GIT_TOOLS = ('git-log', 'git-diff-names')
# No ':' (blob access), no '..' (ranges), no '@{' (reflog), never a leading '-'.
REVISION = re.compile(r'[A-Za-z0-9_][A-Za-z0-9_./-]{0,99}(?:[~^][0-9]{0,3}){0,8}')


def is_secret(name):
    name = name.lower()
    return (name.startswith(('.env', 'id_', '.authinfo')) or name.endswith(('.pem', '.key'))
            or 'credentials' in name or name == '.netrc')


def _forbidden(parts):
    return any(is_secret(p) or p.lower() == '.git' for p in parts)


def resolve_path(value, roots, want_dir):
    """Turn ROOT:relative into (root_name, sandbox_path)."""
    if not isinstance(value, str) or len(value) > 1024 or '\0' in value:
        raise Denied('invalid path')
    name, colon, rel = value.partition(':')
    if not colon or name not in roots:
        raise Denied('unknown or unexported root')
    if rel.startswith('/') or '://' in value:
        raise Denied('absolute paths and URIs are refused')
    parts = [p for p in rel.split('/') if p not in ('', '.')]
    if any(p == '..' or p.startswith('~') for p in parts):
        raise Denied('parent or home reference refused')
    root = Path(roots[name])
    real = Path(os.path.realpath(root.joinpath(*parts)))
    if real != root and root not in real.parents:
        raise Denied('path leaves the root')
    inside = real.relative_to(root).parts
    if _forbidden(parts) or _forbidden(inside):
        raise Denied('protected file')
    # A bare or renamed git directory holds object data under another name.
    for i in range(1, len(inside) + 1):
        base = root.joinpath(*inside[:i])
        if (base / 'HEAD').is_file() and (base / 'objects').is_dir():
            raise Denied('protected file')
    if not (real.is_dir() if want_dir else real.is_file()):
        raise Denied('not a directory' if want_dir else 'not a regular file')
    # Pass the resolved path on: the sandbox must not follow links itself.
    return name, '/'.join(('/roots', name) + inside)


def _text(value, limit):
    if (not isinstance(value, str) or not 0 < len(value) <= limit
            or any(ord(c) < 32 for c in value)):
        raise Denied('invalid string')
    return value


def _integer(value, low, high):
    if type(value) is not int or not low <= value <= high:
        raise Denied('number out of bounds')
    return value


def _spec(value):
    """Parse and re-serialise spec-json so only known keys and sizes pass."""
    if not isinstance(value, str) or len(value) > 4096:
        raise Denied('invalid spec')
    try:
        spec = json.loads(value)
    except (ValueError, RecursionError):
        raise Denied('invalid spec') from None
    keys = {'block-start', 'block-end', 'fields', 'max-blocks', 'on-missing-required'}
    if not isinstance(spec, dict) or not set(spec) <= keys or 'block-start' not in spec:
        raise Denied('invalid spec')
    for key in ('block-start', 'block-end'):
        if key in spec:
            _text(spec[key], 512)
    fields = spec.get('fields')
    if not isinstance(fields, list) or not 0 < len(fields) <= 20:
        raise Denied('invalid spec')
    for field in fields:
        if (not isinstance(field, dict) or not {'name', 'regexp'} <= set(field)
                <= {'name', 'regexp', 'required'} or type(field.get('required', False)) is not bool):
            raise Denied('invalid spec')
        _text(field['name'], 100)
        _text(field['regexp'], 512)
    spec['max-blocks'] = _integer(spec.get('max-blocks', 500), 1, 1000)
    if spec.get('on-missing-required', 'skip-block') not in ('skip-block', 'error'):
        raise Denied('invalid spec')
    return json.dumps(spec, ensure_ascii=False)


def check(tool, args, roots):
    if not isinstance(tool, str) or tool not in TOOLS:
        raise Denied('tool is not allowed')
    rules = TOOLS[tool][1]
    if not isinstance(args, dict) or not set(args) <= set(rules):
        raise Denied('unknown argument')
    out, root = {}, None
    for name, (rule, required, default) in rules.items():
        value = args.get(name, default)
        if value is None:
            if required:
                raise Denied('missing argument')
            continue
        if rule in (FILE, DIR):
            root, out[name] = resolve_path(value, roots, rule == DIR)
        elif rule == TEXT:
            out[name] = _text(value, 200)
        elif rule == KIND:
            if not isinstance(value, str) or not re.fullmatch(r'[a-z-]{1,32}(,[a-z-]{1,32}){0,9}', value):
                raise Denied('invalid kind')
            out[name] = value
        elif rule == BOOL:
            if type(value) is not bool:
                raise Denied('invalid boolean')
            if value:
                out[name] = 'true'
        elif rule == REV:
            if (not isinstance(value, str) or '..' in value
                    or not REVISION.fullmatch(value)):
                raise Denied('invalid revision')
            out[name] = value
        elif rule == SPEC:
            out[name] = _spec(value)
        elif isinstance(rule[0], str):
            if value not in rule:
                raise Denied('invalid choice')
            out[name] = value
        else:
            # Every MCP parameter is typed as a string.
            out[name] = str(_integer(value, *rule))
    return out, root if tool in GIT_TOOLS else None
