#!/usr/bin/env python3
"""Grade live trial answers; publish token figures only for correct arms.

Usage: grade.py summarize live-results.json...
Exits 1 if any task/arm has a run that is not graded correct.
"""
import json
from pathlib import Path
import re
import statistics
import sys

# Markers of a failed tool run.  Each question asks what is unknown, so words
# such as "undetermined", or a test that "failed", are not markers.
FAILURE = re.compile(
    r'worker-crash|confinement-unavailable|timed out|\bfailed twice\b|'
    r'\b(?:command|tool|skill)\b[^.\n]{0,40}\bfailed\b|'
    r'\bunable to (?:report|run|execute|read|obtain|complete)\b|'
    r'\bno (?:\w+ )?results? (?:were|was) returned\b', re.I)
NUMBER = re.compile(r'\d{1,3}(?:,\d{3})+|\d+')


class Unparsed(ValueError):
    """The answer does not match; the message is the reason."""


def normalize(text):
    return re.sub('[\u2010-\u2015\u2212]', '-', text).replace('**', '')


def cell_text(cell):
    return cell.replace('`', '').replace('*', '').strip()


def number(cell, what):
    value = cell_text(cell)
    if not NUMBER.fullmatch(value):
        raise Unparsed(f'{what}: expected a number')
    return int(value.replace(',', ''))


def tables(text):
    """Return Markdown tables as (lower-case header, rows)."""
    found, block = [], []
    for line in text.splitlines() + ['']:
        line = line.strip()
        if line.startswith('|'):
            block.append([c.strip() for c in line.strip('|').split('|')])
            continue
        if len(block) > 2 and all(re.fullmatch(r':?-+:?', c) for c in block[1]):
            header = [cell_text(c).lower() for c in block[0]]
            if any(len(row) != len(header) for row in block[2:]):
                raise Unparsed('table row width differs from its header')
            found.append((header, block[2:]))
        block = []
    return found


def columns(header, wanted):
    """Map each wanted name to exactly one header index, or None."""
    result = {}
    for name, match in wanted.items():
        hits = [i for i, h in enumerate(header) if match(h)]
        if len(hits) != 1:
            return None
        result[name] = hits[0]
    return result


def select_table(found, wanted, what):
    hits = [(cols, rows) for header, rows in found if (cols := columns(header, wanted))]
    if len(hits) != 1:
        raise Unparsed(f'expected exactly one {what} table, found {len(hits)}')
    return hits[0]


# Task a: definition span and callers.

def check_definition(text, expected):
    # Drop code spans without digits (names, a lone parenthesis), then asides.
    text = re.sub(r'`[^`\d\n]*`', ' ', text).replace('`', '')
    definitions, callers, section, indent = [], [], False, 0
    for line in text.splitlines():
        body = re.sub(r'^\s*(?:[-*+]\s+)?', '', line)
        label = body.split(':', 1)[0].lower() if ':' in body else ''
        depth = len(line) - len(line.lstrip())
        if label.startswith('definition'):
            definitions.append(re.sub(r'\([^()]*\)', ' ', body))
            section = False
        elif 'caller' in label:
            callers.append(re.sub(r'\([^()]*\)', ' ', body.split(':', 1)[1]))
            section, indent = True, depth
        elif section and depth > indent:
            callers[-1] += ' ' + re.sub(r'\([^()]*\)', ' ', body)
        elif body:
            section = False
    spans = [(int(a), int(b)) for d in definitions for a, b in re.findall(r'(\d+)\s*-\s*(\d+)', d)]
    if not definitions or set(spans) != {tuple(expected['definition'])}:
        raise Unparsed('definition span is missing or wrong')
    if not callers:
        raise Unparsed('no caller statement')
    pair = re.compile(r'\bline\s+(\d+),?\s+column\s+(\d+)|(?<![\d:])(\d+):(\d+)', re.I)
    found = set()
    for statement in callers:
        for m in pair.finditer(statement):
            found.add((int(m[1] or m[3]), int(m[2] or m[4])))
        if re.search(r'\d{2,}', pair.sub(' ', statement)):
            raise Unparsed('caller statement has a location that cannot be parsed')
    wanted = {tuple(c) for c in expected['callers']}
    if found != wanted or (not wanted and not re.search(r'\bnone\b', ' '.join(callers), re.I)):
        raise Unparsed('caller set differs')


# Task b: gate summary.

def parse_log(text, default='logs'):
    """Independent reader of the format handled by anvil-task-gate-summary."""
    sections = [[default, []]]
    for line in text.split('\n'):
        header = re.fullmatch(r'=== (.*) ===', line)
        if header:
            sections.append([header[1], []])
        else:
            sections[-1][1].append(line)
    suites = {}
    for index, (name, lines) in enumerate(sections):
        body = '\n'.join(lines)
        reports = re.findall(r'gate report:.*\(ran (\d+), failed (\d+), skipped (\d+)\)', body)
        if index == 0 and len(sections) > 1 and not reports:
            continue
        counts = None
        if reports:
            ran, failed, skipped = map(int, reports[-1])
            counts = {'pass': ran - failed, 'fail': failed, 'skipped': skipped}
        stats = dict((k, int(v)) for k, v in re.findall(
            r'^(agreed|parity-failures|standalone-failures|disagreements)=(\d+)$', body, re.M))
        if name in suites:
            raise ValueError('duplicate suite name in log')
        suites[name] = {
            'counts': counts,
            'failing': sorted(set(re.findall(r'^[ \t]*FAILED[ \t]+(?:\d+/\d+[ \t]+)?(\S+)', body, re.M))),
            'comparison': stats,
            'disagreement_names': sorted(set(re.findall(r'^\("[^"\n]*"[ \t]+([^ \t\n()]+)', body, re.M)))
                                  if stats else []}
    return suites


def names_in(cell):
    quoted = re.findall(r'`([^`]+)`', cell)
    if quoted:
        return set(quoted)
    parts = (p.strip() for p in re.sub(r'\([^()]*\)', '', cell).split(','))
    return {p for p in parts if p and p.lower() not in ('none', '-')}


def rows_by_suite(rows, column):
    result = {}
    for row in rows:
        name = cell_text(row[column])
        if name in result:
            raise Unparsed(f'suite {name} listed twice')
        result[name] = row
    return result


def check_gates(text, expected):
    found = tables(text)
    cols, rows = select_table(found, {
        'suite': lambda h: h.startswith('suite'), 'pass': lambda h: h == 'pass',
        'fail': lambda h: h == 'fail', 'skipped': lambda h: h.startswith('skip'),
        'verdict': lambda h: 'verdict' in h,
        'failing': lambda h: 'failing' in h and 'name' in h}, 'gate')
    listed = rows_by_suite(rows, cols['suite'])
    if set(listed) != set(expected):
        raise Unparsed('gate table does not list exactly the suites in the log')
    for name, suite in expected.items():
        row = listed[name]
        verdict = cell_text(row[cols['verdict']]).lower()
        counts = suite['counts']
        if counts:
            for key in ('pass', 'fail', 'skipped'):
                if number(row[cols[key]], f'{name} {key}') != counts[key]:
                    raise Unparsed(f'{name}: wrong {key} count')
            if not verdict.startswith('fail' if counts['fail'] else 'pass'):
                raise Unparsed(f'{name}: wrong verdict')
        else:
            if any(not cell_text(row[cols[k]]).lower().startswith('unknown')
                   for k in ('pass', 'fail', 'skipped')):
                raise Unparsed(f'{name}: counts without a terminal report must be unknown')
            if not ('unknown' in verdict or 'not reported' in verdict):
                raise Unparsed(f'{name}: verdict must be unknown')
        cell = row[cols['failing']]
        if suite['failing']:
            if names_in(cell) != set(suite['failing']):
                raise Unparsed(f'{name}: failing names differ')
        elif '`' in cell:
            raise Unparsed(f'{name}: names a failure that the log does not have')
    compared = {n: s for n, s in expected.items() if s['comparison']}
    if not compared:
        return
    cols, rows = select_table(found, {
        'suite': lambda h: h.startswith('suite'), 'agreed': lambda h: h == 'agreed',
        'parity-failures': lambda h: h.startswith('parity'),
        'standalone-failures': lambda h: h.startswith('standalone'),
        'disagreements': lambda h: 'disagreement' in h and 'rows' in h and 'names' not in h,
        'names': lambda h: 'names' in h and 'disagreement' in h}, 'comparison')
    listed = rows_by_suite(rows, cols['suite'])
    if set(listed) != set(compared):
        raise Unparsed('comparison table does not list exactly the compared suites')
    for name, suite in compared.items():
        row = listed[name]
        for key, value in suite['comparison'].items():
            if number(row[cols[key]], f'{name} {key}') != value:
                raise Unparsed(f'{name}: wrong {key} count')
        if names_in(row[cols['names']]) != set(suite['disagreement_names']):
            raise Unparsed(f'{name}: disagreement names differ')


# Task c: regexp census.

def census(events):
    groups, patterns = {}, set()
    for event in events:
        corpus, api, pattern = event[:3]
        route = (event[3] if len(event) > 3 else None) or 'unknown'
        group = groups.setdefault((corpus, api, route), [0, set()])
        group[0] += 1
        group[1].add(pattern)
        patterns.add(pattern)
    return {'events': len(events), 'unique_patterns': len(patterns),
            'groups': {k: (n, len(p)) for k, (n, p) in groups.items()}}


def check_census(text, expected):
    plain = text.replace('`', '').replace('*', '')
    for key, label in (('events', r'total (?:regexp )?events'),
                       ('unique_patterns', r'globally unique patterns')):
        stated = re.findall(label + r'\s*[:=]?\s*(' + NUMBER.pattern + ')', plain, re.I)
        if not stated or any(int(v.replace(',', '')) != expected[key] for v in stated):
            raise Unparsed(f'{key}: total is missing or wrong')
    cols, rows = select_table(tables(text), {
        'corpus': lambda h: h == 'corpus', 'api': lambda h: h == 'api',
        'route': lambda h: h == 'route', 'events': lambda h: h == 'events',
        'unique': lambda h: h.startswith('unique')}, 'corpus/API/route')
    listed = {}
    for row in rows:
        key = tuple(cell_text(row[cols[k]]) for k in ('corpus', 'api', 'route'))
        if key in listed:
            raise Unparsed('group listed twice')
        listed[key] = (number(row[cols['events']], 'group events'),
                       number(row[cols['unique']], 'group unique patterns'))
    if listed != expected['groups']:
        raise Unparsed('grouped counts differ')


CHECKS = {'a': check_definition, 'b': check_gates, 'c': check_census}


def expected_for(task, input_path, expected_file=None):
    """Build expected data from the input, or None when it is unavailable."""
    try:
        if task == 'a':
            data = json.loads(Path(expected_file).read_text())
            span, callers = data['definition'], data['callers']
            if len(span) != 2 or any(len(c) != 2 for c in callers):
                return None
            return data
        text = Path(input_path).read_text(errors='replace')
        if task == 'b':
            return parse_log(text) or None
        if task == 'c':
            data = census(json.loads(text))
            return data if data['events'] else None
    except (OSError, ValueError, TypeError, KeyError):
        return None
    return None


def grade(task, answer_text, expected):
    """Return (verdict, reason): correct, incorrect or ungraded."""
    if task not in CHECKS:
        return 'ungraded', 'unknown task'
    if not expected:
        return 'ungraded', 'no expected data'
    try:
        text = normalize(answer_text)
        admitted = FAILURE.search(text)
        if admitted:
            return 'incorrect', f'answer admits failure: {admitted[0][:60]!r}'
        CHECKS[task](text, expected)
    except Unparsed as error:
        return 'incorrect', str(error)
    except Exception as error:  # A grader defect must never count as correct.
        return 'incorrect', f'grader error: {type(error).__name__}'
    return 'correct', 'matches expected data'


def median_input(rows):
    """Median total input tokens, cached included; None if any run lacks usage."""
    values = [(r.get('usage') or {}).get('input_tokens') for r in rows]
    return statistics.median(values) if values and all(type(v) is int and v > 0 for v in values) else None


def summarize(rows, baseline='shell'):
    """Per task/arm medians; None unless every run of the arm is correct."""
    groups = {}
    for row in rows:
        groups.setdefault((row.get('task'), row.get('arm')), []).append(row)
    result = {}
    for (task, arm), runs in groups.items():
        good = [r for r in runs if r.get('verdict') == 'correct' and r.get('exit') == 0
                and type(r.get('tokens')) is int and r['tokens'] > 0]
        valid = len(good) == len(runs)
        result[task, arm] = {
            'task': task, 'arm': arm, 'runs': len(runs), 'correct': len(good),
            'tokens': statistics.median(r['tokens'] for r in good) if valid else None,
            'status': 'valid' if valid else f'INVALID {len(good)}/{len(runs)} correct',
            'blocked': next((r.get('reason') for r in runs if r.get('blocked')), None),
            'input': median_input(good) if valid else None,
            'reduction': None, 'input_reduction': None}
    for (task, arm), item in result.items():
        base = result.get((task, baseline))
        if arm != baseline and base and item['tokens'] is not None and base['tokens'] is not None:
            item['reduction'] = 1 - item['tokens'] / base['tokens']
        if arm != baseline and base and item['input'] and base['input']:
            item['input_reduction'] = 1 - item['input'] / base['input']
    return result


def format_summary(summary):
    lines = [f'{"task":<5}{"arm":<13}{"total input":>14}{"vs shell":>10}{"uncached+out":>14}{"vs shell":>10}  status']
    for key in sorted(summary, key=str):
        item = summary[key]
        cells = ''.join(
            ('-' if item[n] is None else f'{item[n]:.0f}').rjust(14)
            + ('-' if item[d] is None else f'{item[d]:.1%}').rjust(10)
            for n, d in (('input', 'input_reduction'), ('tokens', 'reduction')))
        status = item['status'] + (f' ({item["blocked"]})' if item['blocked'] else '')
        lines.append(f'{item["task"]!s:<5}{item["arm"]!s:<13}{cells}  {status}')
    return '\n'.join(lines)


def main(argv):
    if len(argv) < 2 or argv[0] != 'summarize':
        print(__doc__, file=sys.stderr)
        return 2
    rows = []
    for name in argv[1:]:
        data = json.loads(Path(name).read_text())
        rows += data['runs'] if isinstance(data, dict) else data
    summary = summarize(rows)
    print(format_summary(summary))
    return 0 if summary and all(i['status'] == 'valid' for i in summary.values()) else 1


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
