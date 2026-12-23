"""Unit tests for the nested-call allowlist (no sandbox needed)."""
import importlib.util
from pathlib import Path
import tempfile
import unittest
spec = importlib.util.spec_from_file_location('policy', Path(__file__).resolve().parents[1] / 'code-mode/policy.py')
policy = importlib.util.module_from_spec(spec); spec.loader.exec_module(policy)


class PolicyTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name).resolve() / 'src'
        for d in ('.git/objects', 'bare/objects', 'sub'):
            (self.root / d).mkdir(parents=True)
        for f in ('a.el', '.env', 'x.PEM', 'id_rsa', '.git/config', 'bare/HEAD', 'bare/objects/o'):
            (self.root / f).write_text('x')
        (self.root.parent / 'outside').write_text('x')
        (self.root / 'escape').symlink_to(self.root.parent / 'outside')
        (self.root / 'alias').symlink_to('.env')
        (self.root / 'link.el').symlink_to('a.el')
        self.roots = {'src': str(self.root)}

    def denied(self, tool, args, reason):
        with self.assertRaisesRegex(policy.Denied, reason):
            policy.check(tool, args, self.roots)

    def read(self, path, reason):
        self.denied('file-read', {'path': path}, reason)

    def test_allowed(self):
        self.assertEqual(policy.check('file-read', {'path': 'src:link.el', 'offset': 0}, self.roots),
                         ({'path': '/roots/src/a.el', 'offset': '0', 'limit': '2000'}, None))
        self.assertEqual(policy.check('git-log', {'path': 'src:', 'no_merges': False}, self.roots),
                         ({'path': '/roots/src', 'limit': '20'}, 'src'))

    def test_absolute(self):
        self.read('src:/etc/passwd', 'absolute')

    def test_uri(self):
        self.read('src:file://a.el', 'URIs')

    def test_parent(self):
        self.read('src:sub/../a.el', 'parent')

    def test_home(self):
        self.read('src:~/a.el', 'home')

    def test_nul(self):
        self.read('src:a.el\0', 'invalid path')

    def test_unknown_root(self):
        self.read('other:a.el', 'unexported root')

    def test_escaping_symlink(self):
        self.read('src:escape', 'leaves the root')

    def test_secret_names(self):
        for path in ('src:.env', 'src:x.PEM', 'src:id_rsa', 'src:alias'):
            self.read(path, 'protected')

    def test_git_directory(self):
        self.read('src:.git/config', 'protected')

    def test_bare_repository(self):
        self.read('src:bare/objects/o', 'protected')

    def test_tool_and_argument(self):
        self.denied('file-create', {}, 'not allowed')
        self.denied('file-read', {'path': 'src:a.el', 'x': 1}, 'unknown argument')

    def test_bounds(self):
        for value in (0, 5001, True, '1'):
            self.denied('file-read', {'path': 'src:a.el', 'limit': value}, 'out of bounds')

    def test_revision(self):
        for value in ('-p', '--output=x', 'HEAD:.env', 'a..b', 'HEAD@{1}', ''):
            self.denied('git-diff-names', {'path': 'src:', 'from': value}, 'revision')
        policy.check('git-diff-names', {'path': 'src:', 'from': 'HEAD~2', 'to': 'v1.0/x^'}, self.roots)

    def test_spec(self):
        for value in ('[]', '{"block-start":"a","fields":[{"name":"n","regexp":"r"}],"eval":1}', '[' * 4000,
                      '{"block-start":"a","fields":[{"name":"n","regexp":"r"}],"max-blocks":100000}'):
            with self.assertRaises(policy.Denied):
                policy.check('code-extract-pattern', {'path': 'src:a.el', 'spec-json': value}, self.roots)


if __name__ == '__main__':
    unittest.main()
