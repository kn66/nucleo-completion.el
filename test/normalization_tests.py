"""Exercise the generator in isolation from the host Unicode database."""

from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
TABLE = Path("vendor/nucleo-matcher/src/chars/normalize_data.rs")


class NormalizationTests(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        root = Path(directory.name)
        data = root / "data"
        data.mkdir()
        self.script = data / "generate-normalization.py"
        shutil.copyfile(ROOT / "data" / self.script.name, self.script)
        snapshot, = (ROOT / "data").glob("normalization-*.txt")
        self.snapshot = data / snapshot.name
        shutil.copyfile(snapshot, self.snapshot)
        self.output = root / TABLE
        self.output.parent.mkdir(parents=True)
        # A different host UCD with no usable character lookup functions.
        (data / "unicodedata.py").write_text("unidata_version = '0.0.0'\n", encoding="ascii")

    def generate(self, *args):
        return subprocess.run(
            [sys.executable, "-S", self.script, *args], capture_output=True, text=True
        )

    def test_generation_ignores_host_unicode(self):
        self.generate().check_returncode()
        self.assertEqual(self.output.read_bytes(), (ROOT / TABLE).read_bytes())
        self.generate("--check").check_returncode()

    def test_export_requires_matching_version(self):
        original = self.snapshot.read_bytes()
        result = self.generate("--export-ucd")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("found 0.0.0", result.stderr)
        self.assertEqual(self.snapshot.read_bytes(), original)

    def test_corruption_stops_generation_and_check(self):
        self.output.write_bytes(b"existing table")
        self.snapshot.write_bytes(b"corrupt")
        for args in [(), ("--check",)]:
            result = self.generate(*args)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("SHA-256 mismatch", result.stderr)
            self.assertEqual(self.output.read_bytes(), b"existing table")
