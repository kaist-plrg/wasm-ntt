from __future__ import annotations

import hashlib
import json
import pathlib
import subprocess
import tempfile
import unittest

from scripts import wasm_corpus_source as source


def sha256(text: str) -> str:
    return hashlib.sha256(text.encode()).hexdigest()


class RecordedCopyTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temp_context = tempfile.TemporaryDirectory()
        self.root = pathlib.Path(self.temp_context.name).resolve() / "test"
        (self.root / "core").mkdir(parents=True)
        (self.root / "harness").mkdir()
        (self.root / "core" / "a.wast").write_text("(module)\n")
        (self.root / "harness" / "ours.wast").write_text("(module (memory 1))\n")
        self.write_record(source.BASELINE_COMMIT)

    def tearDown(self) -> None:
        self.temp_context.cleanup()

    def write_record(self, commit: str) -> None:
        record = {
            "commit": commit,
            "upstream_files": {"core/a.wast": sha256("(module)\n")},
            "project_files": {"harness/ours.wast": sha256("(module (memory 1))\n")},
        }
        (self.root / source.RECORD_NAME).write_text(json.dumps(record))

    def test_unchanged_copy_of_the_baseline_is_accepted(self) -> None:
        provenance = source.require_baseline(self.root)
        self.assertEqual(provenance["source_commit"], source.BASELINE_COMMIT)
        self.assertEqual(provenance["source_dirty"], False)
        self.assertEqual(provenance["project_files"], ["harness/ours.wast"])

    def test_subdirectory_reports_only_its_own_project_files(self) -> None:
        self.assertEqual(source.require_baseline(self.root / "core")["project_files"], [])
        self.assertEqual(
            source.require_baseline(self.root / "harness")["project_files"], ["ours.wast"]
        )

    def test_other_commit_is_rejected(self) -> None:
        self.write_record("0" * 40)
        with self.assertRaisesRegex(source.SourceError, "expected " + source.BASELINE_COMMIT):
            source.require_baseline(self.root)
        self.assertEqual(source.describe(self.root)["source_commit"], "0" * 40)

    def test_changed_upstream_file_is_rejected(self) -> None:
        (self.root / "core" / "a.wast").write_text("(module (func))\n")
        with self.assertRaisesRegex(source.SourceError, "core/a.wast"):
            source.require_baseline(self.root)

    def test_missing_upstream_file_is_rejected(self) -> None:
        (self.root / "core" / "a.wast").unlink()
        with self.assertRaisesRegex(source.SourceError, "core/a.wast"):
            source.require_baseline(self.root)

    def test_unrecorded_wast_file_is_rejected(self) -> None:
        (self.root / "core" / "extra.wast").write_text("(module)\n")
        with self.assertRaisesRegex(source.SourceError, "core/extra.wast"):
            source.require_baseline(self.root)

    def test_manifest_fields_count_upstream_and_project_files_apart(self) -> None:
        sources = sorted(self.root.rglob("*.wast"))
        fields = source.manifest_fields(self.root, sources, source.require_baseline(self.root))
        self.assertEqual(fields["source_file_count"], 2)
        self.assertEqual(fields["upstream_source_file_count"], 1)
        self.assertEqual(fields["project_source_file_count"], 1)
        self.assertEqual(fields["project_source_files"], ["harness/ours.wast"])


class BaselineCommitTests(unittest.TestCase):
    def test_same_commit_as_the_bundled_reference_interpreter(self) -> None:
        upstream = (
            pathlib.Path(__file__).resolve().parent.parent
            / "p4spec/lib/interface-wasm/upstream.ml"
        )
        self.assertIn(f'let commit = "{source.BASELINE_COMMIT}"', upstream.read_text())


class OtherSourceTests(unittest.TestCase):
    def test_directory_of_unknown_origin_is_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = pathlib.Path(directory)
            (root / "a.wast").write_text("(module)\n")
            with self.assertRaisesRegex(source.SourceError, "cannot tell"):
                source.require_baseline(root)
            self.assertIsNone(source.describe(root)["source_commit"])

    def test_git_checkout_of_another_commit_is_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = pathlib.Path(directory)
            (root / "a.wast").write_text("(module)\n")

            def git(*args: str) -> None:
                subprocess.run(
                    ["git", "-C", str(root), "-c", "user.name=t", "-c", "user.email=t@example.com",
                     "-c", "commit.gpgsign=false", *args],
                    check=True, capture_output=True,
                )

            git("init", "-q")
            git("add", "a.wast")
            git("commit", "-q", "-m", "one")
            provenance = source.describe(root)
            self.assertEqual(provenance["source_kind"], "git checkout")
            self.assertEqual(provenance["source_dirty"], False)
            with self.assertRaisesRegex(source.SourceError, "expected " + source.BASELINE_COMMIT):
                source.require_baseline(root)
            (root / "b.wast").write_text("(module)\n")
            self.assertEqual(source.describe(root)["source_dirty"], True)


if __name__ == "__main__":
    unittest.main()
