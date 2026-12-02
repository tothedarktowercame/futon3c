import importlib.util
import tempfile
from pathlib import Path
import unittest


ROOT = Path(__file__).parent


def load(name, filename):
    spec = importlib.util.spec_from_file_location(name, ROOT / filename)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


intake = load("paperprinter_reconstruction_intake", "paperprinter_reconstruction_intake.py")
page = load("paperprinter_live_page", "paperprinter_live_page.py")


class PaperPrinterLiveTest(unittest.TestCase):
    def test_unchecked_and_aggregate_zero_are_not_reported_as_observed_zero(self):
        self.assertEqual("not measured (unchecked)", page.detected_now(
            {"status": "unchecked", "V": "0", "G": "0"}, []))
        children = [{"V": "23", "G": "0"}, {"V": "5", "G": "1"}]
        self.assertEqual(
            "not directly measured; 2 child rules report 28 violations · 1 gaps",
            page.detected_now({"status": "active", "V": "0", "G": "0"}, children))
        self.assertEqual("0 violations · 0 gaps", page.detected_now(
            {"status": "active", "V": "0", "G": "0"}, []))

    def test_wave_packet_uses_exact_tracker_id_and_progresses_from_artifacts(self):
        with tempfile.TemporaryDirectory() as raw:
            packet = Path(raw) / "w14-R11"
            packet.mkdir()
            (packet / "production.json").write_text(
                '{"production_id":"R1.1-rewrite-side-fact-citation",'
                '"source_revision":"abc"}')
            record = intake.wave_packet(packet, ["R1.1", "R1.2"])
            self.assertEqual("R1.1", record["target"])
            self.assertEqual("production-proposed", record["stage"])
            (packet / "typed-fixtures.json").write_text('{}')
            record = intake.wave_packet(packet, ["R1.1", "R1.2"])
            self.assertEqual("fixtures-retained", record["stage"])
            (packet / "room-certificate.json").write_text(
                '{"state":"room-replayed"}')
            record = intake.wave_packet(packet, ["R1.1", "R1.2"])
            self.assertEqual("room-replayed", record["stage"])

    def test_ambiguous_packet_is_visible_but_unmapped(self):
        with tempfile.TemporaryDirectory() as raw:
            packet = Path(raw) / "w14-new"
            packet.mkdir()
            (packet / "production.json").write_text(
                '{"production_id":"NEW-unclassified"}')
            record = intake.wave_packet(packet, ["R1.1"])
            self.assertIsNone(record["target"])


if __name__ == "__main__":
    unittest.main()
