import io
import unittest

import monkey_seat


class MonkeySeatTest(unittest.TestCase):
    def run_script(self, args, responses=()):
        calls = []
        responses = iter(responses)

        def request(method, url, body):
            calls.append((method, url, body))
            return next(responses)

        stdout, stderr = io.StringIO(), io.StringIO()
        code = monkey_seat.run(args, request_fn=request, stdout=stdout, stderr=stderr)
        return code, calls, stdout.getvalue(), stderr.getvalue()

    def test_tier_model_mapping(self):
        self.assertEqual("gpt-6.1-terra", monkey_seat.TIER_MODELS["terra"])
        self.assertEqual("gpt-6.2-sol", monkey_seat.TIER_MODELS["sol"])

    def test_dry_runs_print_terra_and_sol_requests_without_http(self):
        for tier, model in monkey_seat.TIER_MODELS.items():
            with self.subTest(tier=tier):
                code, calls, output, _ = self.run_script(["--tier", tier])
                self.assertEqual(0, code)
                self.assertEqual([], calls)
                self.assertIn(f'"model": "{model}"', output)
                self.assertIn('"sandbox": "read-only"', output)

    def test_apply_is_required_before_any_post(self):
        _, calls, _, _ = self.run_script([])
        self.assertFalse(any(call[0] == "POST" for call in calls))
        _, calls, _, _ = self.run_script(
            ["--apply"], [(404, {}), (201, {"ok": True})])
        self.assertEqual(["GET", "POST"], [call[0] for call in calls])

    def test_different_existing_identity_requires_replace(self):
        existing = {"agent": {"type": "kimi", "metadata": {"model": "kimi-k2"}}}
        code, calls, _, error = self.run_script(["--apply"], [(200, existing)])
        self.assertEqual(2, code)
        self.assertEqual(["GET"], [call[0] for call in calls])
        self.assertIn("use --replace", error)

        code, calls, _, _ = self.run_script(
            ["--apply", "--replace"], [(200, existing), (200, {"ok": True})])
        self.assertEqual(0, code)
        self.assertEqual(["GET", "POST"], [call[0] for call in calls])


if __name__ == "__main__":
    unittest.main()
