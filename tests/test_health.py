import json
import os
import unittest
from unittest.mock import MagicMock, patch

from flask import Flask

# database.py reads its settings at import; the pool is not opened by the tests.
for _name in ("DIALECT", "HOST", "PORT", "NAME", "SCHEMA", "USER", "PASSWORD"):
    os.environ.setdefault(f"SEMANTIC_TRANSLATOR_DB_{_name}", "test")

import health  # noqa: E402
from execution_history import history_recorder  # noqa: E402
from health import get_health_status  # noqa: E402

# What the driver may say when the database is unreachable: it names the host,
# the port and the account.
DRIVER_MESSAGE = 'connection to server at "db-host.internal" (5432) failed: role "st_user"'


class HealthStatusTestCase(unittest.TestCase):
    @patch("health.check_database")
    def test_health_status_up(self, mock_check_db):
        mock_check_db.return_value = {"status": "UP", "latencyMs": 4.5}

        payload, status_code = get_health_status()

        self.assertEqual(status_code, 200)
        self.assertEqual(payload["status"], "UP")
        self.assertEqual(payload["serviceName"], "semantic_translator")
        self.assertEqual(payload["checks"]["database"]["status"], "UP")

    @patch("health.check_database")
    def test_health_status_degraded(self, mock_check_db):
        mock_check_db.return_value = {"status": "DOWN", "latencyMs": 50.0}

        payload, status_code = get_health_status()

        self.assertEqual(status_code, 503)
        self.assertEqual(payload["status"], "DEGRADED")
        self.assertEqual(payload["checks"]["database"]["status"], "DOWN")

    @patch("health.check_database")
    def test_answer_follows_the_shared_contract_only(self, mock_check_db):
        mock_check_db.return_value = {"status": "UP", "latencyMs": 4.5}

        payload, _ = get_health_status()

        self.assertEqual(
            set(payload),
            {
                "status",
                "serviceName",
                "version",
                "uptimeSeconds",
                "timestamp",
                "responseTimeMs",
                "checks",
            },
        )
        # No value of the host: the memory of the machine is not given.
        self.assertEqual(set(payload["checks"]), {"database"})


class CheckDatabaseTestCase(unittest.TestCase):
    def _failing_db(self):
        db = MagicMock()
        db.cursor.side_effect = RuntimeError(DRIVER_MESSAGE)
        return db

    def test_unreachable_database_is_down_without_its_message(self):
        with (
            patch("database.db", self._failing_db()),
            self.assertLogs("health", level="WARNING") as logs,
        ):
            check = health.check_database()

        self.assertEqual(check["status"], "DOWN")
        self.assertEqual(set(check), {"status", "latencyMs"})
        self.assertNotIn("db-host", json.dumps(check))
        # The reason goes to the log, for whoever runs the server.
        self.assertIn(DRIVER_MESSAGE, logs.output[0])

    def test_waits_a_short_time_for_a_connection(self):
        db = MagicMock()
        cursor = db.cursor.return_value.__enter__.return_value
        cursor.fetchone.return_value = {"?column?": 1}

        with patch("database.db", db):
            check = health.check_database()

        self.assertEqual(check["status"], "UP")
        db.cursor.assert_called_once_with(timeout=health.DATABASE_TIMEOUT_SECONDS)
        self.assertLess(health.DATABASE_TIMEOUT_SECONDS, 5)


class HealthRouteHistoryTestCase(unittest.TestCase):
    def _app(self):
        app = Flask(__name__)
        history_recorder.init_history_recorder(app)

        @app.route("/health")
        def route_health():
            return {"status": "UP"}

        @app.route("/status")
        def route_status():
            return "Server is up and running"

        @app.route("/query", methods=["POST"])
        def route_query():
            return {"data": {"content": True}}

        return app

    @patch("execution_history.history_recorder.HistoryRepository")
    def test_probes_are_not_recorded(self, repository):
        client = self._app().test_client()

        self.assertEqual(client.get("/health").status_code, 200)
        self.assertEqual(client.get("/status").status_code, 200)

        repository.return_value.save.assert_not_called()

    @patch("execution_history.history_recorder.HistoryRepository")
    def test_probe_answers_when_the_history_cannot_be_written(self, repository):
        repository.return_value.save.side_effect = RuntimeError(DRIVER_MESSAGE)
        client = self._app().test_client()

        response = client.get("/health")

        self.assertEqual(response.status_code, 200)
        self.assertEqual(response.get_json(), {"status": "UP"})

    @patch("execution_history.history_recorder.HistoryRepository")
    def test_queries_are_still_recorded(self, repository):
        client = self._app().test_client()

        client.post("/query", json={"data": {}})

        repository.return_value.save.assert_called_once()


if __name__ == "__main__":
    unittest.main()
