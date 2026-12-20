"""Health route of the service, under the shared /health contract (EV-108).

The route is public: it gives statuses and figures, never an error message or
a value of the host. The reason of a failure goes to the log.
"""

import logging
import os
import time
from datetime import UTC, datetime
from typing import Literal, TypedDict

HealthStatus = Literal["UP", "DEGRADED", "DOWN"]

# Seconds the health route waits for a database connection: the monitoring
# gives up after 5 s, and the pool alone would wait 30 s.
DATABASE_TIMEOUT_SECONDS = 2.0

logger = logging.getLogger(__name__)


class DependencyCheck(TypedDict):
    status: HealthStatus
    latencyMs: float


class HealthChecks(TypedDict):
    database: DependencyCheck


class HealthPayload(TypedDict):
    status: HealthStatus
    serviceName: str
    version: str
    uptimeSeconds: int
    timestamp: str
    responseTimeMs: float
    checks: HealthChecks


_SERVICE_START_TIME = time.time()


def check_database() -> DependencyCheck:
    t0 = time.time()
    try:
        from database import db

        with db.cursor(timeout=DATABASE_TIMEOUT_SECONDS) as cur:
            cur.execute("SELECT 1")
            cur.fetchone()
        latency_ms = round((time.time() - t0) * 1000, 2)
        return {"status": "UP", "latencyMs": latency_ms}
    except Exception as exc:
        latency_ms = round((time.time() - t0) * 1000, 2)
        # The message of the driver may name the host, the port or the account
        # of the database: the log only, never the answer.
        logger.warning("Health check: database unreachable (%s: %s)", type(exc).__name__, exc)
        return {"status": "DOWN", "latencyMs": latency_ms}


def get_health_status() -> tuple[HealthPayload, int]:
    req_start = time.time()
    db_check = check_database()

    overall_status: HealthStatus = "UP" if db_check["status"] == "UP" else "DEGRADED"
    status_code = 200 if overall_status == "UP" else 503

    payload: HealthPayload = {
        "status": overall_status,
        "serviceName": "semantic_translator",
        "version": os.getenv("APP_VERSION", "1.0.0"),
        "uptimeSeconds": int(time.time() - _SERVICE_START_TIME),
        "timestamp": datetime.now(UTC).isoformat(),
        "responseTimeMs": round((time.time() - req_start) * 1000, 2),
        "checks": {
            "database": db_check,
        },
    }

    return payload, status_code
