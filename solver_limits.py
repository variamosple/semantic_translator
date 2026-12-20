"""Limits of a request to the solvers (EV-123, RSO-30, RSO-31, RSN-63).

The service has four synchronous workers shared by everyone: a request that
never ends holds one of them for good. Three limits keep them free.

- SOLVE_TIME_LIMIT_SECONDS: the time a request may spend translating and
  solving, all solver calls of that request together (an iteration runs one
  call per element). Past it, the request answers "timeout".
- The gunicorn timeout (gunicorn.conf.py) is above it, and the timeout of the
  nginx gateway (300 s) above both: the worker is freed before nginx gives up.
- MAX_SOLUTIONS and MAX_SOLUTIONS_BYTES: each solution of nsolve is a copy of
  the whole project, so the answer grows with operation_n times the project.
"""

import time

# 180 s was already the limit of SWI-Prolog: what it answered before still
# answers. Z3 and MiniZinc had none.
SOLVE_TIME_LIMIT_SECONDS = 180.0

# Solutions one request may ask for; the Laboratory asks for 1000 by default.
MAX_SOLUTIONS = 1000

# Bound of operation_n times the size of the request: the memory used to build
# the answer was about ten times its size (RSO-31), in a 1 GB container.
MAX_SOLUTIONS_BYTES = 32 * 1024 * 1024

# Value of the "status" field of an answer cut by the time limit.
TIMEOUT_STATUS = "timeout"


class SolverTimeout(Exception):
    """The time limit of the request passed before the solver found an answer."""

    def __init__(self, seconds: float = SOLVE_TIME_LIMIT_SECONDS) -> None:
        super().__init__(
            f"The solver did not finish within {seconds:g} s, the time limit of a request. "
            "Simplify the model or the query, or ask for fewer solutions."
        )


class Deadline:
    """The moment a request must stop solving, shared by all its solver calls."""

    def __init__(
        self,
        seconds: float = SOLVE_TIME_LIMIT_SECONDS,
        clock=time.monotonic,
    ) -> None:
        self.seconds = seconds
        self._clock = clock
        self._end = clock() + seconds

    def remaining(self) -> float:
        """Seconds left, never below zero."""
        return max(0.0, self._end - self._clock())

    def expired(self) -> bool:
        return self.remaining() <= 0

    def require(self) -> float:
        """Seconds left for the next solver call; raises SolverTimeout when none."""
        remaining = self.remaining()
        if remaining <= 0:
            raise SolverTimeout(self.seconds)
        return remaining

    def require_ms(self) -> int:
        """require(), in whole milliseconds, at least 1 (Z3, MiniZinc)."""
        return max(1, int(self.require() * 1000))


def solution_count_error(count: int | None, request_bytes: int) -> str | None:
    """Why a request may not ask for count solutions, or None when it may.

    request_bytes is the size of the request: each solution of the answer
    carries a copy of the project it holds.
    """
    if count is None:
        return None
    if count > MAX_SOLUTIONS:
        return f"operation_n must be at most {MAX_SOLUTIONS} (the request asks for {count})"
    if count * max(request_bytes, 1) > MAX_SOLUTIONS_BYTES:
        allowed = max(1, MAX_SOLUTIONS_BYTES // max(request_bytes, 1))
        return (
            f"operation_n must be at most {allowed} for this project: each solution "
            f"carries a copy of the project ({request_bytes // 1024} KB), and an answer "
            f"may hold {MAX_SOLUTIONS_BYTES // (1024 * 1024)} MB of solutions"
        )
    return None
