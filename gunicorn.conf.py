"""Settings of gunicorn for the service (EV-123).

Read by the CMD of the Dockerfile. Order of the limits, the smallest first:

1. solver_limits.SOLVE_TIME_LIMIT_SECONDS (180 s): a request stops solving
   and answers "timeout".
2. timeout (270 s): a worker that still has not answered (a long translation,
   a solver that ignores its limit) is killed by gunicorn and replaced.
3. proxy_read_timeout of the nginx gateway (300 s), after which nginx answers
   504: the worker is freed before that.
"""

import contextlib
import os
import signal
import time

bind = "0.0.0.0:5000"
workers = 4
# Synchronous workers: a solver call holds its worker (RSO-37 keeps sync).
worker_class = "sync"
timeout = 270

# Seconds the processes left by a worker get to stop before SIGKILL.
STOP_GRACE_SECONDS = 2.0


def post_fork(server, worker):
    """Each worker leads its own process group.

    The processes a worker starts (minizinc and the solver it runs, swipl) join
    that group, so that they can be stopped with their worker, however the
    worker ends (RSN-33).
    """
    os.setpgid(0, 0)


def _group_alive(pgid):
    try:
        os.killpg(pgid, 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        return True
    return True


def child_exit(server, worker):
    """Stop what the worker left running: its whole process group.

    Runs in the arbiter after a worker exits, also when it was killed by
    gunicorn's timeout (SIGKILL), when it could not stop its children itself.
    SIGTERM first: minizinc runs its solver (fzn-gecode) in a group of its
    own, and stops it on SIGTERM, not on SIGKILL. Then SIGKILL for what is
    left after STOP_GRACE_SECONDS.
    """
    try:
        os.killpg(worker.pid, signal.SIGTERM)
    except ProcessLookupError:
        return  # nothing left
    except PermissionError:
        server.log.warning("Could not stop the processes left by worker %s", worker.pid)
        return
    deadline = time.monotonic() + STOP_GRACE_SECONDS
    while _group_alive(worker.pid) and time.monotonic() < deadline:
        time.sleep(0.05)
    with contextlib.suppress(ProcessLookupError, PermissionError):
        os.killpg(worker.pid, signal.SIGKILL)
