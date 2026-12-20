"""Limits of a request to the solvers (EV-123, RSO-30, RSO-31, RSN-63).

A request stops solving at its deadline and says so: 422 with the status
"timeout" when nothing was found, or the solutions found marked incomplete.
nsolve asks for a bounded number of solutions. A worker that gunicorn kills
leaves no solver process behind.
"""

import contextlib
import importlib.util
import io
import os
import shutil
import signal
import subprocess
import tempfile
import time
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

import z3
from flask import Flask
from minizinc import Status

import solver_limits
from old_request_handler.request_handler import request_handler
from old_request_handler.targets.minzinc.minizinc_bridge import run_with_time_limit
from old_request_handler.targets.swi.prolog_bridge import SWIBridge
from old_request_handler.targets.z3.z3_bridge import Z3Bridge, run_iterative_solve
from solver_limits import Deadline, SolverTimeout, solution_count_error
from tests.test_query_statistics import MODEL, PROJECT, RULES

ROOT_DIR = Path(__file__).resolve().parent.parent

# Seconds allowed above a deadline: starting a solver process, reading back.
MARGIN = 5.0


class FakeClock:
    def __init__(self):
        self.now = 1000.0

    def __call__(self):
        return self.now


class LimitedDeadline(Deadline):
    """A deadline that lets `calls` solver calls start, then has passed."""

    def __init__(self, calls):
        super().__init__(seconds=60)
        self.calls = calls

    def require(self):
        if self.calls <= 0:
            raise SolverTimeout(self.seconds)
        self.calls -= 1
        return super().require()


def sum_of_cubes():
    """x³ + y³ = z³ over positive integers: no solution, and no proof of it
    that Z3 or Gecode can find (RSO-30, RSN-22)."""
    x, y, z = z3.Ints("x y z")
    constraints = [x > 0, y > 0, z > 0, x * x * x + y * y * y == z * z * z]
    return SimpleNamespace(constraints=constraints, var_decls={"x": x, "y": y, "z": z})


def children_of(pid):
    """Pids of the live processes whose parent is pid."""
    found = []
    for stat in Path("/proc").glob("[0-9]*/stat"):
        try:
            fields = stat.read_text().rsplit(")", 1)[1].split()
        except OSError:
            continue
        if fields[0] != "Z" and int(fields[1]) == pid:
            found.append(int(stat.parent.name))
    return found


class DeadlineTestCase(unittest.TestCase):
    def test_counts_down_and_then_refuses(self):
        clock = FakeClock()
        deadline = Deadline(seconds=10, clock=clock)

        self.assertEqual(deadline.require(), 10)
        clock.now += 9.5
        self.assertAlmostEqual(deadline.remaining(), 0.5)
        self.assertEqual(deadline.require_ms(), 500)
        clock.now += 1
        self.assertEqual(deadline.remaining(), 0)
        self.assertTrue(deadline.expired())
        with self.assertRaises(SolverTimeout) as raised:
            deadline.require()
        self.assertIn("10 s", str(raised.exception))

    def test_order_of_the_limits(self):
        spec = importlib.util.spec_from_file_location("gconf", ROOT_DIR / "gunicorn.conf.py")
        gconf = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(gconf)

        # Solving < gunicorn's timeout < the 300 s of the nginx gateway
        self.assertLess(solver_limits.SOLVE_TIME_LIMIT_SECONDS, gconf.timeout)
        self.assertLess(gconf.timeout, 300)
        self.assertGreater(gconf.timeout, 240)


class SolutionCountTestCase(unittest.TestCase):
    def test_accepts_the_laboratory_default(self):
        self.assertIsNone(solution_count_error(None, 30_000))
        self.assertIsNone(solution_count_error(1000, 30_000))

    def test_refuses_more_than_the_maximum(self):
        error = solution_count_error(1001, 1_000)
        self.assertIn("at most 1000", error)

    def test_refuses_an_answer_too_large_for_the_project(self):
        largest_project = 471 * 1024  # the largest project read on 2026-12-03
        self.assertIsNone(solution_count_error(69, largest_project))
        error = solution_count_error(70, largest_project)
        self.assertIn("at most 69 for this project", error)


def solver_with(model):
    s = z3.Solver()
    s.add(model.constraints)
    return s


class Z3LimitTestCase(unittest.TestCase):
    def test_sum_of_cubes_stops_at_the_deadline(self):
        bridge = Z3Bridge(deadline=Deadline(seconds=1))
        started = time.monotonic()

        with self.assertRaises(SolverTimeout):
            bridge.solve(sum_of_cubes(), 1)

        self.assertLess(time.monotonic() - started, 1 + MARGIN)

    def test_a_cut_enumeration_returns_what_it_found_as_incomplete(self):
        a = z3.Int("a")
        model = SimpleNamespace(constraints=[a >= 0, a < 100], var_decls={"a": a})

        sols, complete = run_iterative_solve(solver_with(model), model, 10, LimitedDeadline(3))

        self.assertEqual(len(sols), 3)
        self.assertFalse(complete)

    def test_a_full_enumeration_is_complete(self):
        a = z3.Int("a")
        model = SimpleNamespace(constraints=[a >= 0, a < 3], var_decls={"a": a})

        sols, complete = run_iterative_solve(solver_with(model), model, 10, Deadline(seconds=30))

        self.assertEqual(len(sols), 3)
        self.assertTrue(complete)


class FakeInstance:
    def __init__(self, status, count):
        self.result = mock.MagicMock(status=status)
        self.result.__len__.return_value = count
        self.calls = []

    def solve(self, **kwargs):
        self.calls.append(kwargs)
        return self.result


class MiniZincStatusTestCase(unittest.TestCase):
    def test_passes_the_time_left_as_time_limit(self):
        instance = FakeInstance(Status.SATISFIED, 1)
        clock = FakeClock()
        deadline = Deadline(seconds=180, clock=clock)
        clock.now += 30

        run_with_time_limit(instance, deadline, 1)

        self.assertEqual(instance.calls[0]["time_limit"].total_seconds(), 150)

    def test_no_solution_at_the_limit_is_a_timeout(self):
        with self.assertRaises(SolverTimeout):
            run_with_time_limit(FakeInstance(Status.UNKNOWN, 0), Deadline(), 1)

    def test_completeness(self):
        cases = [
            (Status.SATISFIED, 1, 1, False, True),
            (Status.SATISFIED, 2, 5, False, False),
            (Status.ALL_SOLUTIONS, 2, 5, False, True),
            (Status.UNSATISFIABLE, 0, 1, False, True),
            (Status.OPTIMAL_SOLUTION, 1, None, True, True),
            (Status.SATISFIED, 1, None, True, False),
        ]
        for status, count, wanted, optimizing, complete in cases:
            with self.subTest(status=status, count=count, optimizing=optimizing):
                _, got = run_with_time_limit(
                    FakeInstance(status, count), Deadline(), wanted, optimizing=optimizing
                )
                self.assertEqual(got, complete)


@unittest.skipUnless(shutil.which("minizinc"), "minizinc is not installed here")
class MiniZincProcessTestCase(unittest.TestCase):
    def test_a_long_search_stops_at_the_deadline_without_leftover(self):
        from minizinc import Instance, Model, Solver

        # 14 pigeons in 13 holes, pairwise: Gecode explores about 13! nodes.
        model = Model()
        model.add_string(
            "array[1..14] of var 1..13: p;\n"
            "constraint forall(i, j in 1..14 where i < j)(p[i] != p[j]);\n"
            "solve satisfy;"
        )
        instance = Instance(Solver.lookup("gecode"), model)
        started = time.monotonic()

        with self.assertRaises(SolverTimeout):
            run_with_time_limit(instance, Deadline(seconds=2), 1)

        self.assertLess(time.monotonic() - started, 2 + MARGIN)
        self.assertEqual(children_of(os.getpid()), [])


@unittest.skipUnless(shutil.which("swipl"), "swipl is not installed here")
class SWILimitTestCase(unittest.TestCase):
    def query(self, query_str, n_sols, seconds):
        bridge = SWIBridge(deadline=Deadline(seconds=seconds))
        with tempfile.NamedTemporaryFile(dir="/tmp", suffix=".pl") as program:
            program.write(b":- use_module(library(clpfd)).\n")
            program.flush()
            with contextlib.redirect_stdout(io.StringIO()):
                sols = bridge.query(program.name, query_str, n_sols)
        return bridge, sols

    def test_a_query_without_answer_stops_at_the_deadline(self):
        started = time.monotonic()

        with self.assertRaises(SolverTimeout):
            self.query("repeat, fail.", 1, seconds=2)

        self.assertLess(time.monotonic() - started, 2 + MARGIN)
        self.assertEqual(children_of(os.getpid()), [])

    def test_a_cut_list_is_marked_incomplete(self):
        bridge, sols = self.query("(member(X, [1, 2]) ; repeat, fail).", 5, seconds=2)

        self.assertEqual([s["X"] for s in sols], [1, 2])
        self.assertFalse(bridge.complete)

    def test_a_finished_list_is_complete(self):
        bridge, sols = self.query("member(X, [1, 2]).", 5, seconds=30)

        self.assertEqual(len(sols), 2)
        self.assertTrue(bridge.complete)


class QueryAnswerTestCase(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        app = Flask(__name__)
        app.add_url_rule("/query", view_func=request_handler, methods=["POST"])
        cls.client = app.test_client()

    def post(self, **query):
        body = {
            "data": {
                "project": PROJECT,
                "rules": RULES,
                "query": {"solver": "z3", **query},
                "modelSelectedId": MODEL,
                "input": "vmos",
            }
        }
        # The legacy handler prints the whole model on each request.
        with contextlib.redirect_stdout(io.StringIO()):
            return self.client.post("/query", json=body)

    def test_a_timeout_answers_422_with_its_status(self):
        with mock.patch.object(Z3Bridge, "solve", side_effect=SolverTimeout(180)):
            response = self.post(operation="sat")

        self.assertEqual(response.status_code, 422)
        data = response.get_json()["data"]
        self.assertEqual(data["status"], "timeout")
        self.assertIn("180 s", data["error"])

    def test_a_cut_list_is_marked_incomplete(self):
        solve = Z3Bridge.solve

        def cut(bridge, model, n_sols):
            sols = solve(bridge, model, 1)
            bridge.complete = False
            return sols

        with mock.patch.object(Z3Bridge, "solve", cut):
            response = self.post(operation="nsolve", operation_n=3)

        self.assertEqual(response.status_code, 200, response.get_data(as_text=True)[:300])
        data = response.get_json()["data"]
        self.assertIs(data["complete"], False)
        self.assertEqual(data["status"], "timeout")
        self.assertIn("productLines", data["content"])

    def test_a_complete_answer_is_unchanged(self):
        response = self.post(operation="sat")

        self.assertEqual(response.status_code, 200)
        self.assertEqual(response.get_json()["data"], {"content": True})

    def test_too_many_solutions_are_refused_before_solving(self):
        with mock.patch.object(Z3Bridge, "solve") as solve:
            response = self.post(operation="nsolve", operation_n=1001)

        self.assertEqual(response.status_code, 400)
        self.assertIn("operation_n must be at most 1000", response.get_json()["data"]["error"])
        solve.assert_not_called()

    def test_the_size_of_the_project_bounds_the_solutions(self):
        with (
            mock.patch.object(solver_limits, "MAX_SOLUTIONS_BYTES", 10_000),
            mock.patch.object(Z3Bridge, "solve") as solve,
        ):
            response = self.post(operation="nsolve", operation_n=100)

        self.assertEqual(response.status_code, 400)
        self.assertIn("for this project", response.get_json()["data"]["error"])
        solve.assert_not_called()


class WorkerProcessGroupTestCase(unittest.TestCase):
    def test_what_a_killed_worker_left_is_stopped(self):
        spec = importlib.util.spec_from_file_location("gconf", ROOT_DIR / "gunicorn.conf.py")
        gconf = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(gconf)
        # A worker leading its process group (post_fork), with a solver child
        worker = subprocess.Popen(
            ["sh", "-c", "sleep 60 & echo $!; wait"],
            stdout=subprocess.PIPE,
            text=True,
            start_new_session=True,
        )
        solver_pid = int(worker.stdout.readline())
        # gunicorn's timeout: the worker is killed, its child is not
        worker.send_signal(signal.SIGKILL)
        worker.wait()
        self.assertTrue(Path(f"/proc/{solver_pid}").exists())

        gconf.child_exit(mock.MagicMock(), SimpleNamespace(pid=worker.pid))

        for _ in range(50):
            if not Path(f"/proc/{solver_pid}").exists() or "Z" in _state(solver_pid):
                break
            time.sleep(0.05)
        self.assertTrue(not Path(f"/proc/{solver_pid}").exists() or "Z" in _state(solver_pid))
        worker.stdout.close()

    @unittest.skipUnless(shutil.which("minizinc"), "minizinc is not installed here")
    def test_minizinc_and_its_solver_are_stopped_with_a_killed_worker(self):
        spec = importlib.util.spec_from_file_location("gconf", ROOT_DIR / "gunicorn.conf.py")
        gconf = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(gconf)
        with tempfile.NamedTemporaryFile("w", suffix=".mzn") as program:
            program.write(
                "array[1..14] of var 1..13: p;\n"
                "constraint forall(i, j in 1..14 where i < j)(p[i] != p[j]);\n"
                "solve satisfy;\n"
            )
            program.flush()
            worker = subprocess.Popen(
                ["sh", "-c", f"minizinc --solver gecode {program.name} > /dev/null & wait"],
                start_new_session=True,
            )
            deadline = time.monotonic() + 10
            while not _named("fzn-gecode") and time.monotonic() < deadline:
                time.sleep(0.1)
            self.assertTrue(_named("fzn-gecode"), "the solver did not start")
            worker.send_signal(signal.SIGKILL)
            worker.wait()

            gconf.child_exit(mock.MagicMock(), SimpleNamespace(pid=worker.pid))

            deadline = time.monotonic() + 5
            while _named("minizinc", "fzn-gecode") and time.monotonic() < deadline:
                time.sleep(0.1)
            self.assertEqual(_named("minizinc", "fzn-gecode"), [])


def _named(*names):
    """Live processes with one of these names."""
    found = []
    for stat in Path("/proc").glob("[0-9]*/stat"):
        try:
            text = stat.read_text()
        except OSError:
            continue
        name = text[text.index("(") + 1 : text.rindex(")")]
        if name in names and text.rsplit(")", 1)[1].split()[0] != "Z":
            found.append(name)
    return found


def _state(pid):
    try:
        return Path(f"/proc/{pid}/stat").read_text().rsplit(")", 1)[1].split()[0]
    except OSError:
        return "gone"


if __name__ == "__main__":
    unittest.main()
