"""/query only optimizes a variable that the translated model declares.

The SWI-Prolog and MiniZinc bridges write the optimization target as it is into
the program they run. A target that closes the labeling call could add any
Prolog goal, shell commands included (RSO-49); with MiniZinc it lengthens the
program (RSO-58). QueryHandler now refuses, with 400 and before any bridge, a
target that is not a variable of the model, for every solver.
"""

import contextlib
import copy
import io
import shutil
import unittest
from unittest import mock

from flask import Flask

from old_request_handler.request_handler import request_handler
from old_request_handler.targets.minzinc.minizinc_bridge import MiniZincBridge
from old_request_handler.targets.swi.prolog_bridge import SWIBridge
from old_request_handler.targets.z3.z3_bridge import Z3Bridge
from tests.test_query_statistics import MODEL, PROJECT, ROOT, RULES, feature

FREE = "55555555-5555-4555-8555-555555555555"
SOLVERS = ("swi", "minizinc", "z3")
BRIDGES = {"swi": SWIBridge, "minizinc": MiniZincBridge, "z3": Z3Bridge}


def variable(element_id):
    return "UUID_" + element_id.replace("-", "_")


ROOT_VAR = variable(ROOT)
FREE_VAR = variable(FREE)

# Root and Leaf are always selected; Free is optional, so min and max differ.
OPTIONAL_PROJECT = copy.deepcopy(PROJECT)
OPTIONAL_PROJECT["productLines"][0]["domainEngineering"]["models"][0]["elements"].append(
    feature(FREE, "ConcreteFeature", "Free")
)

INVALID_TARGETS = {
    "prolog goal": f"{ROOT_VAR})],[{ROOT_VAR}]),shell('id'),labeling([min({ROOT_VAR}",
    "prolog goal without variable": "0)],[]),shell('id'),labeling([min(0",
    "minizinc statement": f"{FREE_VAR}; constraint false",
    "minizinc include": f'{FREE_VAR};\ninclude "/etc/hostname"',
    "expression": f"{FREE_VAR} + {ROOT_VAR}",
    "unknown variable": variable("66666666-6666-4666-8666-666666666666"),
    "variable with a space": f" {FREE_VAR}",
    "empty": "",
}

AVAILABLE = {
    "swi": shutil.which("swipl") is not None,
    "minizinc": shutil.which("minizinc") is not None,
    "z3": True,
}


class OptimizationTargetTestCase(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        app = Flask(__name__)
        app.add_url_rule("/query", view_func=request_handler, methods=["POST"])
        cls.client = app.test_client()

    def optimize(self, solver, direction, **target):
        query = {"solver": solver, "operation": "optimize", "optimization_direction": direction}
        query.update(target)
        body = {
            "data": {
                "project": OPTIONAL_PROJECT,
                "rules": RULES,
                "query": query,
                "modelSelectedId": MODEL,
                "input": "vmos",
            }
        }
        # The legacy handler prints the whole model on each request.
        with contextlib.redirect_stdout(io.StringIO()):
            return self.client.post("/query", json=body)

    def assert_refused(self, solver, **target):
        with mock.patch.object(BRIDGES[solver], "optimize") as bridge:
            response = self.optimize(solver, "min", **target)
        self.assertEqual(response.status_code, 400, response.get_data(as_text=True)[:300])
        self.assertIn("optimization_target", response.get_json()["data"]["error"])
        bridge.assert_not_called()

    def test_a_target_that_is_not_a_model_variable_is_refused(self):
        for solver in SOLVERS:
            for name, target in INVALID_TARGETS.items():
                with self.subTest(solver=solver, target=name):
                    self.assert_refused(solver, optimization_target=target)

    def test_a_missing_target_is_refused(self):
        for solver in SOLVERS:
            with self.subTest(solver=solver):
                self.assert_refused(solver)

    def test_the_refusal_does_not_echo_the_target(self):
        target = INVALID_TARGETS["prolog goal"]
        response = self.optimize("swi", "min", optimization_target=target)

        self.assertNotIn("shell", response.get_data(as_text=True))

    def test_a_model_variable_is_still_optimized(self):
        expected = {"min": "UnselectedForced", "max": "SelectedForced"}
        for solver in SOLVERS:
            for direction, value in expected.items():
                with self.subTest(solver=solver, direction=direction):
                    if not AVAILABLE[solver]:
                        self.skipTest(f"{solver} is not installed here")
                    response = self.optimize(solver, direction, optimization_target=FREE_VAR)

                    self.assertEqual(response.status_code, 200, response.get_data(as_text=True))
                    elements = response.get_json()["data"]["content"]["productLines"][0][
                        "domainEngineering"
                    ]["models"][0]["elements"]
                    selected = {e["name"]: e["properties"][0]["value"] for e in elements}
                    self.assertEqual(selected["Root"], "SelectedForced")
                    self.assertEqual(selected["Free"], value)


if __name__ == "__main__":
    unittest.main()
