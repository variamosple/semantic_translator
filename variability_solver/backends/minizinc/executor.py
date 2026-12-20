from datetime import timedelta

import minizinc

from solver_limits import Deadline, SolverTimeout

from ...result import Result, SATResult, SolveResult


class MinizincExecutor:
    def __init__(self, deadline: Deadline | None = None) -> None:
        self.deadline = deadline or Deadline()

    def _solve(self, instance: minizinc.Instance, **kwargs) -> minizinc.Result:
        """instance.solve with --time-limit set to the time left (EV-123)."""
        time_limit = timedelta(milliseconds=self.deadline.require_ms())
        result = instance.solve(time_limit=time_limit, **kwargs)
        if result.status == minizinc.Status.UNKNOWN:
            raise SolverTimeout(self.deadline.seconds)
        return result

    def check_satisfiability(self, solver_name: str, model_str: str) -> Result:
        solver = minizinc.Solver.lookup(solver_name)
        model = minizinc.Model()
        model.add_string(model_str)
        model.add_string("solve satisfy;")
        instance = minizinc.Instance(solver, model)
        result = self._solve(instance)
        match result.status:
            case minizinc.Status.SATISFIED:
                return SATResult(satisfiable=True)
            case minizinc.Status.UNSATISFIABLE:
                return SATResult(satisfiable=False)
            case _:
                raise RuntimeError(f"Unexpected status: {result.status}")

    def solve(
        self,
        solver_name: str,
        model_str: str,
        limit: int,
        variable_names: dict[str, str],
    ) -> Result:
        solver = minizinc.Solver.lookup(solver_name)
        model = minizinc.Model()
        model.add_string(model_str)
        model.add_string("solve satisfy;")
        instance = minizinc.Instance(solver, model)
        result = self._solve(instance, nr_solutions=limit)
        match result.status:
            case minizinc.Status.SATISFIED | minizinc.Status.ALL_SOLUTIONS:
                return SolveResult(
                    solutions=self._convert_solutions(result, variable_names),
                )
            case minizinc.Status.UNSATISFIABLE:
                return SolveResult(solutions=[])
            case _:
                raise RuntimeError(f"Unexpected status: {result.status}")

    def _convert_solutions(
        self, result: minizinc.Result, variable_names: dict[str, str]
    ) -> list[dict[str, object]]:
        return [
            {
                variable_names[var_name]: result[solution_idx, var_name]
                for var_name in variable_names
            }
            for solution_idx in range(len(result))
        ]
