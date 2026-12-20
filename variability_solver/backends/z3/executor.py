import z3

from solver_limits import Deadline, SolverTimeout

from ...result import Result, SATResult, SolveResult


def _check(solver_model: z3.Solver, deadline: Deadline):
    """solver_model.check(), stopped by Z3 when the deadline passes (EV-123)."""
    solver_model.set("timeout", deadline.require_ms())
    satisfiable = solver_model.check()
    if satisfiable == z3.unknown:
        reason = solver_model.reason_unknown()
        if deadline.expired() or "timeout" in reason or "cancel" in reason:
            raise SolverTimeout(deadline.seconds)
        raise RuntimeError("Solver returned unknown")
    return satisfiable


class Z3Executor:
    def __init__(self, deadline: Deadline | None = None) -> None:
        self.deadline = deadline or Deadline()

    def check_satisfiability(self, solver_model: z3.Solver) -> Result:
        satisfiable = _check(solver_model, self.deadline)
        return SATResult(satisfiable=satisfiable == z3.sat)

    def solve(self, solver_model: z3.Solver, limit: int, variable_names: dict[str, str]) -> Result:
        if limit > 1:
            raise NotImplementedError("Multiple solutions are not supported yet")
        satisfiable = _check(solver_model, self.deadline)
        if satisfiable == z3.sat:
            solver_solution = solver_model.model()
            solution = self._solution_from_model(solver_solution, variable_names)
            return SolveResult(solutions=[solution])
        return SolveResult(solutions=[])

    def _solution_from_model(
        self, model: z3.ModelRef, variable_names: dict[str, str]
    ) -> dict[str, object]:
        solution = {}
        for d in model.decls():
            value = model[d]
            match value:
                case z3.BoolRef():
                    solution[variable_names[d.name()]] = z3.is_true(value)
                case z3.IntNumRef():
                    solution[variable_names[d.name()]] = value.as_long()
                case _:
                    raise ValueError(f"Unsupported Z3 type in solution: {type(value)}")
        return solution
