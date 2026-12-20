from dataclasses import dataclass, field
from datetime import timedelta
import time
from minizinc import Instance, Model, Solver, Status
from old_request_handler.targets.minzinc.minizinc_model import MZNModel
from old_request_handler.targets.solver_model import SolverModel
from old_request_handler.utils.exceptions import SolverException
from old_request_handler.variamos import rules as rls
from old_request_handler.variamos import model as mdl
from old_request_handler.variamos import query
from solver_limits import Deadline, SolverTimeout


def run_with_time_limit(
    instance: Instance, deadline: Deadline, n_sols, optimizing: bool = False
):
    """Solve with --time-limit set to the time left to the request.

    Returns the result and whether it is complete. MiniZinc stops its solver
    at the limit (EV-123): no solution by then raises SolverTimeout; some
    solutions, or a solution not proven optimal, are an incomplete answer.
    """
    time_limit = timedelta(milliseconds=deadline.require_ms())
    result = instance.solve(nr_solutions=n_sols, time_limit=time_limit)
    status = result.status
    if status == Status.UNKNOWN:
        raise SolverTimeout(deadline.seconds)
    if status == Status.SATISFIED:
        # Gecode proves an optimum (OPTIMAL_SOLUTION) or lists every solution
        # (ALL_SOLUTIONS) when it ends by itself; SATISFIED with fewer
        # solutions than asked means it was stopped.
        wanted = 1 if n_sols is None else n_sols
        return result, len(result) >= wanted and not optimizing
    return result, True


@dataclass
class MiniZincBridge:
    """
    This class is a bridge between the MiniZinc application and the rest of the
    application. It is used for running queries and solving models. It allows 
    for both optimization and satisfaction problems, though is limited to single
    solutions for optimization problems.
    """

    # Shared by every solver call of the request (EV-123)
    deadline: Deadline = field(default_factory=Deadline)
    # False when the time limit cut a list of solutions or an optimization
    complete: bool = True

    def translate(self, model: MZNModel):
        thread_time0 = time.thread_time_ns()
        constraints = model.generate_program()
        thread_time1 = time.thread_time_ns()
        self.code_gen_time = thread_time1 - thread_time0
        return "\n".join(constraints)

    def solve(self, model: SolverModel, n_sols: int = 1):
        thread_time0 = time.thread_time_ns()
        if not isinstance(model, MZNModel):
            raise TypeError("Must be a mzn model")
        constraints = model.generate_program()
        thread_time1 = time.thread_time_ns()
        self.code_gen_time = thread_time1 - thread_time0
        # print(constraints)
        gecode = Solver.lookup("gecode")
        mzn_model = Model()
        mzn_model.add_string("\n".join(constraints) + "\n" + "solve satisfy;")
        print("\n".join(constraints) + "\n" + "solve satisfy;")
        instance = Instance(gecode, mzn_model)
        result, self.complete = run_with_time_limit(instance, self.deadline, n_sols)
        # if not result.status.has_solution():
        #     raise SolverException("CLIF/MZN - Model is UNSAT")
        thread_time2 = time.thread_time_ns()
        self.bridge_solve_time = thread_time2 - thread_time1
        return result

    def optimize(
        self,
        model: SolverModel,
        objective: str,
        direction: query.OptimizationDirectionEnum,
        n_sols: int = 1,
    ):
        thread_time0 = time.thread_time_ns()
        if not isinstance(model, MZNModel):
            raise TypeError("Must be a mzn model")
        constraints = model.generate_program()
        thread_time1 = time.thread_time_ns()
        self.code_gen_time = thread_time1 - thread_time0
        gecode = Solver.lookup("gecode")
        mzn_model = Model()
        direction_str = (
            "minimize"
            if direction == query.OptimizationDirectionEnum.min
            else "maximize"
        )
        mzn_model.add_string(
            "\n".join(constraints)
            + "\n"
            + f"solve {direction_str} {objective};"
        )
        print(
            "\n".join(constraints)
            + "\n"
            + f"solve {direction_str} {objective};"
        )
        instance = Instance(gecode, mzn_model)
        # We don't yet have support for multiple optimal solutions
        # We need to pass None if we have a single solution
        # and the number of solutions if we have multiple solutions
        n_sol_arg = None if n_sols == 1 else n_sols
        result, self.complete = run_with_time_limit(
            instance, self.deadline, n_sol_arg, optimizing=True
        )
        # We won't except out if there solution is not found
        # if not result.status.has_solution():
        #     raise SolverException("CLIF/MZN - Model is UNSAT")
        thread_time2 = time.thread_time_ns()
        self.bridge_solve_time = thread_time2 - thread_time1
        return result

    def update_model(self, model: mdl.Model, rules: rls.Rules, result):
        for e in model.elements:
            if e.type in rules.element_types and e.properties[1][
                "value"
            ] not in [
                "Selected",
                "Unselected",
            ]:  # noqa
                e.properties[1]["value"] = (
                    "SelectedForced"
                    if result[0, "UUID_" + str(e.id).replace("-", "_")] == 1
                    else "UnselectedForced"
                )
