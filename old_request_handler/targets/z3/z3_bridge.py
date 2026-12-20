from dataclasses import dataclass, field
import time
import z3

from old_request_handler.targets.z3.z3_model import Z3Model
from old_request_handler.variamos import query
from solver_limits import Deadline, SolverTimeout


@dataclass
class Z3Bridge:
    # Shared by every solver call of the request (EV-123)
    deadline: Deadline = field(default_factory=Deadline)
    # False when the time limit cut a list of solutions or an optimization
    complete: bool = True

    def translate(self, model: Z3Model):
        raise NotImplementedError("Z3 does not generate a program to return")

    def solve(self, model: Z3Model, n_sols: int = 1):
        thread_time0 = time.thread_time_ns()
        s = z3.Solver()
        s.add(model.constraints)
        thread_time1 = time.thread_time_ns()
        self.code_gen_time = thread_time1 - thread_time0
        sols, self.complete = run_iterative_solve(s, model, n_sols, self.deadline)
        thread_time2 = time.thread_time_ns()
        self.bridge_solve_time = thread_time2 - thread_time1
        return sols

    def optimize(
        self,
        model: Z3Model,
        objective: str,
        direction: query.OptimizationDirectionEnum,
        n_sols=1,
    ):
        thread_time0 = time.thread_time_ns()
        if objective not in model.var_decls:
            raise Exception("Objective not in model")
        obj_var = model.var_decls[objective]
        o = z3.Optimize()
        o.add(model.constraints)
        thread_time1 = time.thread_time_ns()
        self.code_gen_time = thread_time1 - thread_time0
        if direction == query.OptimizationDirectionEnum.min:
            o.minimize(obj_var)
        else:
            o.maximize(obj_var)
        sols, self.complete = run_iterative_solve(o, model, n_sols, self.deadline)
        thread_time2 = time.thread_time_ns()
        self.bridge_solve_time = thread_time2 - thread_time1
        return sols


def run_iterative_solve(
    s: z3.Solver | z3.Optimize, model: Z3Model, n_sols, deadline: Deadline
) -> tuple[list[dict], bool]:
    """Up to n_sols solutions, and whether the list is complete.

    Each check of Z3 gets the time left to the request: a check that does not
    end (RSO-30, a sum of cubes) stops at the deadline. A partial list is
    returned as incomplete; no solution at all raises SolverTimeout.
    """
    sols: list[dict] = []
    all_smt_gen = all_smt(s, model.var_decls.values(), deadline)
    while len(sols) < n_sols:
        try:
            result = next(all_smt_gen)
        except StopIteration:
            break
        except SolverTimeout:
            if not sols:
                raise
            return sols, False
        sols.append(
            {
                var_name: result[var]
                for var_name, var in model.var_decls.items()
            }
        )
    return sols, True


def _check(s: z3.Solver | z3.Optimize, deadline: Deadline):
    """s.check(), stopped by Z3 itself when the deadline passes."""
    s.set("timeout", deadline.require_ms())
    result = s.check()
    if result == z3.unknown:
        reason = s.reason_unknown()
        if deadline.expired() or "timeout" in reason or "cancel" in reason:
            raise SolverTimeout(deadline.seconds)
    return result


def all_smt(s: z3.Solver | z3.Optimize, initial_terms, deadline: Deadline):
    def block_term(s, m, t):
        s.add(t != m.eval(t, model_completion=True))

    def fix_term(s, m, t):
        s.add(t == m.eval(t, model_completion=True))

    def all_smt_rec(terms):
        if z3.sat == _check(s, deadline):
            m = s.model()
            yield m
            for i in range(len(terms)):
                s.push()
                block_term(s, m, terms[i])
                for j in range(i):
                    fix_term(s, m, terms[j])
                yield from all_smt_rec(terms[i:])
                s.pop()
        else:
            return

    yield from all_smt_rec(list(initial_terms))
