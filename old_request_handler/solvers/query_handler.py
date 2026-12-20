import re
import uuid
import networkx as nx
import time
import sys
import json
from old_request_handler.utils.recursion_context import recursionlimit
from old_request_handler.variamos import query, model, rules
from old_request_handler.utils import enums, uuid_utils
from old_request_handler.utils import exceptions
from old_request_handler.solvers import solver_control
from old_request_handler.grammars import clif
from old_request_handler.generators import uvl_clif_generator, vmos_clif_generator
from solver_limits import Deadline

class QueryHandler:
    query_obj: query.Query
    controller: solver_control.SolverController | None
    clif_model: clif.Text
    clif_str: str
    translation_rules: rules.Rules | None

    def __init__(
        self,
        # model_obj: model.Model,
        query_obj: query.Query,
        input: enums.InputEnum,
        nx_graph: nx.DiGraph | None = None,
        # clif_model: clif.Text,
        translation_rules: rules.Rules | None = None,
        model_str: str | None = None,
        deadline: Deadline | None = None,
    ) -> None:
        # the query object is always the same
        self.query_obj = query_obj
        # Started with the request: the translation counts too (EV-123)
        self.deadline = deadline or Deadline()
        thread_time0 = time.thread_time_ns()
        ### Init should depend on the input type
        match input:
            case enums.InputEnum.vmos:
                self.nx_graph = nx_graph
                self.translation_rules = translation_rules
                # Construct the AST from the graph and the translation rules
                clif_gen = vmos_clif_generator.VMosCLIFGenerator(
                    rule_set=translation_rules,
                    variamos_graph=nx_graph,
                )
                with recursionlimit(1000000):
                    sys.setrecursionlimit(10000000)
                    self.clif_str = clif_gen.generate_logic_model()
                thread_time1 = time.thread_time_ns()
                clif_model = self.create_clif_ast(
                    # rules=translation_rules, graph=nx_graph
                )
                thread_time2 = time.thread_time_ns()
            case enums.InputEnum.uvl:
                self.model_str = model_str
                # Construct the AST from the UVL model
                clif_gen = uvl_clif_generator.UvlCLIFGenerator(
                    model_str=model_str
                )
                with recursionlimit(10000000):
                    sys.setrecursionlimit(100000000)
                    self.clif_str = f"(model {clif_gen.generate_logic_model()[0]} )"
                thread_time1 = time.thread_time_ns()
                clif_model = self.create_clif_ast()
                thread_time2 = time.thread_time_ns()
            case _:
                raise exceptions.QueryException("Unknown input type")
        # take the time to build the model
        self.clif_gen_time = thread_time1 - thread_time0
        self.clif_ast_time = thread_time2 - thread_time1
        # build the controller (get_model only needs the CLIF text)
        self.controller = None
        if self.query_obj.operation != query.OperationEnum.get_model:
            self.controller = solver_control.SolverController(
                target_lang=query_obj.solver,
                clif_model=clif_model,
                # vmos_model=model_obj,
                vmos_graph=nx_graph,
                translation_rules=translation_rules,
                deadline=self.deadline,
            )

    @property
    def complete(self) -> bool:
        """False when the time limit cut the answer (partial list, optimum not
        proven)."""
        return self.controller is None or self.controller.complete

    def create_clif_ast(self, 
        #rules: rules.Rules, graph: nx.DiGraph
    ):
        # clif_gen = vmos_clif_generator.VMosCLIFGenerator(
        #     rule_set=rules,
        #     # variamos_model=vmos_model,
        #     variamos_graph=graph,
        # )
        # self.clif_str = clif_gen.generate_logic_model()
        print(self.clif_str)
        clif_mm = clif.clif_meta_model(debug=False)
        print(sys.getrecursionlimit())
        sys.setrecursionlimit(10000000)
        print(sys.getrecursionlimit())
        print("---> self.clif_str", self.clif_str)
        clif_model: clif.Text = clif_mm.model_from_str(self.clif_str)
        return clif_model

    def is_dry(self):
        return (
            self.query_obj.operation == query.OperationEnum.sat
            or self.query_obj.operation == query.OperationEnum.get_model
            or self.query_obj.operation == query.OperationEnum.get_code
        )

    def run_query(self):
    # def run_query(self, project_json, idx, feature_model):
        # there can either be iteration or not
        if (i_spec := self.query_obj.iterate_over) is not None:
            # This branch implies that we need to handle the iterative
            # execution of the solver
            # TODO: Check for empty iteration spec
            # TODO: Figure out how to connect deeply to the solver
            # TODO: Make sure we are covering the different cases of how the
            # vars are constructed
            return self.controller.run_iteration_operation(
                iteration_spec=i_spec
            )
        # If not handle the operation to be executed
        # Pydantic lets us assume all the other types are ok
        else:
            match self.query_obj.operation:
                case query.OperationEnum.sat:
                    return self.controller.sat()
                case query.OperationEnum.solve:
                    # FIXME: We do not yet handle multiple product lines
                    # FIXME: We have a problem handling model updates now...
                    # self.controller.update_model(
                    #     fm=feature_model,
                    #     rules=self.translation_rules,
                    #     result=self.controller.solve_one(),
                    # )
                    # project_json["productLines"][0]["domainEngineering"][
                    #     "models"
                    # ][idx] = json.loads(feature_model.json(by_alias=True))
                    # return project_json
                    return self.controller.solve_one()
                case query.OperationEnum.nsolve:
                    return self.controller.solve_n(self.query_obj.operation_n)
                case query.OperationEnum.get_model:
                    return self.pretty_model()
                case query.OperationEnum.get_code:
                    return self.controller.get_code()
                case query.OperationEnum.optimize:
                    self.check_optimization_target()
                    if self.query_obj.optimization_direction not in [
                        query.OptimizationDirectionEnum.min,
                        query.OptimizationDirectionEnum.max,
                    ]:
                        raise exceptions.QueryException(
                            "Invalid optimization target specified"
                        )
                    optim_result = self.controller.optimize(
                        objective=self.query_obj.optimization_target,
                        direction=self.query_obj.optimization_direction,
                    )
                    return optim_result

    def check_optimization_target(self):
        """Refuse a target that is not a variable declared by the model.

        The SWI-Prolog and MiniZinc bridges write the target as it is into the
        program they run: anything else than a variable name would change that
        program (RSO-49, RSO-58). This check runs before any bridge, for every
        solver.
        """
        target = self.query_obj.optimization_target
        if target is None or target == "":
            raise exceptions.InvalidQueryException(
                "optimization_target is required for the optimize operation"
            )
        if target not in self.controller.variable_names:
            raise exceptions.InvalidQueryException(
                "optimization_target must be the name of a variable of the "
                "model (UUID_ followed by the id of an element or attribute)"
            )

    def pretty_model(self):
        regex = re.compile(r"(UUID(?:_[a-f0-9]+){5})")
        result_str = self.clif_str[:]
        for occ in re.findall(regex, self.clif_str):
            occ_clean: str = occ.replace("UUID_", "")
            uuid_str = uuid_utils.to_uuid_from_underscore(occ_clean)
            found = True
            try:
                element: model.Element = self.nx_graph.nodes.data("element")[
                    uuid_str
                ]
                result_str = result_str.replace(occ, element.name)
            except KeyError:
                found = False
            if not found:
                for _, elem in list(self.nx_graph.nodes.data("element")):
                    for prop in elem.properties:
                        if prop["custom"]:
                            if uuid.UUID(prop["id"]) == uuid_str:
                                print(
                                    "Replacing ",
                                    occ,
                                    " with ",
                                    elem.name + "::" + prop["name"],
                                )
                                result_str = result_str.replace(
                                    occ, elem.name + "::" + prop["name"]
                                )
        print(result_str)
        return result_str
    
    def get_statistics(self):
        # Measures that the operation did not produce are None: get_model has
        # no controller, get_code never runs the solver.
        controller = self.controller
        stats = {
            "clif_gen_time": self.clif_gen_time,
            "clif_ast_time": self.clif_ast_time,
            "bridge_solve_time": getattr(controller, "bridge_solve_time", None),
            "code_gen_time": getattr(controller, "code_gen_time", None),
            "generic_csp_model_time": getattr(controller, "generic_csp_time", None),
            "concrete_csp_model_time": getattr(controller, "constraint_model_time", None),
            "n_constraints": getattr(controller, "n_constraints", None),
            "n_features": getattr(controller, "n_features", None),
        }
        print(json.dumps(stats, indent=4))
        return stats
