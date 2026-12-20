import typing
import time
import networkx as nx
from old_request_handler.grammars.clif import Text
from old_request_handler.targets.solver_model import SolverModel
from old_request_handler.targets.minzinc.minizinc_bridge import MiniZincBridge
from old_request_handler.targets.minzinc.minizinc_model import MZNModel
from old_request_handler.targets.swi.prolog_bridge import SWIBridge
from old_request_handler.targets.swi.swi_model import SWIModel
from old_request_handler.targets.z3.z3_bridge import Z3Bridge
from old_request_handler.targets.z3.z3_model import Z3Model
from old_request_handler.utils.enums import TargetLang
from old_request_handler.utils import exceptions
from old_request_handler.utils import uuid_utils
from old_request_handler.variamos import query, model, rules
from old_request_handler.solvers import results
from solver_limits import Deadline


class SolverController:
    """A class defining a unified control mechanism for the solvers.

    Attributes:
        target_lang (str):
    """

    constraint_model: SolverModel | Z3Model | SWIModel | MZNModel
    result_function: typing.Callable[..., results.Result]

    def __init__(
        self,
        target_lang,
        clif_model: Text,
        # vmos_model: model.Model,
        vmos_graph: nx.DiGraph,
        translation_rules: rules.Rules,
        deadline: Deadline | None = None,
    ) -> None:
        # Time left to the request, shared by every solver call (EV-123)
        deadline = deadline or Deadline()
        # False once the time limit cut a list of solutions or an optimization
        self.complete = True
        # self.vmos_model = vmos_model
        self.vmos_graph = vmos_graph
        self.translation_rules = translation_rules
        self.target_lang = target_lang
        # Set by the bridge once it generates or runs a program. An operation
        # that never reaches the solver (get_code) reports them as None.
        self.code_gen_time = None
        self.bridge_solve_time = None
        thread_time0 = time.thread_time_ns()
        generic_csp = SolverModel.from_clif_text(clif_model)
        thread_time1 = time.thread_time_ns()
        self.generic_csp_time = thread_time1 - thread_time0
        match target_lang:
            case TargetLang.minizinc:
                thread_time2 = time.thread_time_ns()
                self.constraint_model = MZNModel.from_gen_csp(generic_csp)
                thread_time3 = time.thread_time_ns()
                self.constraint_model_time = thread_time3 - thread_time2
                self.bridge = MiniZincBridge(deadline=deadline)
                self.result_function = results.Result.from_minizinc_output
            case TargetLang.swi:
                thread_time2 = time.thread_time_ns()
                self.constraint_model = SWIModel.from_gen_csp(generic_csp)
                thread_time3 = time.thread_time_ns()
                self.constraint_model_time = thread_time3 - thread_time2
                self.bridge = SWIBridge(deadline=deadline)
                self.result_function = results.Result.from_swi_output
            case TargetLang.z3:
                thread_time2 = time.thread_time_ns()
                # generic_csp = SolverModel.from_clif_text(clif_model)
                self.constraint_model = Z3Model.from_gen_csp(generic_csp)
                thread_time3 = time.thread_time_ns()
                self.constraint_model_time = thread_time3 - thread_time2
                self.bridge = Z3Bridge(deadline=deadline)
                self.result_function = results.Result.from_z3_output
            case _:
                raise TypeError("Language unsupported")
        # Names of the variables the translation declared, the same for every
        # solver: the only values a query may name.
        self.variable_names = frozenset(generic_csp.var_decls.keys())
        self.n_features = len(generic_csp.var_decls.keys())
        self.n_constraints = len(generic_csp.constraints)

    def _run_fixed_sat(
        self, elem_sel: query.ModelSelectorSpec, iter_results: list, var_id: str
    ):
        self.constraint_model.fix_variable(
            variable=var_id,
            # We ignore to supress none warning since we have its presence
            # guaranteed
            value=elem_sel.with_value,  # pyright: ignore
        )
        # We will be adding the results to the list
        # these will be tuples of the form (var_id, sat_result)
        iter_results.append((var_id, self.sat()))
        self.constraint_model.reset_fix(variable=var_id)

    def _run_element_iteration(self, elem_sel: query.ModelSelectorSpec):
        # Find all matching elements and iterate over them
        iter_results = []
        # TODO: Find a solution for the type error
        # PS the type inference for networkx is wrong!
        for selected_element in (
            typing.cast(model.Element, e[1])
            for e in self.vmos_graph.nodes.data("element")
            if e[1].type in elem_sel.object_type
        ):
            # for selected_element in filter(
            #     lambda elem: elem.type in elem_sel.object_type,
            #     # Iterate over the nodes in the graph
            #     # self.vmos_model.elements
            #     (self.vmos_graph.nodes.data("element")),
            # ):
            var_id = "UUID_" + uuid_utils.to_underscore_from_uuid(selected_element.id)
            self._run_fixed_sat(elem_sel, iter_results, var_id)
        return iter_results

    # TODO: Refactor to avoid duplication of code
    def _run_relationship_element_iteration(self, elem_sel: query.ModelSelectorSpec):
        iter_results = []
        # If there is a lookup rule for the type
        # use it
        if "type" in (schema := self.translation_rules.relation_property_schema):
            # use the lookup schema to determine how to access it from the
            # properties
            type_schema = schema["type"]
            idx, key = type_schema.index, type_schema.key
            try:
                # loop over the relationships to get the elements to iterate
                # over, making sure to only consider those that have
                # properties to access
                # We are refactoring this to iterate over the nx graph instead of
                # the model to operate on a single structure
                for rel in (
                    typing.cast(model.Relationship, r[2])
                    for r in self.vmos_graph.edges.data("relation")
                    if len(r[2].properties) > 0
                ):
                    # for rel in filter(
                    #     lambda r: len(r.properties) > 0,
                    #     self.vmos_model.relationships,
                    # ):
                    relationship_type = rel.properties[idx][key]
                    if relationship_type in elem_sel.object_type:
                        element_id = "UUID_" + uuid_utils.to_underscore_from_uuid(
                            # We'll assume that the relation connections are
                            # in fact present
                            rel.target_id  # pyright: ignore
                            if elem_sel.relationship_element == "target"
                            else rel.source_id  # pyright: ignore
                        )
                        self._run_fixed_sat(elem_sel, iter_results, var_id=element_id)
            # FIXME: Make sure we handle these cases correctly
            except IndexError:
                raise IndexError
            except KeyError:
                raise KeyError
        else:
            # TODO: Refactor this to avoid duplication
            # TODO: improve the typing characteristics here as well
            for rel in (
                typing.cast(model.Relationship, r[2])
                for r in self.vmos_graph.edges.data("relation")
            ):
                # for rel in self.vmos_model.relationships:
                relationship_type = rel.type
                if relationship_type in elem_sel.object_type:
                    element_id = "UUID_" + uuid_utils.to_underscore_from_uuid(
                        # We'll assume that the relation connections are
                        # in fact present
                        rel.target_id  # pyright: ignore
                        if elem_sel.relationship_element == "target"
                        else rel.source_id  # pyright: ignore
                    )
                    self._run_fixed_sat(elem_sel, iter_results, var_id=element_id)
        return iter_results

    def _run_reified_element_iteration(self, elem_sel: query.ModelSelectorSpec):
        # Iterate only over the elements that reify relations
        # First check if there is schema to determine the type from a
        # property
        iter_results = []
        if "type" in (
            schema := self.translation_rules.relation_reification_property_schema
        ):
            type_schema = schema["type"]
            idx, key = type_schema.index, type_schema.key
            try:
                # Do a complex filter for only the reified elements that
                # are of a reifying type and that have the right property
                # derived type for the iteration selector
                # Here we refactor to remove the filter and use a generator
                for reif in (
                    typing.cast(model.Element, e[1])
                    for e in self.vmos_graph.nodes("element")
                    if e[1].type in self.translation_rules.relation_reification_types
                    and e[1].properties[idx][key] in elem_sel.object_type
                ):
                    # for reif in filter(
                    #     lambda elem: elem.type
                    #     in self.translation_rules.relation_reification_types
                    #     and elem.properties[idx][key] in elem_sel.object_type,
                    #     self.vmos_model.elements,
                    # ):
                    # Now we must loop over the elements that go either in or
                    # out depending on whether we are looking at sources or
                    # targets
                    edges = list(
                        self.vmos_graph.out_edges(reif.id)
                        if elem_sel.relationship_element == "target"
                        else self.vmos_graph.in_edges(reif.id)
                    )
                    tuple_idx = 1 if elem_sel.relationship_element == "target" else 0
                    node_uuids: list[str] = [
                        "UUID_"
                        + uuid_utils.to_underscore_from_uuid(
                            edge_tuple[tuple_idx]
                        )  # pyright: ignore
                        for edge_tuple in edges
                    ]
                    for id in node_uuids:
                        self._run_fixed_sat(elem_sel, iter_results, var_id=id)
            # FIXME: Make sure we handle these cases correctly but they should
            # not happen in principle
            except IndexError:
                raise IndexError
            except KeyError:
                raise KeyError
        else:
            # We perform the same refactor as above to handle the less complex
            # case without as complex a condition and without the attribute lookup
            # TODO: Fix Line length and consolidate with above portion
            for reif in (
                typing.cast(model.Element, e[1])
                for e in self.vmos_graph.nodes.data("element")
                if e[1].type in self.translation_rules.relation_reification_types
                and e[1].type in elem_sel.object_type
            ):
                # for reif in filter(
                #     lambda elem: elem.type
                #     in self.translation_rules.relation_reification_types
                #     and elem.type in elem_sel.object_type,
                #     self.vmos_model.elements,
                # ):
                # Now we must loop over the elements that go either in or
                # out depending on whether we are looking at sources or
                # targets
                edges = list(
                    self.vmos_graph.out_edges(reif.id)
                    if elem_sel.relationship_element == "target"
                    else self.vmos_graph.in_edges(reif.id)
                )
                tuple_idx = 1 if elem_sel.relationship_element == "target" else 0
                node_uuids: list[str] = [
                    "UUID_"
                    + uuid_utils.to_underscore_from_uuid(edge_tuple[tuple_idx])  # type: ignore
                    for edge_tuple in edges
                ]
                for id in node_uuids:
                    self._run_fixed_sat(elem_sel, iter_results, var_id=id)
        return iter_results

    def run_iteration_operation(self, iteration_spec: query.IterationSpec):
        iteration_result = []
        for elem_sel in iteration_spec:
            if elem_sel.with_value is None:
                raise exceptions.QueryException("Missing iteration value")
            match elem_sel.model_object:
                case query.ModelObjectEnum.element:
                    iteration_result.extend(self._run_element_iteration(elem_sel))
                case query.ModelObjectEnum.relationship:
                    # TODO: Implement this
                    raise NotImplementedError
                case query.ModelObjectEnum.relationship_element:
                    iteration_result.extend(
                        self._run_relationship_element_iteration(elem_sel)
                    )
                case query.ModelObjectEnum.reified:
                    iteration_result.extend(
                        self._run_reified_element_iteration(elem_sel)
                    )
        return iteration_result

    def set_iteration_variable_fix(self, value):
        pass

    # For now we will work under the assumption that the value is an integer
    def sat_with_value(self, variable: str, value: int):
        self.constraint_model.fix_variable(variable, value)
        return self.sat()

    # Refactor to return a result in alignment with the rest of the api
    def sat(self) -> bool:
        # try:
        result = self.solve_one()
        return result.status == results.StatusEnum.SATISFIED
        # except exceptions.SolverException:
        #     return False

    def solve_one(self):
        return self.solve_n(1)

    def solve_n(self, n_sols):
        # Maybe improve the api to make the typecheck pass
        solution = self.bridge.solve(self.constraint_model, n_sols)
        self.code_gen_time = self.bridge.code_gen_time
        self.bridge_solve_time = self.bridge.bridge_solve_time
        self.complete = self.complete and self.bridge.complete
        return self.result_function(solution)

    def optimize(self, objective: str, direction: query.OptimizationDirectionEnum):
        # transform the result
        solution = self.bridge.optimize(self.constraint_model, objective, direction)
        self.code_gen_time = self.bridge.code_gen_time
        self.bridge_solve_time = self.bridge.bridge_solve_time
        self.complete = self.complete and self.bridge.complete
        result = self.result_function(solution)
        return result

    def update_model(self, fm, rules, result):
        self.bridge.update_model(fm, rules, result)

    def get_code(self):
        """Performs a translation to the target but does not actually do the
        solving"""
        code = self.bridge.translate(self.constraint_model)
        self.code_gen_time = getattr(self.bridge, "code_gen_time", None)
        return code

    # def do_query(self, query: Query):
    #     if query.n_sols > 0:
    #         result = self.solve(query.n_sols)
    #         query.v_to_bind[query.sol_var] = result
