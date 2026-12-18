class SemanticException(Exception):
    pass


class QueryException(Exception):
    pass


class SolverException(Exception):
    pass


class InvalidModelException(Exception):
    """The model sent by the user cannot be translated as it is written.

    Its message is meant for the user: the handler answers 400 with it.
    """


class InvalidQueryException(Exception):
    """A field of the query sent by the user is not valid for its model.

    Its message names the field and is meant for the user: the handler answers
    400 with it.
    """
