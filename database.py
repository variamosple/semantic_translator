from collections.abc import Iterator
from contextlib import contextmanager

from psycopg import Connection
from psycopg.rows import dict_row
from psycopg_pool import ConnectionPool

from config import DB_URL


class Database:
    def __init__(
        self,
        conninfo: str,
        *,
        min_size: int = 2,
        max_size: int = 10,
    ) -> None:
        self._pool = ConnectionPool(
            conninfo=conninfo,
            min_size=min_size,
            max_size=max_size,
            open=False,
        )

    def open(self) -> None:
        self._pool.open()

    def close(self) -> None:
        self._pool.close()

    @contextmanager
    def connection(self, timeout: float | None = None) -> Iterator[Connection]:
        """A connection of the pool; waits at most timeout seconds for one (the
        pool's own 30 s when None)."""
        with self._pool.connection(timeout=timeout) as conn:
            yield conn

    @contextmanager
    def cursor(self, timeout: float | None = None) -> Iterator:
        with self.connection(timeout=timeout) as conn:
            with conn.cursor(row_factory=dict_row) as cur:
                yield cur


db = Database(conninfo=DB_URL)
