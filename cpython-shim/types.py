"""Minimal types module shim for python-hs.

Only the names that CPython tests commonly import are provided. The goal is
to let tests run @import types@ without pulling in the real CPython types.py,
which uses syntax python-hs does not parse (e.g. @async def@ helpers).
"""


class ModuleType:
    """Placeholder for module objects."""

    def __init__(self, name):
        self.__name__ = name


class TracebackType:
    """Placeholder for traceback objects.

    The constructor accepts the same four positional arguments as CPython
    (tb_next, tb_frame, tb_lasti, tb_lineno) and stores them as attributes.
    """

    def __init__(self, tbNext, tbFrame, tbLasti, tbLastn):
        self.tb_next = tbNext
        self.tb_frame = tbFrame
        self.tb_lasti = tbLasti
        self.tb_lineno = tbLastn


class NoneType:
    """Placeholder for the type of None."""


class FunctionType:
    """Placeholder for function objects."""


class MethodType:
    """Placeholder for bound method objects."""


class CodeType:
    """Placeholder for code objects."""
