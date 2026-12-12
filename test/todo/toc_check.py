"""Stress module for the Python backend of the f90-ts toc panel.

Parse fixture for `f90-ts-toc-python.el'.  It needs Python 3.12 (`type'
statements and generic classes and functions) and it also runs: everything at
module level is defined without side effects.  Open it in `python-ts-mode' and
open the toc panel, or compare it with the expectations below.

Expectations are written next to the code:

    # toc: KIND NAME[, NAME ...]   the entries which start on this line, in
                                   source order, KIND is the key of the kind
    # toc: -                       the line must yield no entry at all

Comment lines which start with `# doc' are the doc comments of the entry below
them: its expanded span starts at the first of them.  `# not doc' comments are
not, and neither are trailing comments.  The comments right above
`after_a_block' and `after_a_separator' are doc comments as well, unless they
are separators, see the setting below.  A line which contains REFSKIP must be
skipped by the reference filter, one which contains REFKEEP must not.  The
word Widget is mentioned a lot below, only for the reference filter.

The sections cover, in order: the module variables, type aliases, classes,
methods, functions, conditional definitions, doc comments, separators and the
reference filter.  To see the separators set

    (setq f90-ts-toc-python-separators
          '((comment-single-regexp "#\\s-*%%\\s-*\\(.*\\)" "%% \\1")
            (comment-single-regexp "#\\s-*---+\\s-*\\(.*?\\)\\s-*-*$"
                                   "--- \\1 ---")
            (comment-block-regexp ("#####+" "#\\s-*\\(?1:.+\\)" "#####+")
                                  "### \\1 ###")))
"""

from __future__ import annotations  # toc: -

import contextlib  # toc: -
import dataclasses as dc  # toc: -
import enum
import functools
import sys
import types
from typing import (  # toc: -
    Any,
    Callable,
    final,
    overload,
)

NS = types.SimpleNamespace()  # toc: variable NS


# %% Module variables
# (a comment which is a separator is no doc comment)

PLAIN = 1  # toc: variable PLAIN
ANNOTATED: int = 2  # toc: variable ANNOTATED
BARE_ANNOTATION: str  # toc: variable BARE_ANNOTATION
FIRST, SECOND = 3, 4  # toc: variable FIRST, SECOND
(PAREN_A, PAREN_B) = 5, 6  # toc: variable PAREN_A, PAREN_B
[LIST_A, LIST_B] = 7, 8  # toc: variable LIST_A, LIST_B
HEAD, *TAIL = 9, 10, 11  # toc: variable HEAD, TAIL
NEST_A, (NEST_B, NEST_C) = 12, (13, 14)  # toc: variable NEST_A, NEST_B, NEST_C
NEST_D, [NEST_E, *NEST_F] = 15, [16, 17]  # toc: variable NEST_D, NEST_E, NEST_F
CHAIN_A = CHAIN_B = CHAIN_C = 0  # toc: variable CHAIN_A, CHAIN_B, CHAIN_C
MIXED_A, NS.mixed_attr = 1, 2  # toc: variable MIXED_A
*NS.star_attr, MIXED_B = [1, 2, 3]  # toc: variable MIXED_B
CHAIN_D = NS.chained_attr = 5  # toc: variable CHAIN_D
SEMI_A = 1; SEMI_B = 2  # toc: variable SEMI_A, SEMI_B
square = lambda x: x * x  # toc: variable square
__all__ = ["PLAIN", "Widget"]  # toc: variable __all__
match = 1  # toc: variable match
case = 2  # toc: variable case
REGISTRY: dict[str, int] = {}  # toc: variable REGISTRY

# not listed: nothing here binds a name
PLAIN += 1  # toc: -
NS.value = 1  # toc: -
NS.typed: int = 3  # toc: -
NS.first, NS.second = 1, 2  # toc: -
REGISTRY["a"], REGISTRY["b"] = 1, 2  # toc: -
REGISTRY["c"] = 3  # toc: -
if (WALRUS := 3) > 2:  # toc: -
    pass
for LOOP_HEAD in range(2):  # toc: -
    pass
with contextlib.suppress(Exception) as SUPPRESSED:  # toc: -
    pass

# variables in the blocks of the module belong to the module
try:
    import tomllib  # toc: -
except ImportError:
    tomllib = None  # toc: variable tomllib
if sys.version_info >= (3, 12):
    BACKEND = "new"  # toc: variable BACKEND
else:
    BACKEND = "old"  # toc: variable BACKEND
for LOOP_COUNT in range(2):
    LOOP_VAR = LOOP_COUNT  # toc: variable LOOP_VAR
with contextlib.suppress(Exception):
    WITH_VAR = 1  # toc: variable WITH_VAR
while False:
    WHILE_VAR = 1  # toc: variable WHILE_VAR
match sys.argv:
    case ["no", "such", "arguments"]:
        MATCH_A = 1  # toc: variable MATCH_A
    case _:
        MATCH_B = 2  # toc: variable MATCH_B


# --- Type aliases ---

type Alias = int  # toc: type_alias Alias
type Pair[T] = tuple[T, T]  # toc: type_alias Pair
type Json = dict[str, Json] | list[Json] | str | int | None  # toc: type_alias Json


# %% Classes

class Base:  # toc: class Base
    pass


class Empty: pass  # toc: class Empty


class Plain(Base, metaclass=type):  # toc: class Plain
    """Docstring of Plain, which mentions Widget.  REFSKIP"""


@dc.dataclass(frozen=True)
class Point:  # toc: class Point
    x: float = 0.0  # toc: attribute x
    y: float = 0.0  # toc: attribute y

    def norm(self) -> float:  # toc: method norm
        return (self.x**2 + self.y**2) ** 0.5


@final
@dc.dataclass(order=True)
class Ranked:  # toc: class Ranked
    rank: int = 0  # toc: attribute rank


class Color(enum.Enum):  # toc: class Color
    RED = 1  # toc: attribute RED
    GREEN = 2  # toc: attribute GREEN
    BLUE = enum.auto()  # toc: attribute BLUE

    def label(self) -> str:  # toc: method label
        return self.name.lower()


class Box[T]:  # toc: class Box
    item: T  # toc: attribute item
    type Inner = list[T]  # toc: type_alias Inner

    def get[U](self, default: U) -> T | U:  # toc: method get
        return default


class Widget(Base):  # toc: class Widget
    """A Widget.  The word Widget is no reference here.  REFSKIP

    Widget at the start of a line of the docstring.  REFSKIP
    """

    size: int = 1  # toc: attribute size
    color: str  # toc: attribute color
    left, right = 0, 1  # toc: attribute left, right
    (top, bottom) = 0, 1  # toc: attribute top, bottom
    first = second = 0  # toc: attribute first, second
    head, *tail = 1, 2, 3  # toc: attribute head, tail
    _cache: dict[str, int] = {}  # toc: attribute _cache

    # not listed: the assignment is no definition of a name
    size += 1  # toc: -

    # --- accessors ---
    # (a separator in a class body belongs to the class)

    if sys.version_info >= (3, 12):
        flavour = "new"  # toc: attribute flavour

        def conditional_method(self):  # toc: method conditional_method
            pass
    else:
        flavour = "old"  # toc: attribute flavour

    def __init__(self) -> None:  # toc: method __init__
        self.value = 1  # toc: -
        local = 2  # toc: -
        self.local = local  # toc: -

        def closure():  # toc: function closure
            return local

        self.closure = closure

    def plain(self): ...  # toc: method plain

    async def aplain(self): ...  # toc: method aplain

    def one_liner(self): return 1  # toc: method one_liner

    def multi_line_signature(  # toc: method multi_line_signature
        self,
        a: int = 1,
        *args: int,
        key: Callable[[int], int] = lambda x: x,
        **kwargs: Any,
    ) -> dict[str, int]:
        return {}

    @property
    def prop(self):  # toc: method prop
        return 1

    @prop.setter
    def prop(self, value):  # toc: method prop
        pass

    @staticmethod
    def sm():  # toc: method sm
        pass

    @classmethod
    async def acm(cls):  # toc: method acm
        pass

    @staticmethod
    # a comment between decorators is part of the entry
    @functools.cache
    def cached():  # toc: method cached
        pass

    @overload
    def over(self, x: int) -> int: ...  # toc: method over
    @overload
    def over(self, x: str) -> str: ...  # toc: method over
    def over(self, x):  # toc: method over
        return x

    class Meta:  # toc: class Meta
        ordering = ("size",)  # toc: attribute ordering

        def describe(self): ...  # toc: method describe

        class Deeper:  # toc: class Deeper
            depth = 2  # toc: attribute depth

            @staticmethod
            def deepest(): ...  # toc: method deepest

    @dc.dataclass
    class Nested:  # toc: class Nested
        n: int = 0  # toc: attribute n

        @property
        def double(self): return self.n * 2  # toc: method double


# %% Functions

def trace(fn):  # toc: function trace
    return fn


def tag(name):  # toc: function tag
    def deco(fn):  # toc: function deco
        fn.tag = name
        return fn

    return deco


def plain_function(): ...  # toc: function plain_function


async def async_function(): ...  # toc: function async_function


def generic_function[T](x: T) -> T:  # toc: function generic_function
    return x


def noop(): pass  # toc: function noop


@trace
def decorated_function(): ...  # toc: function decorated_function


@trace
@tag("both")
async def decorated_async_function(): ...  # toc: function decorated_async_function


def with_nested(x):  # toc: function with_nested
    y = x  # toc: -

    def inner():  # toc: function inner
        z = y  # toc: -

        def innermost(): ...  # toc: function innermost

        class Local:  # toc: class Local
            attr = z  # toc: attribute attr

            def method(self): ...  # toc: method method

            @trace
            def decorated_method(self): ...  # toc: method decorated_method

        return Local

    @trace
    def decorated_inner():  # toc: function decorated_inner
        return inner

    return inner, decorated_inner


def factory():  # toc: function factory
    @dc.dataclass
    class Made:  # toc: class Made
        n: int = 0  # toc: attribute n

        @property
        def double(self):  # toc: method double
            return self.n * 2

    return Made


# --- Conditional definitions ---

if sys.version_info >= (3, 12):
    def versioned():  # toc: function versioned
        pass

    class Versioned:  # toc: class Versioned
        pass
else:
    def versioned():  # toc: function versioned
        pass

    class Versioned:  # toc: class Versioned
        pass

try:
    from not_installed import accelerate  # toc: -
except ImportError:
    def accelerate():  # toc: function accelerate
        pass

match sys.argv:
    case ["no", "such", "arguments"]:
        def in_match(): ...  # toc: function in_match
    case _:
        class InMatch: ...  # toc: class InMatch

if __name__ == "__main__":
    def main():  # toc: function main
        print("toc_stress", len(globals()))

    main()


# %% Doc comments

# not doc: separated by an empty line from the comments below

# doc for documented_function, first line
# doc for documented_function, second line
def documented_function(): ...  # toc: function documented_function


# doc for documented_class
@dc.dataclass
class DocumentedClass:  # toc: class DocumentedClass
    # not doc: an attribute has no doc comments
    documented_attribute = 1  # toc: attribute documented_attribute

    def first_method(self): ...  # toc: method first_method

    # not doc: separated by an empty line from the comments below

    # doc for second_method, separated by an empty line from the one above
    # doc for second_method, second line
    @trace
    def second_method(self): ...  # toc: method second_method

    other = 1  # toc: attribute other
    # doc for third_method, the trailing comment of the line above is not doc
    def third_method(self): ...  # toc: method third_method


class FirstThing:  # toc: class FirstThing
    # doc for first_thing_method: the first thing in the body of the class
    def first_thing_method(self): ...  # toc: method first_thing_method


def body_comments():  # toc: function body_comments
    # not doc: the first thing in a body, no entry follows
    pass
    # not doc: the end of a body, indented


# doc for after_a_body: dedented, so it is a comment of the module
def after_a_body(): ...  # toc: function after_a_body

x_last_before_comment = 1  # toc: variable x_last_before_comment
# doc for after_a_variable: after a trailing comment
def after_a_variable(): ...  # toc: function after_a_variable


#####################
# Block of comments
#####################
def after_a_block(): ...  # toc: function after_a_block


# --- Adjacent separator ---
def after_a_separator(): ...  # toc: function after_a_separator


# %% The reference filter

def references():  # toc: function references
    """One-line docstring, Widget REFSKIP."""
    """Another docstring, which starts its line, Widget REFSKIP

    Widget in the middle of the docstring.  REFSKIP
    A line of text.  REFSKIP
    """
    # Widget in a comment which is the first thing on its line.  REFSKIP
    from toc_stress import Widget  # REFSKIP
    from toc_stress import (  # REFSKIP
        Plain,  # REFSKIP
        Widget as W,  # REFSKIP
    )
    import toc_stress  # REFSKIP
    widget = Widget()  # REFKEEP Widget in the trailing comment of a code line
    size = widget.size  # REFKEEP
    plain = (
        Widget,  # REFKEEP
        "Widget in a string which is a value",  # REFKEEP
    )
    message = (
        f"value {Widget.size} "  # REFKEEP
        f"and {plain_function()}"  # REFKEEP
    )
    text = f"""
    {Widget.size} at the start of the line REFKEEP
    """
    return widget, size, plain, message, text, toc_stress, Plain, W
