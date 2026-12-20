"""Read the vendored Rubi sources (third_party/rubi) into parse trees.

load_list(rubi_m)      rule files in the order Rubi.m loads them
read_rules(root)       every Int definition, in load order, as Rule records
read_utilities(root)   the statements of IntegrationUtilityFunctions.m
"""

import os
import re
from collections import namedtuple

from mparse import Expr, Symbol, parse_statements

DEFAULT_ROOT = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(
    os.path.abspath(__file__)))), 'third_party', 'rubi')

_LOAD_RE = re.compile(r'LoadRules\[FileNameJoin\[\{("[^}]*)\}\]\]')

INT = Symbol('Int')
SET_DELAYED = Symbol('SetDelayed')
SET = Symbol('Set')
COMPOUND = Symbol('CompoundExpression')
NULL = Symbol('Null')
IF = Symbol('If')
TRUEQ = Symbol('TrueQ')
LOAD_SHOW_STEPS = Symbol('$LoadShowSteps')

# index: position in load order; file: path relative to IntegrationRules
# without .m; line: first line of the definition in that file
Rule = namedtuple('Rule', 'index file line lhs rhs')
# other definitions in rule files (helpers such as IntLinearQ, settings)
Definition = namedtuple('Definition', 'file line expr')


def load_list(rubi_m):
    """Rule files (relative to IntegrationRules, with .m) in Rubi.m's load order."""
    with open(rubi_m, encoding='ascii') as f:
        src = f.read()
    return [os.path.join(*re.findall(r'"([^"]*)"', c)) + '.m'
            for c in _LOAD_RE.findall(src)]


def read_text(path):
    with open(path, encoding='ascii') as f:
        return f.read().replace('\r\n', '\n')


def top_level(stmts):
    """Split top-level CompoundExpressions; drop Null."""
    for line, e in stmts:
        parts = e.args if isinstance(e, Expr) and e.head is COMPOUND else (e,)
        for p in parts:
            if p is not NULL:
                yield line, p


def unwrap_show_steps(e):
    """If[TrueQ[$LoadShowSteps], withSteps, plain] -> plain."""
    if (isinstance(e, Expr) and e.head is IF and len(e.args) == 3
            and e.args[0] == Expr(TRUEQ, LOAD_SHOW_STEPS)):
        return e.args[2], True
    return e, False


class SourceError(Exception):
    pass


def read_rules(root=DEFAULT_ROOT, files=None):
    """All definitions in the rule files, in load order.

    Returns (rules, others, show_step_count): the Int definitions, the other
    definitions (Set/SetDelayed of anything but Int), and how many rules had
    a ShowStep variant. Raises SourceError for any other kind of statement.
    """
    rules_dir = os.path.join(root, 'IntegrationRules')
    if files is None:
        files = load_list(os.path.join(root, 'Rubi.m'))
    rules, others, wrapped = [], [], 0
    for f in files:
        text = read_text(os.path.join(rules_dir, f))
        try:
            stmts = parse_statements(text)
        except Exception as exc:
            raise SourceError('%s: %s' % (f, exc)) from exc
        for line, e in top_level(stmts):
            e, w = unwrap_show_steps(e)
            wrapped += w
            if not (isinstance(e, Expr) and e.head in (SET_DELAYED, SET) and len(e.args) == 2):
                raise SourceError('%s:%d: not a definition: %.80r' % (f, line, e))
            if e.head is SET_DELAYED and isinstance(e.args[0], Expr) and e.args[0].head is INT:
                rules.append(Rule(len(rules), f[:-2], line, e.args[0], e.args[1]))
            else:
                others.append(Definition(f[:-2], line, e))
    return rules, others, wrapped


def read_utilities(root=DEFAULT_ROOT):
    """[(line, expr), ...] for IntegrationUtilityFunctions.m."""
    path = os.path.join(root, 'IntegrationUtilityFunctions.m')
    try:
        return list(top_level(parse_statements(read_text(path))))
    except Exception as exc:
        raise SourceError('IntegrationUtilityFunctions.m: %s' % exc) from exc


# ------------------------------------------------------------------ queries

def walk(e):
    """All subexpressions of e, heads included, in preorder."""
    stack = [e]
    while stack:
        x = stack.pop()
        yield x
        if isinstance(x, Expr):
            stack.extend(reversed(x.args))
            stack.append(x.head)


def contains(e, pred):
    return any(pred(x) for x in walk(e))


def has_head(name):
    s = Symbol(name)
    return lambda x: isinstance(x, Expr) and x.head is s


def strip_condition(rhs):
    """rhs /; cond -> (rhs, [cond, ...]) with all outer conditions."""
    conds = []
    while isinstance(rhs, Expr) and rhs.head is Symbol('Condition') and len(rhs.args) == 2:
        conds.insert(0, rhs.args[1])
        rhs = rhs.args[0]
    return rhs, conds


def defined_symbol(lhs):
    """f for f[...], f[...][...], MessageName[f, ...]; None otherwise."""
    while isinstance(lhs, Expr):
        if lhs.head is Symbol('MessageName') and lhs.args:
            lhs = lhs.args[0]
        else:
            lhs = lhs.head
    return lhs if isinstance(lhs, Symbol) else None
