"""Print Mathematica FullForm trees (from mparse) as yacas expressions.

to_yacas(e) returns a string that yacas parses to the same value. It brackets
by yacas's operator table (scripts/stdopers.ys; lower binds tighter):
^ 20 right-associative, / 30, * 40, prefix - 50 (operand at 40),
binary + and - 70 (right operand of - at 40), postfix ! 30.

Names follow NAMES and SPECIAL below; any other head or symbol is printed
unchanged, so functions yacas does not know stay inert. Constructs with no
yacas syntax raise YacasPrintError.
"""

from mparse import Expr, Real, String, Symbol

__all__ = ['to_yacas', 'YacasPrintError', 'NAMES']


class YacasPrintError(Exception):
    pass


# Mathematica name -> yacas name, for functions and constants
NAMES = {
    'Log': 'Ln',
    'ProductLog': 'LambertW',
    'EulerGamma': 'gamma',
    'Expand': 'ExpandBrackets',
    # Rubi's Subst[u, x, v] (u with x replaced by v); yacas's Subst is a
    # bodied function with different arguments
    'Subst': 'RubiSubst',
}

# yacas precedences of what a printed form is (0: atom-like)
ATOM, POWER, QUOTIENT, PRODUCT, NEGATION, SUM = 0, 20, 30, 40, 50, 70

_PLUS, _TIMES, _POWER = Symbol('Plus'), Symbol('Times'), Symbol('Power')
_E, _LIST, _LOG = Symbol('E'), Symbol('List'), Symbol('Log')
_DERIVATIVE, _DEFER, _INT = Symbol('Derivative'), Symbol('Defer'), Symbol('Int')


def to_yacas(e, var=None):
    """yacas syntax for e; var is the integration variable (for derivatives)."""
    return _Printer(var).fmt(e)[0]


def _is_negative(e):
    """True for a negative number or a product with a negative leading number."""
    if isinstance(e, int):
        return e < 0
    if isinstance(e, Real):
        return e.text.startswith('-')
    if isinstance(e, Expr) and e.head is _TIMES and e.args:
        return _is_negative(e.args[0])
    return False


def _negate(e):
    """-e for an e with _is_negative(e)."""
    if isinstance(e, int):
        return -e
    if isinstance(e, Real):
        return Real(e.text[1:])
    first, rest = e.args[0], e.args[1:]
    if first == -1:
        return rest[0] if len(rest) == 1 else Expr(_TIMES, *rest)
    return Expr(_TIMES, _negate(first), *rest)


class _Printer:
    def __init__(self, var):
        self.var = var

    def wrap(self, e, limit):
        """Print e, bracketed unless its precedence is <= limit."""
        return self.wrap_p(e, limit)[0]

    def wrap_p(self, e, limit):
        """(text, precedence) of e, bracketed unless its precedence is <= limit."""
        s, p = self.fmt(e)
        return (s, p) if p <= limit else ('(%s)' % s, ATOM)

    def fmt(self, e):
        """(text, precedence)"""
        if isinstance(e, bool):
            raise YacasPrintError('unexpected boolean')
        if isinstance(e, int):
            return str(e), (NEGATION if e < 0 else ATOM)
        if isinstance(e, Real):
            t = e.text + ('0' if e.text.endswith('.') else '')
            return t, (NEGATION if t.startswith('-') else ATOM)
        if isinstance(e, String):
            return repr(e), ATOM
        if isinstance(e, Symbol):
            if e is _E:
                return 'Exp(1)', ATOM
            return NAMES.get(e.name, e.name), ATOM
        head = e.head
        if head is _PLUS:
            return self.sum(e.args)
        if head is _TIMES:
            return self.product(e.args)
        if head is _POWER and len(e.args) == 2:
            return self.power(*e.args)
        if head is _LIST:
            return '{%s}' % ', '.join(self.fmt(a)[0] for a in e.args), ATOM
        if isinstance(head, Expr):
            return self.compound(e)
        if not isinstance(head, Symbol):
            raise YacasPrintError('unsupported head %r' % (head,))
        if head is _LOG and len(e.args) == 2:          # Log[b, x]
            return '%s/%s' % (self.call('Ln', [e.args[1]]), self.call('Ln', [e.args[0]])), QUOTIENT
        if head is _INT and len(e.args) == 2:
            return '(Integrate(%s) %s)' % (self.fmt(e.args[1])[0], self.wrap(e.args[0], ATOM)), ATOM
        return self.call(NAMES.get(head.name, head.name), e.args), ATOM

    def call(self, name, args):
        return '%s(%s)' % (name, ', '.join(self.fmt(a)[0] for a in args))

    def compound(self, e):
        h = e.head
        if h.head is _DEFER and len(h.args) == 1:      # Defer[f][args]: f[args], unevaluated
            return self.fmt(Expr(h.args[0], *e.args))
        if (isinstance(h.head, Expr) and h.head.head is _DERIVATIVE and len(h.head.args) == 1
                and len(h.args) == 1 and len(e.args) == 1):
            n, f, arg = h.head.args[0], h.args[0], e.args[0]
            if isinstance(n, int) and n > 0 and self.var is not None and arg == self.var:
                order = '' if n == 1 else ', %d' % n
                v = self.fmt(arg)[0]
                return '(Deriv(%s%s) %s(%s))' % (v, order, self.fmt(f)[0], v), ATOM
            # no yacas notation: f^(n)(arg) as an inert call
            return self.call('Derivative', [n, f, arg]), ATOM
        raise YacasPrintError('unsupported compound head %r' % (h,))

    def power(self, base, exp):
        if base is _E:
            return self.call('Exp', [exp]), ATOM
        return '%s^%s' % (self.wrap(base, ATOM), self.wrap(exp, POWER)), POWER

    def product(self, factors):
        factors = list(factors)
        negative = False
        if factors and _is_negative(factors[0]):
            negative = True
            first = _negate(factors[0])
            factors[0:1] = [] if first == 1 else [first]
        num, den = [], []
        for f in factors:
            if (isinstance(f, Expr) and f.head is _POWER and len(f.args) == 2
                    and isinstance(f.args[1], int) and f.args[1] < 0):
                den.append(f.args[0] if f.args[1] == -1 else Expr(_POWER, f.args[0], -f.args[1]))
            else:
                num.append(f)
        if den and len(num) > 1 and num[0] == 1:
            num = num[1:]                              # 1/2*x -> x/2
        if not num:
            num = [1]
        pieces = [self.wrap_p(f, QUOTIENT) for f in num]
        text = '*'.join(t for t, _ in pieces)
        prec = PRODUCT if len(pieces) > 1 else pieces[0][1]
        if den:
            if len(den) == 1:
                d = self.wrap(den[0], POWER)
            else:
                d = '(%s)' % '*'.join(self.wrap(f, QUOTIENT) for f in den)
            text, prec = '%s/%s' % (text, d), max(prec, QUOTIENT)
        if negative:
            return '-' + text, NEGATION
        return text, prec

    def sum(self, terms):
        if not terms:
            return '0', ATOM
        out = [self.wrap(terms[0], SUM)]
        for t in terms[1:]:
            if _is_negative(t):
                out.append(' - ' + self.wrap(_negate(t), PRODUCT))
            else:
                out.append(' + ' + self.wrap(t, PRODUCT))
        return ''.join(out), SUM
