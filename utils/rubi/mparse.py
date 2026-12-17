"""Parser for the subset of Mathematica InputForm used by Rubi's files.

parse_statements(text) returns the top-level statements of a .m file as
FullForm trees:

* Symbol, int, Real, String: atoms
* Expr(head, *args): compound expressions; the head can itself be an Expr
  (Derivative[1][f])

The trees are what Mathematica's parser produces before evaluation: operator
chains are n-ary (a*b*c -> Times[a, b, c], a-b*c -> Plus[a, Times[-1, b, c]],
a*b/c -> Times[a, b, Power[c, -1]]), parentheses group without adding nodes,
and nothing is evaluated or sorted. The canonical form of rule left-hand
sides is computed later in the converter.

Statements end at a newline once they are complete, as with Get[]. Inside
brackets, parentheses and braces newlines are ignored.
"""

import re

__all__ = ['Symbol', 'Real', 'String', 'Expr', 'ParseError',
           'parse', 'parse_statements', 'fullform', 'S', 'E']


# ------------------------------------------------------------------ atoms

class Symbol:
    __slots__ = ('name',)
    _cache = {}

    def __new__(cls, name):
        s = cls._cache.get(name)
        if s is None:
            s = object.__new__(cls)
            s.name = name
            cls._cache[name] = s
        return s

    def __repr__(self):
        return self.name


class Real:
    """A machine real, kept as its source text (e.g. '2.' or '5.0')."""
    __slots__ = ('text',)

    def __init__(self, text):
        self.text = text

    def __eq__(self, other):
        return isinstance(other, Real) and float(self.text) == float(other.text)

    def __hash__(self):
        return hash(float(self.text))

    def __repr__(self):
        return self.text


class String:
    """A string literal, kept as its source text between the quotes."""
    __slots__ = ('raw',)

    def __init__(self, raw):
        self.raw = raw

    @property
    def value(self):
        return re.sub(r'\\(["\\nt])',
                      lambda m: {'n': '\n', 't': '\t'}.get(m.group(1), m.group(1)),
                      self.raw)

    def __eq__(self, other):
        return isinstance(other, String) and self.raw == other.raw

    def __hash__(self):
        return hash(('String', self.raw))

    def __repr__(self):
        return '"%s"' % self.raw


class Expr:
    __slots__ = ('head', 'args', 'chain')

    def __init__(self, head, *args, chain=None):
        self.head = head
        self.args = args
        # the operator whose chain built this node (so a*b*c stays n-ary);
        # None for anything written with brackets or parentheses
        self.chain = chain

    def __eq__(self, other):
        return (isinstance(other, Expr) and self.head == other.head
                and self.args == other.args)

    def __hash__(self):
        return hash((self.head, self.args))

    def __repr__(self):
        return fullform(self)


def S(name):
    return Symbol(name)


def E(head, *args):
    return Expr(Symbol(head) if isinstance(head, str) else head, *args)


def fullform(e):
    if isinstance(e, Expr):
        return '%s[%s]' % (fullform(e.head), ', '.join(fullform(a) for a in e.args))
    return repr(e)


class ParseError(Exception):
    def __init__(self, msg, line, col):
        super().__init__('%d:%d: %s' % (line, col, msg))
        self.line = line
        self.col = col


# -------------------------------------------------------------- tokenizer

STAR = '\u22c6'                 # \[Star], an infix operator: a \[Star] b -> Star[a, b]
NAMED_OPERATORS = {'Star': STAR}

OPERATORS = sorted([
    '^:=', '//.', '@@@', '===', '=!=',
    ':=', '^=', '/;', '/.', '//', '/@', '/:', '@@', '->', ':>', '==', '!=',
    '<=', '>=', '<>', '&&', '||', '::', '[[',
    '+', '-', '*', '/', '^', '=', '<', '>', '!', '&', '|', '@', ';', ':',
    ',', '(', ')', '{', '}', '[', ']', "'", '?', '.',
], key=len, reverse=True)

TOKEN_RE = re.compile(r'''
    (?P<nl>\n)
  | (?P<ws>[ \t\r]+)
  | (?P<comment>\(\*)
  | (?P<str>")
  | (?P<named>\\\[(?P<cname>[A-Za-z]+)\])
  | (?P<pat>(?P<pname>[A-Za-z$][A-Za-z0-9$]*)?(?P<blanks>_{1,3})(?P<phead>[A-Za-z$][A-Za-z0-9$]*)?(?P<pdot>\.(?![0-9]))?)
  | (?P<num>[0-9]+(?P<frac>\.[0-9]*)?(?P<exp>\*\^-?[0-9]+)?)
  | (?P<id>[A-Za-z$][A-Za-z0-9$]*(?:`[A-Za-z$][A-Za-z0-9$]*)*)
  | (?P<slot>(?P<hashes>\#\#?)(?P<slotn>[0-9]*))
  | (?P<op>%s)
''' % '|'.join(re.escape(o) for o in OPERATORS), re.X)


class Token:
    __slots__ = ('kind', 'value', 'line', 'col', 'space_before')

    def __init__(self, kind, value, line, col, space_before):
        self.kind = kind          # num real str id pat slot op nl eof
        self.value = value
        self.line = line
        self.col = col
        self.space_before = space_before

    def __repr__(self):
        return '%s:%r' % (self.kind, self.value)


def tokenize(text):
    tokens = []
    pos, n, line, linestart, space = 0, len(text), 1, 0, False
    while pos < n:
        m = TOKEN_RE.match(text, pos)
        col = pos - linestart + 1
        if not m:
            raise ParseError('unexpected character %r' % text[pos], line, col)
        kind = m.lastgroup
        if kind == 'nl':
            tokens.append(Token('nl', None, line, col, space))
            pos = m.end()
            line += 1
            linestart = pos
            space = False
            continue
        if kind == 'ws':
            pos = m.end()
            space = True
            continue
        if kind == 'comment':
            depth, j = 1, pos + 2
            while depth:
                if j >= n:
                    raise ParseError('unterminated comment', line, col)
                if text.startswith('(*', j):
                    depth, j = depth + 1, j + 2
                elif text.startswith('*)', j):
                    depth, j = depth - 1, j + 2
                else:
                    if text[j] == '\n':
                        line, linestart = line + 1, j + 1
                    j += 1
            pos, space = j, True
            continue
        if kind == 'str':
            j = pos + 1
            while True:
                if j >= n:
                    raise ParseError('unterminated string', line, col)
                c = text[j]
                if c == '"':
                    break
                if c == '\\':
                    j += 1
                elif c == '\n':
                    line, linestart = line + 1, j + 1
                j += 1
            tokens.append(Token('str', text[pos + 1:j], line, col, space))
            pos, space = j + 1, False
            continue
        g = m.group
        if kind == 'named':
            name = g('cname')
            if name not in NAMED_OPERATORS:
                raise ParseError('unsupported named character \\[%s]' % name, line, col)
            tokens.append(Token('op', NAMED_OPERATORS[name], line, col, space))
        elif kind == 'pat':
            name, blanks, head, dot = g('pname'), len(g('blanks')), g('phead'), bool(g('pdot'))
            if dot and (blanks != 1 or head):
                raise ParseError('unsupported optional pattern %r' % g('pat'), line, col)
            tokens.append(Token('pat', (name, blanks, head, dot), line, col, space))
        elif kind == 'num':
            if g('frac') is not None or g('exp'):
                tokens.append(Token('real', g('num'), line, col, space))
            else:
                tokens.append(Token('num', int(g('num')), line, col, space))
        elif kind == 'id':
            tokens.append(Token('id', g('id'), line, col, space))
        elif kind == 'slot':
            tokens.append(Token('slot', (g('hashes'), int(g('slotn') or 1)), line, col, space))
        else:
            tokens.append(Token('op', g('op'), line, col, space))
        pos, space = m.end(), False
    tokens.append(Token('eof', None, line, pos - linestart + 1, space))
    return tokens


# ----------------------------------------------------------------- parser

# left binding powers of infix and postfix operators (Mathematica precedences;
# && is made to bind tighter than ||, as in Mathematica)
INFIX = {
    ';': 10,
    '=': 40, ':=': 40, '^=': 40, '^:=': 40,
    '//': 70,
    '&': 90,
    '/.': 110, '//.': 110,
    '->': 120, ':>': 120,
    '/;': 130,
    ':': 150,
    '|': 160,
    '||': 215, '&&': 216,
    '==': 290, '!=': 290, '<': 290, '>': 290, '<=': 290, '>=': 290,
    '===': 290, '=!=': 290,
    '+': 310, '-': 310,
    STAR: 390,
    '*': 400,
    '/': 470,
    '.': 490,
    '^': 590,
    '<>': 600,
    '!': 610,
    '/@': 620, '@@': 620, '@@@': 620,
    '@': 640,
    "'": 670,
    '?': 680,
    '::': 750,
    '[': 1000, '[[': 1000,
}
TIMES_BP = 400          # implicit multiplication
PREFIX_MINUS_BP = 480
PREFIX_NOT_BP = 230
CLOSERS = (')', ']', '}', ',')

COMPARISON = {'==': 'Equal', '!=': 'Unequal', '<': 'Less', '>': 'Greater',
              '<=': 'LessEqual', '>=': 'GreaterEqual',
              '===': 'SameQ', '=!=': 'UnsameQ'}
NARY = {'||': 'Or', '&&': 'And', '|': 'Alternatives', '*': 'Times',
        STAR: 'Star', '<>': 'StringJoin', '.': 'Dot'}
RIGHT = {'=': 'Set', ':=': 'SetDelayed', '^=': 'UpSet', '^:=': 'UpSetDelayed',
         '->': 'Rule', ':>': 'RuleDelayed', '^': 'Power',
         '/@': 'Map', '@@': 'Apply'}
LEFT = {'/.': 'ReplaceAll', '//.': 'ReplaceRepeated', '/;': 'Condition',
        '?': 'PatternTest'}

_TIMES = Symbol('Times')
_PLUS = Symbol('Plus')
_POWER = Symbol('Power')
_NULL = Symbol('Null')


def negate(e):
    """What Mathematica's parser makes of -e."""
    if isinstance(e, int):
        return -e
    if isinstance(e, Real):
        return Real(e.text[1:] if e.text.startswith('-') else '-' + e.text)
    if isinstance(e, Expr) and e.head is _TIMES and e.chain == '*':
        if e.args and isinstance(e.args[0], int):
            return Expr(_TIMES, -e.args[0], *e.args[1:], chain='*')
        return Expr(_TIMES, -1, *e.args, chain='*')
    return Expr(_TIMES, -1, e, chain='*')


def pattern_expr(name, blanks, head, optional):
    blank = Expr(Symbol(('Blank', 'BlankSequence', 'BlankNullSequence')[blanks - 1]),
                 *([Symbol(head)] if head else []))
    p = Expr(Symbol('Pattern'), Symbol(name), blank) if name else blank
    return Expr(Symbol('Optional'), p) if optional else p


def chain(op, head, left, right):
    """left op right as an n-ary node, extending a chain of the same operator."""
    args = list(left.args) if isinstance(left, Expr) and left.head is head and left.chain == op else [left]
    if op == '*' and isinstance(right, Expr) and right.head is head and right.chain == op:
        args += right.args          # a*b/c: Times[a, b, Power[c, -1]]
    else:
        args.append(right)
    return Expr(head, *args, chain=op)


class Parser:
    def __init__(self, text):
        self.tokens = tokenize(text)
        self.pos = 0
        self.depth = 0          # bracket nesting; newlines only matter at 0

    def peek(self):
        t = self.tokens[self.pos]
        if self.depth:
            while t.kind == 'nl':
                self.pos += 1
                t = self.tokens[self.pos]
        return t

    def skip_nl(self):
        while self.tokens[self.pos].kind == 'nl':
            self.pos += 1

    def next(self):
        t = self.peek()
        self.pos += 1
        return t

    def error(self, msg, tok=None):
        tok = tok or self.peek()
        return ParseError(msg, tok.line, tok.col)

    def expect(self, value):
        t = self.next()
        if t.kind != 'op' or t.value != value:
            raise self.error('expected %r, got %r' % (value, t.value), t)

    def is_op(self, t, *values):
        return t.kind == 'op' and t.value in values

    def statements(self):
        out = []
        while True:
            self.skip_nl()
            start = self.peek()
            if start.kind == 'eof':
                return out
            e = self.expression(0)
            t = self.peek()
            if t.kind not in ('nl', 'eof'):
                raise self.error('unexpected %r after a complete expression' % (t.value,), t)
            out.append((start.line, e))

    def expression(self, rbp):
        self.skip_nl()
        left = self.nud(self.next())
        while True:
            t = self.peek()
            starts_operand = (t.kind in ('num', 'real', 'str', 'id', 'pat', 'slot')
                              or self.is_op(t, '(', '{'))
            if starts_operand:                       # implicit multiplication
                if TIMES_BP <= rbp:
                    return left
                left = chain('*', _TIMES, left, self.expression(TIMES_BP))
                continue
            if t.kind != 'op' or t.value in CLOSERS:
                return left
            lbp = INFIX.get(t.value)
            if lbp is None:
                raise self.error('unexpected %r' % t.value, t)
            if lbp <= rbp:
                return left
            self.pos += 1
            left = self.led(t.value, left, t)

    def nud(self, t):
        k = t.kind
        if k == 'num':
            return t.value
        if k == 'real':
            return Real(t.value)
        if k == 'str':
            return String(t.value)
        if k == 'id':
            return Symbol(t.value)
        if k == 'pat':
            return pattern_expr(*t.value)
        if k == 'slot':
            hashes, n = t.value
            return Expr(Symbol('Slot' if hashes == '#' else 'SlotSequence'), n)
        if k == 'op':
            v = t.value
            if v == '(':
                self.depth += 1
                e = self.expression(0)
                self.expect(')')
                self.depth -= 1
                return Expr(e.head, *e.args) if isinstance(e, Expr) else e
            if v == '{':
                self.depth += 1
                args = self.arguments('}')
                self.depth -= 1
                return Expr(Symbol('List'), *args)
            if v == '-':
                return negate(self.expression(PREFIX_MINUS_BP))
            if v == '+':
                return self.expression(PREFIX_MINUS_BP)
            if v == '!':
                return Expr(Symbol('Not'), self.expression(PREFIX_NOT_BP))
        raise self.error('unexpected %r' % (t.value if t.kind != 'eof' else 'end of input'), t)

    def arguments(self, close):
        args = []
        if self.is_op(self.peek(), close):
            self.next()
            return args
        while True:
            if self.is_op(self.peek(), ',', close):
                args.append(_NULL)
            else:
                args.append(self.expression(0))
            t = self.next()
            if self.is_op(t, close):
                return args
            if not self.is_op(t, ','):
                raise self.error('expected , or %s, got %r' % (close, t.value), t)

    def led(self, op, left, t):
        bp = INFIX[op]
        if op == '[':
            self.depth += 1
            args = self.arguments(']')
            self.depth -= 1
            return Expr(left, *args)
        if op == '[[':
            self.depth += 1
            args = self.arguments(']')
            self.expect(']')
            self.depth -= 1
            return Expr(Symbol('Part'), left, *args)
        if op == ';':
            items = [left]
            while True:
                t2 = self.peek()
                if t2.kind in ('nl', 'eof') or self.is_op(t2, *CLOSERS):
                    items.append(_NULL)
                    break
                items.append(self.expression(bp))
                if not self.is_op(self.peek(), ';'):
                    break
                self.pos += 1
            return Expr(Symbol('CompoundExpression'), *items)
        if op == '&':
            return Expr(Symbol('Function'), left)
        if op == '!':
            return Expr(Symbol('Factorial'), left)
        if op == "'":
            n = 1
            while self.is_op(self.peek(), "'") and not self.peek().space_before:
                self.pos += 1
                n += 1
            return Expr(Expr(Symbol('Derivative'), n), left)
        if op == '//':
            return Expr(self.expression(bp), left)
        if op == '::':
            t2 = self.next()
            if t2.kind != 'id':
                raise self.error('expected a message name', t2)
            return Expr(Symbol('MessageName'), left, String(t2.value))
        if op == '@':
            return Expr(left, self.expression(bp - 1))
        if op == '@@@':
            return Expr(Symbol('Apply'), left, self.expression(bp - 1), Expr(Symbol('List'), 1))
        if op == ':':
            right = self.expression(bp)
            if isinstance(left, Expr) and left.head in (Symbol('Pattern'), Symbol('Blank')):
                return Expr(Symbol('Optional'), left, right)
            if isinstance(left, Symbol):
                return Expr(Symbol('Pattern'), left, right)
            raise self.error('unsupported use of :', t)
        if op == '+':
            return chain('+', _PLUS, left, self.expression(bp))
        if op == '-':
            return chain('+', _PLUS, left, negate(self.expression(bp)))
        if op == '/':
            return chain('*', _TIMES, left, Expr(_POWER, self.expression(bp), -1))
        if op in NARY:
            return chain(op, Symbol(NARY[op]), left, self.expression(bp))
        if op in COMPARISON:
            items, ops = [left, self.expression(bp)], [op]
            while self.peek().kind == 'op' and self.peek().value in COMPARISON:
                ops.append(self.next().value)
                items.append(self.expression(bp))
            if len(set(ops)) == 1:
                return Expr(Symbol(COMPARISON[op]), *items)
            seq = [items[0]]
            for o, it in zip(ops, items[1:]):
                seq += [Symbol(COMPARISON[o]), it]
            return Expr(Symbol('Inequality'), *seq)
        if op in RIGHT:
            return Expr(Symbol(RIGHT[op]), left, self.expression(bp - 1))
        if op in LEFT:
            return Expr(Symbol(LEFT[op]), left, self.expression(bp))
        raise self.error('unsupported operator %r' % op, t)


def parse_statements(text):
    """[(line, expr), ...] for the top-level statements of a .m file."""
    return Parser(text.replace('\r\n', '\n')).statements()


def parse(text):
    """Parse a single expression."""
    stmts = parse_statements(text)
    if len(stmts) != 1:
        raise ValueError('expected one expression, got %d' % len(stmts))
    return stmts[0][1]
