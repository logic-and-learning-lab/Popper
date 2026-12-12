import re
import clingo
from collections import defaultdict
from importlib import resources
from . util import GENERALISATION, SPECIALISATION, UNSAT, BANISH, Literal, var_pos_rules
from itertools import permutations
from . import stats

def _unpack_symbol(sym):
    if sym.type == clingo.SymbolType.Number:
        return sym.number
    if sym.type == clingo.SymbolType.String:
        return sym.string
    if sym.type == clingo.SymbolType.Function:
        if len(sym.arguments) == 0:
            return sym.name
        if sym.name == "":
            return tuple(_unpack_symbol(a) for a in sym.arguments)
        return (sym.name, tuple(_unpack_symbol(a) for a in sym.arguments))
    return str(sym)

def _remap_body_variables(body):
    lookup = {}
    next_var = 0
    new_body = set()
    for pred, args in body:
        new_args = []
        for var in args:
            if var not in lookup:
                lookup[var] = next_var
                next_var += 1
            new_args.append(lookup[var])
        new_body.add(Literal(pred, tuple(new_args)))
    return frozenset(new_body)

class Generator:

    def __init__(self, settings, _state, bkcons=None):
        self.settings = settings
        self.cached_clingo_atoms = {}
        self.pruned_sizes = set()
        # current program size, which never decreases because the solver enumerates smaller sizes first
        self.current_size = 0
        # deferred_cons[n] holds programs whose specialisation constraints apply from size n
        self.deferred_cons = defaultdict(list)

        with stats.duration('init'):
            encoding = self._build_encoding(bkcons or [])
            # frumpy keeps --trans-ext=no, whereas tweety's dynamic setting
            # bloats 1 { body_literal(...) } M (over 10x clasp vars on connect4team)
            solver = clingo.Control(['--configuration=frumpy', '--heuristic=Domain', '-Wnone'])
            solver.configuration.solve.models = 0
            solver.add('base', [], encoding)
            solver.ground([('base', [])])
            self.solver = solver

            self._build_caches()

    def _build_encoding(self, bkcons):
        encoding = []
        alan = resources.files(__package__).joinpath("lp/alan.pl").read_text()
        encoding.append(alan)

        with open(self.settings.bias_file) as f:
            bias_text = f.read()
        bias_text = re.sub(r'max_(?:vars|body|clauses)\(\d*\)\.', '', bias_text)

        for p, a in self.settings.pointless:
            bias_text = re.sub(rf'body_pred\({p},\s*{a}\)\.', '', bias_text)
            bias_text = re.sub(rf'constant\({p},.*?\).*', '', bias_text, flags=re.MULTILINE)

        encoding.append(bias_text)
        encoding.append(f'max_clauses({self.settings.max_rules}).')
        encoding.append(f'max_body({self.settings.max_body}).')
        encoding.append(f'max_vars({self.settings.max_vars}).')

        encoding.extend(self._build_symmetry_breaking_constraints())

        encoding.extend(bkcons)
        DEFAULT_HEURISTIC = "#heuristic at_most(N). [1000-N,true]"
        encoding.append(DEFAULT_HEURISTIC)

        return '\n'.join(encoding)

    def _build_symmetry_breaking_constraints(self):
        encoding = []
        head_arity = len(self.settings.head_literal.arguments)
        head_tup = tuple(range(head_arity))
        encoding.append(f'head_vars({head_arity}, {head_tup}).')
        body_arities = {a for _, a in self.settings.body_preds}
        for arity in body_arities:
            for xs in permutations(range(self.settings.max_vars), arity):
                encoding.append(f'vars({arity}, {tuple(xs)}).')
                if arity >= 2:
                    encoding.append(f'ordered_vars({tuple(xs)},{tuple(sorted(xs))}).')
        encoding.extend(var_pos_rules(body_arities))
        if head_arity not in body_arities:
            for i in range(head_arity):
                encoding.append(f'var_pos({i}, {head_tup}, {i}).')

        if body_arities:
            encoding.extend(self._build_ordering_constraints(body_arities))

        if self.settings.head_types:
            type_encoding = set()
            head_str_types = str(tuple(self.settings.head_types)).replace("'", "")
            for i, x in enumerate(self.settings.head_types):
                type_encoding.add(f'type_pos({head_str_types}, {i}, {x}).')
            for pred, pred_types in self.settings.body_types.items():
                str_types = str(tuple(pred_types)).replace("'", "")
                for i, x in enumerate(pred_types):
                    type_encoding.add(f'type_pos({str_types}, {i}, {x}).')
            encoding.extend(type_encoding)

        for pred, xs in self.settings.directions.items():
            for i, v in xs.items():
                if v == '+':
                    encoding.append(f'direction_({pred}, {i}, in).')
                if v == '-':
                    encoding.append(f'direction_({pred}, {i}, out).')
        return encoding

    def _build_ordering_constraints(self, arities):
        order_cons = []
        max_arity = max(arities)

        for arity in range(2, max_arity + 1):
            xs1 = ','.join(f'V{i}' for i in range(arity))
            xs2 = ','.join(f'X{i}' for i in range(arity))

            if arity < max_arity:
                prefix = ','.join('0' for _ in range(arity, max_arity)) + ',' + xs1
            else:
                prefix = xs1

            order_cons.append(f'appears(({prefix})):- body_literal(_,_,_,({xs2})), ordered_vars(({xs2}), ({xs1})).')
            order_cons.append(f'var_tuple(({prefix})):- body_pred(P,{arity}), vars({arity},Vars), not bad_body(P,Vars), not type_mismatch(P,Vars), ordered_vars(Vars,OrderedVars), OrderedVars=({xs1}).')

            # padded membership is only read by seen_lower, via lower/2, which requires var_tuple/1
            # at max arity there is no padding, so the rule would be a tautology
            if arity < max_arity:
                order_cons.append(f'var_member(V,({prefix})):- var_tuple(({prefix})), var_member(V,({xs1})).')

        xs1 = ','.join(f'V{i}' for i in range(max_arity))
        for k in range(max_arity):
            xs2 = ','.join(f'V{i}' for i in range(k))
            if k > 0 and k < max_arity:
                xs2 += ','
            xs2 += ','.join(f'X{i}' for i in range(k, max_arity))
            order_cons.append(f'lower(({xs1}),({xs2})):- var_tuple(({xs1})), var_tuple(({xs2})), X{k} < V{k}.')

        for k in range(max_arity - 1):
            v0 = f'V{k}'
            v1 = f'V{k+1}'
            # variable ids are contiguous, so some id lies strictly between v0 and v1 iff v0+1 < v1
            order_cons.append(f'gap_(({xs1}),{v1}-1):- var_tuple(({xs1})), {v0}+1 < {v1}.')

        order_cons.append(f'gap(({xs1}),V):- gap_(({xs1}), _), #max' + '{X :gap_((' + xs1 + '), X)} == V.')
        # the constraint below only reads seen_lower at the largest gap
        order_cons.append('seen_lower(Vars1,V):- gap(Vars1,V), lower(Vars1,Vars2), appears(Vars2), var_member(V,Vars2), not head_var(_,V).')
        order_cons.append(f':- appears(({xs1})), gap(({xs1}), V), not seen_lower(({xs1}),V), not head_var(_,V).')

        return order_cons

    def _build_caches(self):
        self.symbol_to_literal = {}
        cache_signatures = (
            ('body_literal', 4),
            ('at_most', 1),
        )
        for name, arity in cache_signatures:
            for sym_atom in self.solver.symbolic_atoms.by_signature(name, arity):
                sym = sym_atom.symbol
                args = tuple(_unpack_symbol(a) for a in sym.arguments)
                self.cached_clingo_atoms[(True, name, args)] = sym_atom.literal
                if name == 'body_literal':
                    raw_args = sym.arguments
                    predicate = raw_args[1].name
                    atom_args = tuple(raw_args[3].arguments)
                    self.symbol_to_literal[sym] = self.settings.cached_literals[predicate, atom_args]

    def get_prog(self):
        handle = iter(self.solver.solve(yield_=True))
        head = self.settings.head_literal
        gen_timer = stats.duration('generate')
        symbol_to_literal = self.symbol_to_literal

        while True:
            with gen_timer:
                model = next(handle, None)
                if model is None:
                    return
                self.model = model
                shown = model.symbols(shown=True)
                # a program is one rule, therefore its size is the number of body literals plus one
                model_size = len(shown) + 1
                if model_size > self.current_size:
                    self.current_size = model_size
                    # the current model is not checked against the new constraints, so at most one redundant program is tested per size
                    self._flush_deferred_constraints()
                rule = head, frozenset([symbol_to_literal[atom] for atom in shown])
            yield frozenset((rule,))

    def _flush_deferred_constraints(self):
        """add the deferred constraints that apply at the current size"""
        add_nogood = self.model.context.add_nogood
        for size in [s for s in self.deferred_cons if s <= self.current_size]:
            for prog in self.deferred_cons.pop(size):
                for ground_body in self.find_variants(next(iter(prog))):
                    add_nogood(ground_body)

    def prune_size(self, size):
        if size in self.pruned_sizes:
            return
        self.pruned_sizes.add(size)
        atom = self.cached_clingo_atoms.get((True, 'at_most', (size - 2,)))
        if atom:
            self.model.context.add_nogood([-atom])

    def constrain(self, cons):
        add_nogood = self.model.context.add_nogood
        for xs in cons:
            con_type = xs[0]
            con_prog = xs[1]
            con_size = xs[2] if len(xs) > 2 else None
            if con_type == SPECIALISATION:
                ground_cons = self.build_specialisation_constraint(con_prog, con_size)
            elif con_type == UNSAT:
                ground_cons = self.unsat_constraint(con_prog)
            elif con_type in (BANISH, GENERALISATION):
                ground_cons = self.build_generalisation_constraint(con_prog, con_size)
            for ground_body in ground_cons:
                add_nogood(ground_body)

    def unsat_constraint(self, body):
        if len(self.settings.body_types) == 0:
            body = _remap_body_variables(body)
        cache = self.cached_clingo_atoms
        for assignment in self.find_deep_bindings(body):
            rule = []
            for pred, args in body:
                args2 = tuple(assignment[x] for x in args)
                clingo_literal = cache.get((True, 'body_literal', (0, pred, len(args), args2)))
                if clingo_literal is None:
                    break
                rule.append(clingo_literal)
            else:
                yield rule

    def build_specialisation_constraint(self, prog, size=None):
        # no size literal is needed because every remaining model has size >= current_size
        if size is None or size <= self.current_size:
            return self.find_variants(next(iter(prog)))
        # ignore larger sizes because a rule has size at most max_body + 1
        if size <= self.settings.max_body + 1:
            self.deferred_cons[size].append(prog)
        return ()

    def build_generalisation_constraint(self, prog, size=None):
        # sized generalisation constraints only occur with recursion or predicate invention, which this generator never handles
        assert size is None
        rule = next(iter(prog))
        num_literals = len(rule[1])
        for body in self.find_variants(rule, max_rule_vars=True):
            if len(body) < self.settings.max_body:
                body.append(self.cached_clingo_atoms[(True, 'at_most', (len(body),))])
            yield body

    def find_variants(self, rule, max_rule_vars=False):
        head, body = rule
        body_vars = {x for literal in body for x in literal.arguments if x >= len(head.arguments)}
        if max_rule_vars:
            var_range = range(len(head.arguments), len(body_vars | set(head.arguments)))
        else:
            var_range = range(len(head.arguments), self.settings.max_vars)
        cache_get = self.cached_clingo_atoms.get
        body_list = [(lit.predicate, lit.arguments, len(lit.arguments)) for lit in body]
        for xs in permutations(var_range, len(body_vars)):
            xs = head.arguments + xs
            new_body = []
            for pred, args, arity in body_list:
                new_args = tuple(xs[arg] for arg in args)
                clingo_literal = cache_get((True, 'body_literal', (0, pred, arity, new_args)))
                if clingo_literal is None:
                    break
                new_body.append(clingo_literal)
            else:
                yield new_body

    def find_deep_bindings(self, body):
        head_types = self.settings.head_types
        body_types = self.settings.body_types

        if len(body_types) == 0 or head_types is None:
            num_vars = len({var for atom in body for var in atom.arguments})
            for xs in permutations(range(self.settings.max_vars), num_vars):
                yield {i: xs[i] for i in range(num_vars)}
            return

        var_type_lookup = {i: t for i, t in enumerate(head_types)}
        head_vars = set(range(len(self.settings.head_literal.arguments)))
        body_vars = set()

        for pred, args in body:
            for i, x in enumerate(args):
                body_vars.add(x)
                if x not in head_vars and pred in body_types:
                    var_type_lookup[x] = body_types[pred][i]

        bad_type_matching = {
            (x, y)
            for x in body_vars if x in var_type_lookup
            for y in head_vars if y in var_type_lookup
            if var_type_lookup[x] != var_type_lookup[y]
        }

        lookup = {x: i for i, x in enumerate(body_vars)}
        for xs in permutations(range(self.settings.max_vars), len(lookup)):
            assignment = {}
            for x in body_vars:
                v = xs[lookup[x]]
                if (x, v) in bad_type_matching:
                    break
                assignment[x] = v
            else:
                yield assignment
