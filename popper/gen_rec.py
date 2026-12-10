import re
from pysat.card import *
import clingo
import operator
import numbers
from importlib import resources
from collections import defaultdict
from . util import rule_is_recursive, GENERALISATION, SPECIALISATION, UNSAT, REDUNDANCY_CONSTRAINT1, REDUNDANCY_CONSTRAINT2, TMP_ANDY, BANISH, Literal, var_pos_rules
from clingo import Function, Number, Tuple_
from itertools import permutations
from . import stats

DEFAULT_HEURISTIC = """
#heuristic size(N). [1000-N,true]
"""

def arg_to_symbol(arg):
    if isinstance(arg, tuple):
        return Tuple_(tuple(arg_to_symbol(a) for a in arg))
    if isinstance(arg, numbers.Number):
        return Number(arg)
    if isinstance(arg, str):
        return Function(arg)

def atom_to_symbol(pred, args):
    xs = tuple(arg_to_symbol(arg) for arg in args)
    return Function(name = pred, arguments = xs)

class Generator:

    def __init__(self, settings, state, bkcons=[]):
        self.state = state
        self.settings = settings
        self.seen_handles = set()
        self.seen_once = set()
        self.queued_handles = set()
        self.assigned = {}
        self.seen_symbols = {}
        self.cached_clingo_atoms = {}
        self.handle = None
        self.cached_handles = {}
        self.pruned_sizes = set()


        self.debug = defaultdict(set)

        # handles for rules that are minimal and unsatisfiable
        self.bad_handles = set()
        # new rules added to the solver, such as: seen(id):- head_literal(...), body_literal(...)

        self.new_seen_rules = set()
        self.new_ground_cons = set()

        encoding = []
        alan = resources.files(__package__).joinpath("lp/alan-rec.pl").read_text()
        encoding.append(alan)

        with open(settings.bias_file) as f:
            bias_text = f.read()
        bias_text = re.sub(r'max_vars\(\d*\).','', bias_text)
        bias_text = re.sub(r'max_body\(\d*\).','', bias_text)
        bias_text = re.sub(r'max_clauses\(\d*\).','', bias_text)
        for p, a in self.settings.pointless:
            bias_text = re.sub(rf'body_pred\({p},\s*{a}\)\.', '', bias_text)
            bias_text = re.sub(rf'constant\({p},.*?\).*', '', bias_text, flags=re.MULTILINE)
        encoding.append(bias_text)
        encoding.append(f'max_clauses({settings.max_rules}).')
        encoding.append(f'max_body({settings.max_body}).')
        encoding.append(f'max_vars({settings.max_vars}).')
        assert(settings.recursion_enabled)

        # ADD VARS, DIRECTIONS, AND TYPES
        head_arity = len(settings.head_literal.arguments)
        encoding.append(f'head_vars({head_arity}, {tuple(range(head_arity))}).')
        arities = set(a for p, a in self.settings.body_preds)
        arities.add(head_arity)
        for arity in arities:
            for xs in permutations(range(settings.max_vars), arity):
                encoding.append(f'vars({arity}, {tuple(xs)}).')
                encoding.append(f'ordered_vars({tuple(xs)},{tuple(sorted(xs))}).')
        encoding.extend(var_pos_rules(arities))

        if settings.head_types:
            type_encoding = set()
            head_str_types = str(tuple(settings.head_types)).replace("'", "")
            for i, x in enumerate(settings.head_types):
                type_encoding.add(f'type_pos({head_str_types}, {i}, {x}).')
            for pred, pred_types in settings.body_types.items():
                str_types = str(tuple(pred_types)).replace("'", "")
                for i, x in enumerate(pred_types):
                    type_encoding.add(f'type_pos({str_types}, {i}, {x}).')
            encoding.extend(type_encoding)

        for pred, xs in settings.directions.items():
            for i, v in xs.items():
                if v == '+':
                    encoding.append(f'direction_({pred}, {i}, in).')
                if v == '-':
                    encoding.append(f'direction_({pred}, {i}, out).')


        assert(not settings.pi_enabled)

        if settings.noisy:
            encoding.append("""
            program_bounds(0..K):- max_size(K).
            program_size_at_least(M):- size(N), program_bounds(M), M <= N.
            """)

        # if settings.bkcons:
        encoding.extend(bkcons)
        encoding.extend(self._build_ordering_constraints(arities))

        assert(not settings.single_solve)


        encoding = '\n'.join(encoding)

        solver = clingo.Control(['--trans-ext=no', '-Wnone'])
        NUM_OF_LITERALS = """
        %%% External atom for number of literals in the program %%%%%
        #external size_in_literals(n).
        :-
            size_in_literals(n),
            not size(n).
        """
        solver.add('number_of_literals', ['n'], NUM_OF_LITERALS)

        solver.configuration.solve.models = 0
        solver.add('base', [], encoding)
        solver.ground([('base', [])])
        self.solver = solver
        self._build_caches()

    def _build_caches(self):
        self.valid_body_literals = set()
        seen_symbols = self.seen_symbols
        for sym_atom in self.solver.symbolic_atoms.by_signature('body_literal', 4):
            a = sym_atom.symbol.arguments
            key = (a[0].number, a[1].name, a[2].number, tuple(v.number for v in a[3].arguments))
            self.valid_body_literals.add(key)
            seen_symbols[('body_literal', key)] = sym_atom.literal
        for sym_atom in self.solver.symbolic_atoms.by_signature('body_size', 2):
            a = sym_atom.symbol.arguments
            seen_symbols[('body_size', (a[0].number, a[1].number))] = sym_atom.literal
        for name in ('clause', 'size', 'program_size_at_least'):
            for sym_atom in self.solver.symbolic_atoms.by_signature(name, 1):
                a = sym_atom.symbol.arguments
                seen_symbols[(name, (a[0].number,))] = sym_atom.literal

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

            order_cons.append(f'appears(Rule,({prefix})):- body_literal(Rule,_,_,({xs2})), ordered_vars(({xs2}), ({xs1})).')
            order_cons.append(f'var_tuple(({prefix})):- body_aux(P,{arity}), vars({arity},Vars), not bad_body(P,{arity},Vars), not type_mismatch(P,Vars), ordered_vars(Vars,OrderedVars), OrderedVars=({xs1}).')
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
        order_cons.append('seen_lower(Rule,Vars1,V):- gap(Vars1,V), lower(Vars1,Vars2), appears(Rule,Vars2), var_member(V,Vars2), not is_head_var(V).')
        order_cons.append(f':- appears(Rule,({xs1})), gap(({xs1}), V), not seen_lower(Rule,({xs1}),V), not is_head_var(V).')

        return order_cons

    def get_prog(self):
        size = 2
        while True:
            if size > self.state.max_literals:
                return
            with stats.duration('init'):
                self.update_solver(size)
            size += 1

            while True:
                with stats.duration('generate'):
                    if self.handle is None:
                        self.handle = iter(self.solver.solve(yield_ = True))
                    self.model = next(self.handle, None)
                    if self.model is None:
                        break
                    atoms = self.model.symbols(shown=True)
                yield self.parse_model_recursion(atoms)


    def gen_symbol(self, literal, backend):
        _sign, pred, args = literal
        k = (pred, args)
        symbol = self.seen_symbols.get(k)
        if symbol is None:
            symbol = backend.add_atom(atom_to_symbol(pred, args))
            self.seen_symbols[k] = symbol
        return symbol

    def parse_model_recursion(self, model):
        settings = self.settings
        rule_index_to_body = defaultdict(set)
        head = settings.head_literal
        cached_literals = settings.cached_literals

        for atom in model:
            args = atom.arguments
            rule_index = args[0].number
            predicate = args[1].name
            atom_args = tuple(args[3].arguments)
            literal = cached_literals[(predicate, atom_args)]
            rule_index_to_body[rule_index].add(literal)

        prog = []
        for rule_index, body in rule_index_to_body.items():
            body = frozenset(body)
            rule = head, body
            prog.append((rule))

        return frozenset(prog)

    def parse_model_single_rule(self, model):
        settings = self.settings
        head = settings.head_literal
        body = set()
        cached_literals = settings.cached_literals
        for atom in model:
            args = atom.arguments
            predicate = args[1].name
            atom_args = tuple(args[3].arguments)
            literal = cached_literals[(predicate, atom_args)]
            body.add(literal)
        rule = head, frozenset(body)
        return frozenset([rule])

    def update_solver(self, size):
        self.update_number_of_literals(size)

        # rules to add via Clingo's backend interface
        to_add = []
        to_add.extend(([], x) for x in self.new_ground_cons)

        # new_seen_rules = set()

        # add handles for newly seen rules
        # for handle, rule in handles:
        for rule in self.new_seen_rules:
            # print(rule)
            head, body = rule
            head_pred, head_args = head
            new_head = (True, head_pred, head_args)
            new_body = frozenset((True, pred, args) for pred, args in body)
            to_add.append((new_head, new_body))

            if head_args[0] in self.debug:
                print('wtf???')
                print(head_args[0])
                print('NEW', rule)
                for x in self.debug[head_args[0]]:
                    print('OLD', x)
                assert(False)

            # print(head_args[0])

            # ADD SEEN HANDLE
            self.seen_handles.add(head_args[0])

        for rule in self.new_seen_rules:
            # print(rule)
            head, body = rule
            head_pred, head_args = head
            # new_head = (True, head_pred, head_args)
            # new_body = frozenset((True, pred, args) for pred, args in body)
            # to_add.append((new_head, new_body))
            self.debug[head_args[0]].add(rule)


        with self.solver.backend() as backend:
            for head, body in to_add:
                head_literal = []
                if head:
                    head_literal = [self.gen_symbol(head, backend)]
                body_lits = []
                for literal in body:
                    sign, _pred, _args = literal
                    symbol = self.gen_symbol(literal, backend)
                    body_lits.append(symbol if sign else -symbol)
                backend.add_rule(head_literal, body_lits)

        # self.seen_handles.update(new_seen_rules)
        # RESET SO WE DO NOT KEEP ADDING THEM
        self.new_ground_cons = set()
        self.new_seen_rules = set()

        self.handle = iter(self.solver.solve(yield_ = True))

    def update_number_of_literals(self, size):
        # 1. Release those that have already been assigned
        for atom, truth_value in self.assigned.items():
            if atom[0] == 'size_in_literals' and truth_value:
                if atom[1] == size:
                    continue
                self.assigned[atom] = False
                symbol = clingo.Function('size_in_literals', [clingo.Number(atom[1])])
                self.solver.release_external(symbol)

        # 2. Ground the new size
        self.solver.ground([('number_of_literals', [clingo.Number(size)])])

        # 3. Assign the new size
        self.assigned[('size_in_literals', size)] = True

        # @NOTE: Everything passed to Clingo must be Symbol. Refactor after
        # Clingo updates their cffi API
        symbol = clingo.Function('size_in_literals', [clingo.Number(size)])
        self.solver.assign_external(symbol, True)

    def prune_size(self, size):
        if size in self.pruned_sizes:
            return
        self.pruned_sizes.add(size)
        lit = self.seen_symbols.get(('size', (size,)))
        if lit is not None:
            self.model.context.add_nogood([lit])

    def constrain(self, tmp_new_cons):
        new_cons = set()
        persist_cons = set()

        for xs in tmp_new_cons:
            con_type = xs[0]
            con_prog = xs[1]

            if con_type == GENERALISATION:
                con_size = None
                if self.settings.noisy and len(xs)>2:
                    con_size = xs[2]
                persist = len(con_prog) == 1
                xs = set(self.build_generalisation_constraint3(con_prog, con_size, add_seen=persist))
                new_cons.update(xs)
                if persist:
                    persist_cons.update(xs)
            elif con_type == SPECIALISATION:
                con_size = None
                if self.settings.noisy and len(xs)>2:
                    con_size = xs[2]
                xs = set(self.build_specialisation_constraint3(con_prog, con_size))
                new_cons.update(xs)
                persist_cons.update(xs)
            elif con_type == UNSAT:
                xs = set(self.unsat_constraint2(con_prog))
                new_cons.update(xs)
                persist_cons.update(xs)
            elif con_type == REDUNDANCY_CONSTRAINT1:
                xs = set(self.redundancy_constraint1(con_prog))
                new_cons.update(xs)
                persist_cons.update(xs)
            elif con_type == REDUNDANCY_CONSTRAINT2:
                if len(con_prog) == 1:
                    # always sent with REDUNDANCY_CONSTRAINT1, which adds the same nogoods
                    continue
                xs = set(self.build_specialisation_constraint3(con_prog))
                new_cons.update(xs)
                persist_cons.update(xs)
            elif con_type == TMP_ANDY:
                assert(False)
            elif con_type == BANISH:
                xs = set(self.build_banish_constraint(con_prog, add_seen=False))
                new_cons.update(xs)

        tmp = self.model.context.add_nogood
        seen_get = self.seen_symbols.get

        for ground_body in new_cons:
            nogood = []
            for sign, pred, args in ground_body:
                lit = seen_get((pred, args))
                if lit is None:
                    if sign:
                        break
                    continue
                nogood.append(lit if sign else -lit)
            else:
                tmp(nogood)

        # add ground cons
        self.new_ground_cons.update(persist_cons)

    def make_rule_handle(self, rule):
        cached_handles = self.cached_handles
        if rule in cached_handles:
            return cached_handles[rule]
        handle = f'r{len(cached_handles)}'
        cached_handles[rule] = handle
        return handle

    def _maybe_queue_seen_rule(self, handle, rule, is_rec):
        if handle in self.seen_handles or handle in self.queued_handles:
            return
        if handle in self.seen_once:
            self.queued_handles.add(handle)
            self.new_seen_rules.update(self.build_seen_rule2(rule, is_rec))
        else:
            self.seen_once.add(handle)

    def build_specialisation_constraint3(self, prog, size=None):

        if len(prog) == 1:
            rule = list(prog)[0]
            head, body = rule
            handle = self.make_rule_handle(rule)
            if handle in self.seen_handles:
                con = []
                con.append((True, 'seen_rule', (handle, 0)))
                con.append((False, 'clause', (1, )))
                if size:
                    con.append((True, 'program_size_at_least', (size,)))
                yield frozenset(con)
                return

            for variant in self.find_variants3(rule):
                con = []
                con.extend(variant)
                con.append((False, 'clause', (1, )))
                if size:
                    con.append((True, 'program_size_at_least', (size,)))
                yield frozenset(con)
            return

        base = [rule for rule in prog if not rule_is_recursive(rule)][0]

        bases = []
        handle = self.make_rule_handle(base)
        if handle in self.seen_handles:
            bases.append(frozenset([(True, 'seen_rule', (handle, 0))]))
        else:
            self._maybe_queue_seen_rule(handle, base, False)
            for body in self.find_variants3(base, ruleid=0):
                body = list(body)
                bases.append(frozenset(body))

        recs = []
        rec = [rule for rule in prog if rule_is_recursive(rule)][0]
        handle = self.make_rule_handle(rec)
        if handle in self.seen_handles:
            recs.append(frozenset([(True, 'seen_rule', (handle, 1))]))
        else:
            self._maybe_queue_seen_rule(handle, rec, True)
            for body in self.find_variants3(rec, ruleid=1):
                body = list(body)
                recs.append(frozenset(body))

        for r1 in bases:
            for r2 in recs:
                if not size:
                    yield r1 | r2
                else:
                    yield r1 | r2 | {(True, 'program_size_at_least', (size,))}
                    # yield frozenset(con)

    def build_generalisation_constraint3(self, prog, size=None, add_seen=True):

        if len(prog) == 1:
            rule = list(prog)[0]
            head, body = rule
            handle = self.make_rule_handle(rule)

            if handle in self.seen_handles:
                con = []
                con.append((True, 'seen_rule', (handle, 0)))
                con.append((True, 'body_size', (0, len(body))))
                if size:
                    con.append((True, 'program_size_at_least', (size,)))
                yield frozenset(con)
                return

            for variant in self.find_variants3(rule, max_rule_vars=True):
                con = []
                con.extend(variant)
                con.append((True, 'body_size', (0, len(body))))
                if size:
                    con.append((True, 'program_size_at_least', (size,)))
                yield frozenset(con)
            return

        base = [rule for rule in prog if not rule_is_recursive(rule)][0]
        _base_head, base_body = base

        bases = []
        handle = self.make_rule_handle(base)
        if handle in self.seen_handles:
            con = []
            con.append((True, 'seen_rule', (handle, 0)))
            con.append((True, 'body_size', (0, len(base_body))))
            bases.append(frozenset(con))
        else:
            if add_seen:
                self.new_seen_rules.update(self.build_seen_rule2(base, False))
            for variant in self.find_variants3(base, ruleid=0, max_rule_vars=True):
                con = []
                con.extend(variant)
                con.append((True, 'body_size', (0, len(base_body))))
                bases.append(frozenset(con))

        rec = [rule for rule in prog if rule_is_recursive(rule)][0]
        _rec_head, rec_body = rec
        recs = []
        handle = self.make_rule_handle(rec)
        if handle in self.seen_handles:
            con = []
            con.append((True, 'seen_rule', (handle, 1)))
            con.append((True, 'body_size', (1, len(rec_body))))
            recs.append(frozenset(con))
        else:
            if add_seen:
                self.new_seen_rules.update(self.build_seen_rule2(rec, True))
            for variant in self.find_variants3(rec, ruleid=1, max_rule_vars=True):
                con = []
                con.extend(variant)
                con.append((True, 'body_size', (1, len(rec_body))))
                recs.append(frozenset(con))

        for r1 in bases:
            for r2 in recs:
                # con = r1 | r2
                if not size:
                    yield r1 | r2
                else:
                    # con.add()
                    yield r1 | r2 | {(True, 'program_size_at_least', (size,))}


    def build_banish_constraint(self, prog, add_seen=True):

        if len(prog) == 1:
            rule = list(prog)[0]
            head, body = rule
            handle = self.make_rule_handle(rule)
            if handle in self.seen_handles:
                con = []
                con.append((True, 'seen_rule', (handle, 0)))
                con.append((True, 'body_size', (0, len(body))))
                con.append((False, 'clause', (1, )))
                yield frozenset(con)
                return

            if add_seen:
                self.new_seen_rules.update(self.build_seen_rule2(rule, False))

            for variant in self.find_variants3(rule, max_rule_vars=True):
                con = []
                con.extend(variant)
                con.append((True, 'body_size', (0, len(body))))
                con.append((False, 'clause', (1, )))
                yield frozenset(con)
            return

        base = [rule for rule in prog if not rule_is_recursive(rule)][0]
        _base_head, base_body = base

        bases = []
        handle = self.make_rule_handle(base)
        if handle in self.seen_handles:
            con = []
            con.append((True, 'seen_rule', (handle, 0)))
            con.append((True, 'body_size', (0, len(base_body))))
            bases.append(frozenset(con))
        else:
            if add_seen:
                self.new_seen_rules.update(self.build_seen_rule2(base, False))
            for variant in self.find_variants3(base, ruleid=0, max_rule_vars=True):
                con = []
                con.extend(variant)
                con.append((True, 'body_size', (0, len(base_body))))
                bases.append(frozenset(con))

        rec = [rule for rule in prog if rule_is_recursive(rule)][0]
        _rec_head, rec_body = rec
        recs = []
        handle = self.make_rule_handle(rec)
        if handle in self.seen_handles:
            con = []
            con.append((True, 'seen_rule', (handle, 1)))
            con.append((True, 'body_size', (1, len(rec_body))))
            recs.append(frozenset(con))
        else:
            if add_seen:
                self.new_seen_rules.update(self.build_seen_rule2(rec, True))
            for variant in self.find_variants3(rec, ruleid=1, max_rule_vars=True):
                con = []
                con.extend(variant)
                con.append((True, 'body_size', (1, len(rec_body))))
                recs.append(frozenset(con))

        for r1 in bases:
            for r2 in recs:
                yield r1 | r2

    def find_variants3(self, rule, ruleid=0, max_rule_vars=False):
        head, body = rule
        head_arity = len(self.settings.head_literal.arguments)
        body_vars = frozenset(x for literal in body for x in literal.arguments if x >= head_arity)
        if max_rule_vars:
            subset = range(len(head.arguments), len(body_vars | set(head.arguments)))
        else:
            subset = range(len(head.arguments), self.settings.max_vars)
        valid_lits = self.valid_body_literals
        for xs in permutations(subset, len(body_vars)):
            xs = head.arguments + xs
            new_body = []
            for pred, args in body:
                new_args = tuple(xs[arg] for arg in args)
                key = (ruleid, pred, len(new_args), new_args)
                if key not in valid_lits:
                    break
                new_body.append((True, 'body_literal', key))
            else:
                yield frozenset(new_body)

    def build_seen_rule2(self, rule, is_rec):
        pi = self.settings.pi_enabled

        handle = self.make_rule_handle(rule)
        head, body = rule

        head_vars = set(head.arguments)
        body_vars = set(x for atom in body for x in atom.arguments if x not in head_vars)

        possible_values = list(range(len(head_vars), self.settings.max_vars))
        perms = list(permutations(possible_values, len(body_vars)))
        indexes = {x:i for i, x in enumerate(list(body_vars))}

        ground_head_args = tuple(range(len(head_vars)))
        valid_lits = self.valid_body_literals

        out = []
        for rule_id in range(self.settings.max_rules):
            if is_rec and rule_id == 0:
                continue
            # new_head = (True, 'seen_rule', (handle, rule_id))
            new_head = ('seen_rule', (handle, rule_id))
            for xs in perms:
                new_body = []
                if pi:
                    new_body.append(('head_literal', (rule_id, head.predicate, len(head.arguments), ground_head_args)))
                for pred, args in body:
                    new_args = tuple(x if x in head_vars else xs[indexes[x]] for x in args)
                    key = (rule_id, pred, len(args), new_args)
                    if key not in valid_lits:
                        break
                    new_body.append(('body_literal', key))
                else:
                    new_rule = (new_head, frozenset(new_body))
                    out.append(new_rule)
        return frozenset(out)

    # only works with single rule programs
    # if a single rule R is unsatisfiable, then for R to appear in an optimal solution H it must be the case that H has a recursive rule that does not specialise R
    def redundancy_constraint1(self, prog):
        rule = list(prog)[0]
        handle = self.make_rule_handle(rule)
        if handle in self.seen_handles:
            # assert(False)
            pass
            # AC: THIS CONDITION FAILS BUT I CANNOT REMEMBER WHY

        head, body_ = rule

        for body in self.find_variants3(rule, 0):
            body = list(body)
            body.append((False, 'clause', (1,)))
            yield frozenset(body)

        for ruleid in range(1, self.settings.max_rules):
            for body in self.find_variants3(rule, ruleid):
                yield frozenset(body)

    def unsat_constraint2(self, body):
        # if no types, remap variables
        if len(self.settings.body_types) == 0:
            _, body = canonicalise((None, body))

        assignments = list(self.find_deep_bindings4(body))
        valid_lits = self.valid_body_literals
        for rule_id in range(self.settings.max_rules):
            for assignment in assignments:
                rule = []
                for pred, args in body:
                    args2 = tuple(assignment[x] for x in args)
                    key = (rule_id, pred, len(args), args2)
                    if key not in valid_lits:
                        break
                    rule.append((True, 'body_literal', key))
                else:
                    yield frozenset(rule)

    def find_deep_bindings4(self, body):
        head_types = self.settings.head_types
        body_types = self.settings.body_types

        # if no types, find all permutations of variables
        if len(body_types) == 0 or head_types is None:
            num_vars = len({var for atom in body for var in atom.arguments})
            for xs in permutations(range(self.settings.max_vars), num_vars):
                x = {i:xs[i] for i in range(num_vars)}
                yield x
            return

        # if there are types, only find type-safe permutations
        var_type_lookup = {i:head_type for i, head_type in enumerate(head_types)}

        head_vars = set(range(len(self.settings.head_literal.arguments)))
        body_vars = set()

        for pred, args in body:
            for i, x in enumerate(args):
                body_vars.add(x)
                if x in head_vars:
                    continue
                if pred in body_types:
                    var_type_lookup[x] = body_types[pred][i]

        # prohibit bad type matchings
        bad_type_matching = set()
        for x in body_vars:
            if x not in var_type_lookup:
                continue
            for y in head_vars:
                if y not in var_type_lookup:
                    continue
                if var_type_lookup[x] == var_type_lookup[y]:
                    continue
                k = (x, y)
                bad_type_matching.add(k)

        lookup = {x:i for i, x in enumerate(body_vars)}

        for xs in permutations(range(self.settings.max_vars), len(lookup)):
            assignment = {}
            bad = False
            for x in body_vars:
                v = xs[lookup[x]]
                if (x, v) in bad_type_matching:
                    bad = True
                    break
                assignment[x] = v
            if bad:
                continue
            yield assignment

def canonicalise(rule):
    head, body = rule
    head_vars = set()

    if head:
        head_vars.extend(head.arguments)

    next_var = len(head_vars)
    lookup = {i:i for i in head_vars}

    new_body = set()
    for atom in body:
        new_args = []
        for var in atom.arguments:
            if var not in lookup:
                lookup[var] = next_var
                next_var+=1
            new_args.append(lookup[var])
        new_atom = Literal(atom.predicate, tuple(new_args))
        new_body.add(new_atom)

    return head, frozenset(new_body)
