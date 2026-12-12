import os
from importlib import resources
from janus_swi import query_once, consult
from functools import cache, lru_cache
from contextlib import contextmanager
from . util import order_prog, prog_is_recursive, rule_is_recursive, calc_rule_size, calc_prog_size, format_rule, Literal, mdl_score, order_rule, canonicalise, canonicalise_prog_hash, has_valid_directions
from . bkcons import deduce_neg_example_recalls
from bitarray import frozenbitarray
from bitarray.util import ones, zeros
from itertools import combinations
from typing import NamedTuple
from . import logger
import numpy as np
from . compact_hash import CompactHashTable, IndexedInternPool

# MAXIMUM PROLOG INFERENCES FOR A RECURSIVE HYPOTHESIS
EVAL_INFERENCE_LIMIT = 5000
COMPACT_CACHE_EXPECTED_ENTRIES = 1_000_000

def compact_capacity_for_entries(expected_entries):
    return (expected_entries * 4) // 3 + 1

# should be immutable
class TestResult(NamedTuple):
    tp: int
    fn: int
    tn: int
    fp: int
    pos_covered : frozenbitarray
    neg_covered : frozenbitarray
    inconsistent: bool
    conf_matrix: tuple
    mdl: int = None
    too_few_tp: bool = False
    too_many_fp: bool = False
    subsumed: bool = None

def bool_query(query):
    return query_once('term_string(_G, QStr), call(_G)', {'QStr': query})['truth']

@cache
def format_literal_janus(literal):
    args = ','.join(f'_V{i}' for i in literal.arguments)
    return f'{literal.predicate}({args})'

def rule_has_redundant_literal(rule):
    head, body = rule
    if len({lit.predicate for lit in body}) == len(body):
        return False
    lits = tuple(format_literal_janus(lit) for lit in body)
    if head:
        lits = (f"not_{format_literal_janus(head)}",) + lits
    lits_str = f"[{','.join(lits)}]"
    return query_once('redundant_literal_str(S)', {'S': lits_str})['truth']

def frozen_bits_from_indices(size, indices):
    bits = zeros(size)
    bits[indices] = 1
    return frozenbitarray(bits)

class Tester():

    @lru_cache(50_000)
    def parse_rule(self, rule):
        head, ordered_body = order_rule(rule, self.settings)
        atom_str = format_literal_janus(head) if head else ""
        body_str = ','.join(format_literal_janus(lit) for lit in ordered_body)
        return atom_str, body_str

    @lru_cache(50_000)
    def parse_body(self, body):
        return self.parse_rule((None, body))[1]

    @lru_cache(50_000)
    def _body_info(self, body):
        # Cache the ordered literal strings, full joined body, and the earliest
        # literal index that binds each variable so is_neg_reducible can place
        # `\+ literal` right after all of its arguments become ground.
        _, ordered_body = order_rule((None, body), self.settings)
        literal_strs = tuple(format_literal_janus(lit) for lit in ordered_body)
        full_body_str = ','.join(literal_strs)
        var_first_bound_pos = {}
        for idx, lit in enumerate(ordered_body):
            for var in lit.arguments:
                if var not in var_first_bound_pos:
                    var_first_bound_pos[var] = idx
        return literal_strs, full_body_str, var_first_bound_pos

    def __init__(self, settings, state):
        self.settings = settings
        self.state = state

        bk_pl_path = self.settings.bk_file
        exs_pl_path = self.settings.ex_file
        test_pl_path = str(resources.files(__package__).joinpath("lp/test.pl"))

        # set by enable_tabling, once get_bk_cons has decided whether the BK is datalog
        self.tabled = False

        if not settings.pi_enabled:
            self._consult_head_hooks()

        # test_ex/1 is called once per example, so pick its definition once here:
        # a step limit only when recursion is enabled (recursive programs can loop)
        if settings.recursion_enabled:
            consult('test_ex', f'test_ex(X) :- call_with_inference_limit(X, {EVAL_INFERENCE_LIMIT}, R), R \\== inference_limit_exceeded, !.')
        else:
            consult('test_ex', 'test_ex(X) :- call(X), !.')

        for x in [bk_pl_path, test_pl_path]:
            if os.name == 'nt': # if on Windows, SWI requires escaped directory separators
                x = x.replace('\\', '\\\\')
            logger.info(f'Consulting {x}')
            consult(x)

        logger.info(f'Loading examples')
        query_once('load_example_file(Path)', {'Path': exs_pl_path})

        neg_literal = Literal('neg_fact', tuple(range(len(self.settings.head_literal.arguments))))
        self.neg_fact_str = format_literal_janus(neg_literal)
        self.neg_literal_set = frozenset([neg_literal])

        q = 'findall(_Atom2, (neg_index(_K, _Atom1), term_string(_Atom1, _Atom2)), S)'
        res = query_once(q)['S']
        atoms = []
        for x in res:
            x = x[:-1].split('(')[1].split(',')
            atoms.append(x)

        if atoms:
            try:
                logger.info(f'Deducing neg example recalls')
                deduce_neg_example_recalls(settings, atoms)
            except Exception as e:
                print(e)

        logger.info(f'Determining number of examples')
        counts = query_once('example_counts(NumPos, NumNeg)')
        self.num_pos = counts['NumPos']
        self.num_neg = counts['NumNeg']

        self.pos_examples_ = ones(self.num_pos)
        self.empty_pos_covered = frozenbitarray(self.num_pos)
        self.empty_neg_covered = frozenbitarray(self.num_neg)
        compact_cache_capacity = compact_capacity_for_entries(COMPACT_CACHE_EXPECTED_ENTRIES)
        self.compact_pos_covered = CompactHashTable(np.int32, compact_cache_capacity)
        self.compact_prog_inconsistent = CompactHashTable(np.uint8, compact_cache_capacity)
        self._intern_pool = IndexedInternPool()

    def _store_pos_covered(self, prog_hash, pos_indices):
        if not pos_indices:
            idx = self._intern_pool.intern(self.empty_pos_covered)
            self.compact_pos_covered[prog_hash] = idx
            return self.empty_pos_covered
        pos_covered = frozen_bits_from_indices(self.num_pos, pos_indices)
        idx = self._intern_pool.intern(pos_covered)
        self.compact_pos_covered[prog_hash] = idx
        return self._intern_pool.lookup(idx)

    # main entry point for calling prolog without noise and we call this method for every program
    def test_prog(self, prog, prog_size=None, subsumer=None):
        inconsistent = False
        subsumed = None

        if len(prog) > 1:
            prog_hash = canonicalise_prog_hash(prog, self.settings.max_vars)
            idx = self.compact_pos_covered.get(prog_hash, -1)
            inc_cached = self.compact_prog_inconsistent.get(prog_hash) if self.num_neg > 0 else 0
            need_pos = idx < 0
            need_neg = self.num_neg > 0 and inc_cached is None
            if need_pos or need_neg:
                with self.using(prog):
                    if need_pos:
                        pos_covered = self._store_pos_covered(prog_hash, query_once('pos_covered(S)')['S'])
                    else:
                        pos_covered = self._intern_pool.lookup(idx)
                    if need_neg:
                        inconsistent = query_once('inconsistent')['truth']
                        self.compact_prog_inconsistent[prog_hash] = int(inconsistent)
                    else:
                        inconsistent = bool(inc_cached)
            else:
                pos_covered = self._intern_pool.lookup(idx)
                inconsistent = bool(inc_cached)
            tp = pos_covered.count(1)
        else:
            pos_covered = self._test_prog_pos(prog)
            tp = pos_covered.count(1)
            need_neg_test = self.num_neg > 0 and (
                tp >= self.state.min_pos_coverage if not (self.settings.recursion_enabled or self.settings.pi_enabled) else pos_covered.any()
            )
            if need_neg_test:
                # Skip negative test if already subsumed by clean rule(s) (never skip when tp == num_pos)
                if (
                    subsumer is not None
                    and tp < self.num_pos
                    and self.state.success_sets
                    and not self.settings.recursion_enabled
                    and not self.settings.pi_enabled
                    and not self.settings.joiner
                ):
                    subsumed = (
                        subsumer.check_subsumed(pos_covered, prog_size)
                        or subsumer.check_subsumed_by_two(pos_covered, prog_size)
                    )
                if not subsumed:
                    inconsistent = self.test_prog_inconsistent(prog)
        fn = self.num_pos - tp

        return TestResult(
            tp=tp,
            fn=fn,
            tn=None,
            fp=None,
            pos_covered=pos_covered,
            neg_covered=None,
            inconsistent=inconsistent,
            conf_matrix=(tp, fn, None, None),
            subsumed=subsumed
        )

    # main entry point for calling prolog with noise
    # we call this method for every noisy program
    def test_prog_noisy(self, prog, prog_size, subsumer=None):
        settings = self.settings
        neg_covered = None
        too_few_tp = False
        too_many_fp = False
        inconsistent = False
        subsumed = None

        if len(prog) == 1:
            # AC: we could push all this reasoning to Prolog to only need a single call
            pos_covered = self._test_prog_pos(prog)
            tp = pos_covered.count(1)

            if tp > prog_size:
                # Skip negative test if already subsumed by clean rule(s) (never skip when tp == num_pos)
                if (
                    subsumer is not None
                    and tp < self.num_pos
                    and self.state.success_sets
                    and not settings.recursion_enabled
                    and not settings.pi_enabled
                    and not settings.joiner
                ):
                    subsumed = (
                        subsumer.check_subsumed(pos_covered, prog_size)
                        or subsumer.check_subsumed_by_two(pos_covered, prog_size)
                    )

                if not subsumed:
                    # maximum size of specialisations allowed
                    max_k_neg1 = min(settings.max_body - (prog_size - 1), self.state.max_literals - prog_size)
                    # Negatives may already be covered by other selected rules.
                    # Only the incumbent gives a context-independent FP cutoff.
                    max_k_neg2 = self.state.best_hypothesis_mdl - prog_size
                    max_k_neg = max(max_k_neg1, max_k_neg2)
                    neg_covered = []
                    if self.num_neg > 0:
                        (rule,) = prog
                        atom_str, body_str = self.parse_rule(rule)
                        neg_covered = query_once('find_neg_firstn(K, R, S)', {'K': max_k_neg, 'R': f'{atom_str}:-{body_str}'})['S']
                    neg_covered = frozen_bits_from_indices(self.num_neg, neg_covered)
                    if neg_covered.count(1) == max_k_neg:
                        too_many_fp = True

                    inconsistent = neg_covered.any()
            else:
                too_few_tp = True
        else:
            pos_covered, neg_covered = self.test_prog_all(prog)
            inconsistent = neg_covered.any()
            tp = pos_covered.count(1)

        # Calculate final metrics
        fn = self.num_pos - tp
        fp = None
        tn = None
        mdl = None

        if not too_few_tp and not subsumed:
            fp = neg_covered.count(1)
            tn = self.num_neg - fp
            mdl = mdl_score(fn, fp, prog_size)

        return TestResult(
            tp=tp,
            fn=fn,
            tn=tn,
            fp=fp,
            pos_covered=pos_covered,
            neg_covered=neg_covered,
            inconsistent=inconsistent,
            conf_matrix=(tp, fn, tn, fp),
            mdl=mdl,
            too_few_tp=too_few_tp,
            too_many_fp=too_many_fp,
            subsumed=subsumed
        )

    def test_prog_inconsistent(self, prog):
        if self.num_neg == 0:
            return False

        prog_hash = canonicalise_prog_hash(prog, self.settings.max_vars)
        res = self.compact_prog_inconsistent.get(prog_hash)
        if res is not None:
            return bool(res)

        if len(prog) == 1:
            (rule,) = prog
            atom_str, body_str = self.parse_rule(rule)
            q = f'neg_index(_ID, {atom_str}), {body_str}'
            res = bool_query(q)
        else:
            res = self._query_prog(prog, 'inconsistent')['truth']

        self.compact_prog_inconsistent[prog_hash] = int(res)
        return res

    @lru_cache(50_000)
    def is_body_sat(self, body):
        return bool_query(self.parse_body(body))

    # used by the unsat core checker to see if a rule is satisfiable
    def is_sat(self, prog):

        prog_hash = canonicalise_prog_hash(prog, self.settings.max_vars)
        idx = self.compact_pos_covered.get(prog_hash, -1)
        if idx >= 0:
            pos_covered = self._intern_pool.lookup(idx)
            if self.settings.noisy:
                return pos_covered.count(1) > calc_prog_size(prog)
            if len(prog) == 1 and self.state.min_pos_coverage > 1:
                return pos_covered.count(1) >= self.state.min_pos_coverage
            # Noiseless multi-rule queries only require one positive.
            return pos_covered.any()

        if len(prog) == 1:
            (rule,) = prog
            head, _body = rule
            head_str = format_literal_janus(head)
            _, ordered_body = self.parse_rule(rule)

            if self.settings.noisy:
                return query_once('pos_succeeds_k(R, K)', {'R': f'{head_str}:-{ordered_body}', 'K': calc_rule_size(rule) + 1})['truth']
            else:
                if self.state.min_pos_coverage == 1:
                    return bool_query(f'pos_index(_ID, {head_str}),{ordered_body}')
                else:
                    return query_once('pos_succeeds_k(R, K)', {'R': f'{head_str}:-{ordered_body}', 'K': self.state.min_pos_coverage})['truth']
        else:
            if self.settings.noisy:
                return self._query_prog(prog, 'covers_at_least_k_pos(K)', {'K': calc_prog_size(prog) + 1})['truth']
            if not self.settings.pi_enabled:
                res = self._sat_from_base_rules(prog)
                if res is not None:
                    return res
            return self._query_prog(prog, 'sat')['truth']

    def _sat_from_base_rules(self, prog):
        """Decide whether a noiseless multi-rule program is SAT from its base rules alone

        Return None if the base rules do not decide it
        If a base rule is cached as covering a positive example then the program is SAT because adding rules never removes consequences
        If no base rule body is satisfiable then the recursive rules derive nothing so the program is UNSAT
        The body check queries each body with every variable unbound so it only runs on datalog BK
        """
        bases = [rule for rule in prog if not rule_is_recursive(rule)]
        for base in bases:
            idx = self.compact_pos_covered.get(canonicalise_prog_hash((base,), self.settings.max_vars), -1)
            if idx >= 0 and self._intern_pool.lookup(idx).any():
                return True
        if self.settings.datalog and bases and all(
            body and has_valid_directions((None, body), self.settings)
            and not self.is_body_sat(canonicalise((None, body))[1])
            for _, body in bases
        ):
            return False
        return None

    # called by the allsat code
    # tries to determine whether literal is implied by body for the negative examples
    # AC: we do not cache as we can never see body + neg_literal again
    def is_neg_reducible(self, body, literal):
        full_body = body.union(self.neg_literal_set)
        literal_str = format_literal_janus(literal)

        # only called on datalog tasks, so vars are ground once bound and `\+ literal` can move earlier
        literal_strs, full_body_str, var_first_bound_pos = self._body_info(full_body)

        # Find the earliest insertion point after all arguments of `literal` are bound.
        num_literals = len(literal_strs)
        insert_pos = 0
        for var in literal.arguments:
            first_pos = var_first_bound_pos.get(var)
            if first_pos is None:
                # Variable is not bound by the body; keep `\+ literal` at the end.
                insert_pos = num_literals
                break
            if first_pos + 1 > insert_pos:
                insert_pos = first_pos + 1

        if insert_pos >= num_literals:
            query = f'{full_body_str}, \\+ {literal_str}'
        elif insert_pos == 0:
            query = f'\\+ {literal_str}, {full_body_str}'
        else:
            prefix = ','.join(literal_strs[:insert_pos])
            suffix = ','.join(literal_strs[insert_pos:])
            query = f'{prefix}, \\+ {literal_str}, {suffix}'

        return not bool_query(query)

    # called by the allsat code
    # checks whether a literal is implied by the body
    def is_literal_redundant(self, body, literal):
        q = f'{self.parse_body(body)}, \\+ {format_literal_janus(literal)}'
        return not bool_query(q)

    # also called by the allsat code
    def diff_subs_single(self, literal):
        literal_str = format_literal_janus(literal)
        q = f'{self.neg_fact_str}, \\+ {literal_str}'
        return not bool_query(q)

    # ONLY CALLED BY THE COMBINER WHEN THERE IS MORE THAN ONE RULE
    # also called internally by test_prog_noisy
    def test_prog_all(self, prog):
        if len(prog) > 1:
            prog_hash = canonicalise_prog_hash(prog, self.settings.max_vars)
            idx = self.compact_pos_covered.get(prog_hash, -1)
            need_pos = idx < 0
            need_neg = self.num_neg > 0
            if need_pos or need_neg:
                with self.using(prog):
                    if need_pos:
                        pos_covered = self._store_pos_covered(prog_hash, query_once('pos_covered(S)')['S'])
                    else:
                        pos_covered = self._intern_pool.lookup(idx)
                    if need_neg:
                        neg_indices = query_once('neg_covered(S2)')['S2']
                        self.compact_prog_inconsistent[prog_hash] = int(bool(neg_indices))
                        neg_covered = frozen_bits_from_indices(self.num_neg, neg_indices) if neg_indices else self.empty_neg_covered
                    else:
                        neg_covered = self.empty_neg_covered
            else:
                pos_covered = self._intern_pool.lookup(idx)
                neg_covered = self.empty_neg_covered
            return pos_covered, neg_covered
        pos_covered = self._test_prog_pos(prog)
        neg_covered = self.test_prog_neg(prog)
        return pos_covered, neg_covered

    # ONLY CALLED BY THIS CLASS
    def _test_prog_pos(self, prog):
        prog_hash = canonicalise_prog_hash(prog, self.settings.max_vars)
        idx = self.compact_pos_covered.get(prog_hash, -1)
        if idx >= 0:
            return self._intern_pool.lookup(idx)

        if len(prog) == 1:
            (rule,) = prog
            atom_str, body_str = self.parse_rule(rule)
            pos_covered = query_once('find_pos_covered(R, S)', {'R': f'{atom_str}:-{body_str}'})['S']
        else:
            pos_covered = self._query_prog(prog, 'pos_covered(S)')['S']

        return self._store_pos_covered(prog_hash, pos_covered)

    # ONLY CALLED BY JOINER AND THIS CLASS
    def test_prog_neg(self, prog):

        if len(prog) == 1:
            (rule,) = prog
            atom_str, body_str = self.parse_rule(rule)
            neg_covered = query_once('find_neg_covered(R, S)', {'R': f'{atom_str}:-{body_str}'})['S'] if self.num_neg > 0 else []
        else:
            neg_covered = self._query_prog(prog, 'neg_covered(S)')['S']
        
        if not neg_covered:
            return self.empty_neg_covered

        return frozen_bits_from_indices(self.num_neg, neg_covered)

    def has_redundant_literal(self, prog):
        return any(rule_has_redundant_literal(rule) for rule in prog)

    def _consult_head_hooks(self):
        head_pred = self.settings.head_literal.predicate
        head_arity = len(self.settings.head_literal.arguments)
        head_args = ','.join(['_'] * head_arity)
        if self.tabled:
            consult(
                'prog',
                f':- table {head_pred}/{head_arity} as dynamic.\n'
                f'setup_prog :- abolish_all_tables.\n'
                f'cleanup_prog :- abolish_all_tables, retractall({head_pred}({head_args})).'
            )
        else:
            consult(
                'prog',
                f':- dynamic {head_pred}/{head_arity}.\n'
                f'setup_prog.\n'
                f'cleanup_prog :- retractall({head_pred}({head_args})).'
            )

    def _query_prog(self, prog, goal, args=None):
        """Run goal once with prog loaded; returns query_once's result dict."""
        if self.settings.pi_enabled:
            with self.using(prog):
                return query_once(goal, args) if args else query_once(goal)
        params = {'Prog': self._format_clauses_list(prog)}
        if args:
            params.update(args)
        return query_once(f'with_prog(Prog, ({goal}))', params)

    def _format_clauses_list(self, prog):
        if self.settings.recursion_enabled:
            prog = order_prog(prog)
        clauses = []
        for rule in prog:
            atom_str, body_str = self.parse_rule(rule)
            clauses.append(f'({atom_str}:-{body_str})' if body_str else atom_str)
        return f"[{','.join(clauses)}]"

    @contextmanager
    def using(self, prog):
        """Load prog into Prolog for the duration of the block. Not re-entrant."""
        if not self.settings.pi_enabled:
            try:
                query_once('assert_clauses(S)', {'S': self._format_clauses_list(prog)})
                yield
            finally:
                query_once('cleanup_prog')
            return

        str_prog = [':- style_check(-singleton)']

        if self.settings.recursion_enabled:
            prog = order_prog(prog)

        current_clauses = set()
        for rule in prog:
            head, _body = rule
            x = format_rule(order_rule(rule, self.settings))[:-1]
            # x = parse_rule_for_recursion(rule)
            str_prog.append(x)
            current_clauses.add((head.predicate, len(head.arguments)))

        for p, a in current_clauses:
            str_prog.append(f':- dynamic {p}/{a}')

        str_prog = '.\n'.join(str_prog) +'.'
        consult('prog', str_prog)
        try:
            yield
        finally:
            for predicate, arity in current_clauses:
                args = ','.join(['_'] * arity)
                query_once(f"retractall({predicate}({args}))")

    def enable_tabling(self):
        """Table recursive programs on datalog tasks. Call after get_bk_cons.

        With finitely many constants tabled evaluation terminates, so no step
        limit is needed and coverage is exact.
        """
        settings = self.settings
        if not (settings.recursion_enabled and settings.datalog) or settings.pi_enabled:
            return
        self.tabled = True
        self._consult_head_hooks()
        consult('test_ex', 'test_ex(X) :- call(X), !.')

    def reduce_inconsistent(self, program):
        if len(program) < 3:
            return program
        for rule in program:
            subprog = program - {rule}
        # for i in range(len(program)):
            # subprog = program[:i] + program[i+1:]
            if not prog_is_recursive(subprog):
                continue
            # test_prog_inconsistent loads subprog itself
            if self.test_prog_inconsistent(subprog):
                return self.reduce_inconsistent(subprog)
        return program

    def find_pointless_relations(self):
        settings = self.settings
        keep = set()
        pointless = set()
        missing = set()

        for p, pa in settings.body_preds:
            try:
                if not query_once(f'current_predicate({p}/{pa})')['truth']:
                    pointless.add((p, pa))
                    missing.add(p)
            except Exception as Err:
                print(f"Error in find_pointless_relations: {Err}")
                return pointless

        preds = []
        for p, pa in settings.body_preds:
            if p in missing:
                continue
            try:
                is_ground_facts = query_once(
                    f'functor(_H, {p}, {pa}), predicate_property(_H, interpreted), '
                    f'\\+ (clause(_H, _B), (_B \\== true ; \\+ ground(_H)))'
                )['truth']
            except Exception:
                is_ground_facts = False
            if is_ground_facts:
                preds.append((p, pa))

        for (p, pa), (q, qa) in combinations(preds, 2):
            if pa != qa:
                continue
            if settings.body_types and settings.body_types[p] != settings.body_types[q]:
                continue

            a, b = (p, pa), (q, qa)
            if a in pointless and b in pointless:
                continue

            arg_str = ','.join(f'_V{i}' for i in range(pa))
            query = f'({p}({arg_str}), \\+ {q}({arg_str})) ; ({q}({arg_str}), \\+ {p}({arg_str}))'
            try:
                if query_once(query)['truth']:
                    continue
            except Exception as Err:
                print('ERROR detecting pointless relations', Err)
                return pointless

            if a in keep and b in keep:
                raise ValueError(f'Both {a} and {b} are in keep — invariant violated')
            if a not in pointless and b not in pointless:
                if a in keep:
                    pointless.add(b)
                elif b in keep:
                    pointless.add(a)
                else:
                    keep.add(a)
                    pointless.add(b)
            elif a in pointless or b in pointless:
                if a not in keep:
                    pointless.add(a)
                if b not in keep:
                    pointless.add(b)

        return pointless


# ========== UNUSED CODE ==========

    # def find_redundant_rules(self, prog):
    #     base = []
    #     step = []
    #     for rule in prog:
    #         if rule_is_recursive(rule):
    #             step.append(rule)
    #         else:
    #             base.append(rule)
    #     if len(base) > 1 and self.has_redundant_rule(base):
    #         return self.find_redundant_rule_(base)
    #     if len(step) > 1 and self.has_redundant_rule(step):
    #         return self.find_redundant_rule_(step)
    #     return None
