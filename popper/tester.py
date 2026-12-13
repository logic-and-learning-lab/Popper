import os
from importlib import resources
from janus_swi import query_once, consult
from functools import cache, lru_cache
from contextlib import contextmanager
from . util import order_prog, prog_is_recursive, rule_is_recursive, calc_rule_size, calc_prog_size, format_rule, Literal, mdl_score, order_rule, canonicalise, has_valid_directions
from . bkcons import deduce_neg_example_recalls
from bitarray import frozenbitarray
from bitarray.util import ones, zeros
from itertools import combinations
from typing import NamedTuple
from . import logger
from . prog_cache import ProgCache

# MAXIMUM PROLOG INFERENCES FOR A RECURSIVE HYPOTHESIS
EVAL_INFERENCE_LIMIT = 5000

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

    # the body as a Prolog query, e.g. 'p(_V0),q(_V0,_V1)'
    def body_query_str(self, body):
        return self._query_parts(body)[1]

    # Query parts. Cached pieces of a body for building "B, \+ l" queries without re-joining strings.
    # For a body ordered for Prolog, a tuple of four values:
    #  - num_literals: the number of literals in the body
    #  - body_str: the body as a Prolog query, literals joined by commas
    #  - comma_positions: comma_positions[k] is the index in body_str of the comma before literal k
    #  - first_use: first_use[v] is the position of the first literal that uses variable v, or -1 if none
    # e.g. ordered body p(_V0), q(_V0,_V1) gives (2, 'p(_V0),q(_V0,_V1)', (0, 6), (0, 1))
    # where the 0 in (0, 6) is a placeholder, as no comma comes before literal 0
    # only ints, a string and tuples of ints: CPython's GC then stops tracking cached values,
    # so 100k cache entries do not slow down every GC pass
    @lru_cache(100_000)
    def _query_parts(self, body):
        _, ordered_body = order_rule((None, body), self.settings)
        literal_strs = [format_literal_janus(literal) for literal in ordered_body]
        num_literals = len(literal_strs)
        body_str = ','.join(literal_strs)

        # position walks along body_str: to the end of each literal (its comma), then past the comma
        comma_positions = [0]
        position = 0
        for literal_str in literal_strs[:-1]:
            position += len(literal_str)
            comma_positions.append(position)
            position += 1

        num_vars = 1 + max((var for literal in ordered_body for var in literal.arguments), default=-1)
        first_use = [-1] * num_vars
        for literal_position, literal in enumerate(ordered_body):
            for var in literal.arguments:
                if first_use[var] == -1:
                    first_use[var] = literal_position

        return num_literals, body_str, tuple(comma_positions), tuple(first_use)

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
        # In single-rule non-joiner noisy mode, cached positive bitarrays are never read back.
        store_bitarrays = not (settings.noisy and settings.single_solve and not settings.joiner)
        self.cache = ProgCache(settings.max_vars, self.num_pos, self.empty_pos_covered, store_bitarrays=store_bitarrays)

    def _pos_bits(self, pos_indices):
        if not pos_indices:
            return self.empty_pos_covered
        return frozen_bits_from_indices(self.num_pos, pos_indices)

    # main entry point for calling prolog without noise and we call this method for every program
    def test_prog(self, prog, prog_size=None, subsumer=None):
        inconsistent = False
        subsumed = None

        if len(prog) > 1:
            if self.num_neg > 0:
                pos_covered, inc_cached = self.cache.get_pos_and_inc(prog)
            else:
                pos_covered, inc_cached = self.cache.get_pos(prog), False
            need_pos = pos_covered is None
            need_neg = self.num_neg > 0 and inc_cached is None
            if need_pos or need_neg:
                with self.using(prog):
                    if need_pos:
                        pos_covered = self.cache.set_pos(prog, self._pos_bits(query_once('pos_covered(S)')['S']))
                    if need_neg:
                        inconsistent = query_once('inconsistent')['truth']
                        self.cache.set_inc(prog, inconsistent)
                    else:
                        inconsistent = inc_cached
            else:
                inconsistent = inc_cached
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
                    # at prog_size == best mdl only a perfect rule can tie, so stop at the first negative
                    max_k_neg = max(1, max_k_neg1, max_k_neg2)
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

        res = self.cache.get_inc(prog)
        if res is not None:
            return res

        if len(prog) == 1:
            (rule,) = prog
            atom_str, body_str = self.parse_rule(rule)
            q = f'neg_index(_ID, {atom_str}), {body_str}'
            res = bool_query(q)
        else:
            res = self._query_prog(prog, 'inconsistent')['truth']

        self.cache.set_inc(prog, res)
        return res

    @lru_cache(50_000)
    def is_body_sat(self, body):
        return bool_query(self.body_query_str(body))

    # used by the unsat core checker to see if a rule is satisfiable
    def is_sat(self, prog):

        tp = self.cache.get_tp(prog)
        if tp >= 0:
            if self.settings.noisy:
                return tp > calc_prog_size(prog)
            if len(prog) == 1 and self.state.min_pos_coverage > 1:
                return tp >= self.state.min_pos_coverage
            # Noiseless multi-rule queries only require one positive.
            return tp > 0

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
            if self.cache.get_tp((base,)) > 0:
                return True
        if self.settings.datalog and bases and all(
            body and has_valid_directions((None, body), self.settings)
            and not self.is_body_sat(canonicalise((None, body))[1])
            for _, body in bases
        ):
            return False
        return None

    # Not-literal query. The query "B, \+ l" with \+ l moved to the earliest point where
    # every variable of l is bound, so Prolog rejects bad bindings before running the rest of B
    # e.g. body p(_V0),q(_V0,_V1) and l = r(_V0) gives 'p(_V0), \+ r(_V0), q(_V0,_V1)'
    # only sound on datalog tasks: elsewhere a bound variable may not be ground yet
    def _not_literal_query(self, body, negated_literal):
        negated_str = format_literal_janus(negated_literal)
        num_literals, body_str, comma_positions, first_use = self._query_parts(body)
        num_vars = len(first_use)

        # insert_pos is the number of body literals before \+ l: one past the latest first use
        # of l's variables, or the end if some variable is unused (beyond num_vars counts as unused)
        insert_pos = 0
        for var in negated_literal.arguments:
            var_first_use = first_use[var] if var < num_vars else -1
            if var_first_use == -1:
                insert_pos = num_literals
                break
            insert_pos = max(insert_pos, var_first_use + 1)

        if insert_pos == num_literals:
            return f'{body_str}, \\+ {negated_str}'
        if insert_pos == 0:
            return f'\\+ {negated_str}, {body_str}'
        comma = comma_positions[insert_pos]
        return f'{body_str[:comma]}, \\+ {negated_str}, {body_str[comma + 1:]}'

    # Definition (neg-reducible literal). A literal l is neg-reducible for a body B when
    # the query `neg_fact(head vars), B, \+ l` fails, i.e. on every negative example every
    # answer to B also makes l true, so l rules out no negative example
    # neg_fact(_V0,..,_Vn) holds when _V0,..,_Vn are the arguments of a negative example
    # e.g. l = int(_V0) is neg-reducible for B = {even(_V0)}
    # called by the allsat code (REDUCIBLE_2), only on datalog tasks
    # AC: the result is not cached as we never see body + neg_fact again
    # (its query parts still enter the _query_parts cache)
    def is_neg_reducible(self, body, literal):
        full_body = body.union(self.neg_literal_set)
        return not bool_query(self._not_literal_query(full_body, literal))

    # Definition (redundant literal). A literal l is redundant in a body B when
    # the query `B, \+ l` fails, i.e. every answer to B also makes l true
    # e.g. l = int(_V0) is redundant in B = {even(_V0)}
    # called by the allsat code (REDUCIBLE_1)
    def is_literal_redundant(self, body, literal):
        # \+ l moves earlier only on datalog tasks, where bound variables are ground
        # a one-literal body gains nothing from moving it, so this is just a shortcut
        if not self.settings.datalog or len(body) <= 1:
            query = f'{self.body_query_str(body)}, \\+ {format_literal_janus(literal)}'
        else:
            query = self._not_literal_query(body, literal)
        return not bool_query(query)

    # also called by the allsat code
    def diff_subs_single(self, literal):
        literal_str = format_literal_janus(literal)
        q = f'{self.neg_fact_str}, \\+ {literal_str}'
        return not bool_query(q)

    # ONLY CALLED BY THE COMBINER WHEN THERE IS MORE THAN ONE RULE
    # also called internally by test_prog_noisy
    def test_prog_all(self, prog):
        if len(prog) > 1:
            pos_covered = self.cache.get_pos(prog)
            need_pos = pos_covered is None
            need_neg = self.num_neg > 0
            if need_pos or need_neg:
                with self.using(prog):
                    if need_pos:
                        pos_covered = self.cache.set_pos(prog, self._pos_bits(query_once('pos_covered(S)')['S']))
                    if need_neg:
                        neg_indices = query_once('neg_covered(S2)')['S2']
                        self.cache.set_inc(prog, bool(neg_indices))
                        neg_covered = frozen_bits_from_indices(self.num_neg, neg_indices) if neg_indices else self.empty_neg_covered
                    else:
                        neg_covered = self.empty_neg_covered
            else:
                neg_covered = self.empty_neg_covered
            return pos_covered, neg_covered
        pos_covered = self._test_prog_pos(prog)
        neg_covered = self.test_prog_neg(prog)
        return pos_covered, neg_covered

    # ONLY CALLED BY THIS CLASS
    def _test_prog_pos(self, prog):
        cached = self.cache.get_pos(prog)
        if cached is not None:
            return cached

        if len(prog) == 1:
            (rule,) = prog
            atom_str, body_str = self.parse_rule(rule)
            pos_indices = query_once('find_pos_covered(R, S)', {'R': f'{atom_str}:-{body_str}'})['S']
        else:
            pos_indices = self._query_prog(prog, 'pos_covered(S)')['S']

        return self.cache.set_pos(prog, self._pos_bits(pos_indices))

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
