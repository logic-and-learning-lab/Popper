import time
from bitarray.util import ones
from . util import format_rule, rule_is_recursive, prog_is_recursive, prog_has_invention, calc_prog_size, format_literal, GENERALISATION, SPECIALISATION, UNSAT, REDUNDANCY_CONSTRAINT1, REDUNDANCY_CONSTRAINT2, TMP_ANDY, BANISH, canonicalise, format_prog
from . tester import Tester
from . bkcons import get_bk_cons
from . unsat import UnsatCoreFinder
from . allsat import AllSatCoreFinder
from . subsume import SubsumeChecker
from . state import SearchState, initialise_noisy_best_hypothesis, update_best_hypothesis
from . import logger
from . import stats

def load_generator(settings, state, bkcons):
    if settings.single_solve:
        from . gen_norec import Generator
    elif settings.max_rules == 2 and not settings.pi_enabled:
        from . gen_rec import Generator
    else:
        from . gen_pi import Generator
    return Generator(settings, state, bkcons)

def load_combiner(settings, tester, state):
    if settings.noisy:
        from . combiner_mdl import CombinerMDL
        return CombinerMDL(settings, tester, state)
    else:
        from . combiner_size import CombinerSize
        return CombinerSize(settings, tester, state)

def load_joiner(settings, tester, state):
    if not settings.joiner:
        return None
    from . joiner import Joiner
    return Joiner(settings, tester, state)

def check_size_change(state, prog_size):
    if state.search_depth == prog_size:
        return False
    state.search_depth = prog_size
    logger.out(f'Generating partial hypotheses of size: {prog_size}')
    return True

def popper(settings):
    state = SearchState()
    with stats.duration('load data'):
        tester = Tester(settings, state)
    # nasty as state needs tester and tester needs state
    state.uncovered = ones(tester.num_pos)
    bkcons = get_bk_cons(settings, tester)
    tester.enable_tabling()
    unsatcore_finder = UnsatCoreFinder(settings, tester)
    allsatcore_finder = AllSatCoreFinder(settings, tester)
    subsumer = SubsumeChecker(settings, tester, state)
    generator = load_generator(settings, state, bkcons)
    combiner = load_combiner(settings, tester, state)
    joiner = load_joiner(settings, tester, state)
    num_pos, num_neg = tester.num_pos, tester.num_neg
    noisy = settings.noisy

    if noisy:
        initialise_noisy_best_hypothesis(state, num_pos, num_neg)
        build_constraints = build_constraints_noisy
        test_prog = tester.test_prog_noisy
    else:
        build_constraints = build_constraints_noiseless
        test_prog = tester.test_prog

    for prog in generator.get_prog():
        if time.time() - state._start_time >= settings.timeout:
            logger.out(f'TIMEOUT OF {int(settings.timeout)} SECONDS EXCEEDED')
            break
        stats.stats.total_programs += 1

        prog_size = calc_prog_size(prog)
        size_change = check_size_change(state, prog_size)

        # Noisy rec/PI: mdl >= size and sizes only grow, so nothing from here can beat the incumbent
        # (the generator checks max_literals only at stage start, and it is still 1000 before a first hypothesis)
        if noisy and not settings.single_solve and prog_size > state.best_hypothesis_mdl:
            break

        # TEST
        with stats.duration('test'):
            test_result = test_prog(prog, prog_size, subsumer)

        if settings.verbosity > 3:
            if settings.noisy:
                logger.trace(f'Program {stats.stats.total_programs} tp:{test_result.tp} fn:{test_result.fn} tn:{test_result.tn} fp:{test_result.fp} size:{prog_size} mdl:{test_result.mdl}')
            else:
                logger.trace(f'Program {stats.stats.total_programs} tp:{test_result.tp} fn:{test_result.fn}')
            logger.trace(format_prog(prog))

        # if non-separable hypothesis is perfect, stop
        if not test_result.too_few_tp and not test_result.inconsistent and test_result.tp == num_pos:
            update_best_hypothesis(settings, state, prog, prog_size, (num_pos, 0, num_neg, 0))
            if noisy:
                with stats.duration('combine'):
                    combiner.update_best_prog(last_combine_stage=True)
            return state.best_hypothesis, state.best_hypothesis_score

        max_literals_before = state.max_literals

        # BUILD CONSTRAINTS
        cons, add_to_combiner = build_constraints(settings, tester, state, unsatcore_finder, allsatcore_finder, subsumer, prog, prog_size, combiner, test_result)

        # flag to track whether we have found a new better hypothesis
        new_hyp_found = False

        if add_to_combiner:
            new_hyp_found = combiner.add_prog(prog, prog_size, test_result)
            if joiner:
                joiner.add_consistent_program(test_result.pos_covered, prog_size)
        
        if joiner and not add_to_combiner and not tester.has_redundant_literal(prog):
            joiner.add_prog(prog, prog_size, test_result, add_to_combiner)

        # JOINER
        if joiner and size_change:
            for join_res in joiner.join(prog, prog_size):
                join_prog, _, join_test_res = join_res
                if settings.verbosity > 2:
                    logger.debug(f'Greedy join program tp:{join_test_res.tp} fn:{join_test_res.fn}')
                    logger.debug(format_prog(join_prog))
                combiner.add_prog(*join_res)

        # COMBINER
        if not new_hyp_found:
            new_hyp_found = combiner.combine(size_change)

        # IF NEW HYPOTHESIS
        if new_hyp_found or state.max_literals < max_literals_before:
            
            # # AC: TRY TO REFACTOR OUT
            # if noisy:
            #     cons.extend(build_cons_previous_hypotheses(state.best_hypothesis_mdl, prog_size, num_pos, num_neg, state))

            # PRUNE BIGGER SPACES
            if (noisy and settings.single_solve) or (not noisy and state.solution_found):
                max_program_size = settings.max_rules * (settings.max_body + 1)
                upper = min(max_literals_before, max_program_size)
                for size in range(state.max_literals + 1, upper + 1):
                    generator.prune_size(size)

        # CONSTRAIN
        with stats.duration('constrain'):
            generator.constrain(cons)

    # LAST COMBINE STAGE
    with stats.duration('combine'):
        combiner.update_best_prog(last_combine_stage=True)

    return state.best_hypothesis, state.best_hypothesis_score


def build_constraints_noiseless(settings, tester, state, unsatcore_finder, allsatcore_finder, subsumer, prog, prog_size, combine_helper, test_result):
    new_cons = []
    pruned_sub_inconsistent = pruned_more_general = False
    add_spec = add_gen = add_redund1 = add_redund2 = False
    is_recursive = settings.recursion_enabled and prog_is_recursive(prog)
    has_invention = settings.pi_enabled and prog_has_invention(prog)
    add_to_combiner_ = True
    tp = test_result.tp
    has_neg = tester.num_neg > 0

    # if hypothesis covers all positive examples prune generalisations (generalisations are variants in the case of no recursion)
    if tp == tester.num_pos:
        add_gen = True

    # if hypothesis does not cover enough example, prune specialisations
    if tp < state.min_pos_coverage:
        add_spec = True
        add_to_combiner_ = False

        # if recursion and no PI, apply redundancy constraints
        if settings.recursion_enabled:
            add_redund2 = True
            if len(prog) == 1 and not settings.pi_enabled:
                add_redund1 = True

        # check whether a hypothesis has an unsat core
        if not has_invention:
            with stats.duration('find mucs'):
                cons_ = tuple(unsatcore_finder.explain_incomplete(prog, allow_headless=(tp == 0)))
                new_cons.extend(cons_)
                pruned_more_general = len(cons_) > 0

    # check whether a hypothesis is coverage subsumed by a previously seen hypothesis or whether it entails too few examples
    if tp > 0 and state.success_sets:
        pos_covered = test_result.pos_covered

        with stats.duration('check subsumed and covers_too_few'):
            if test_result.subsumed is True:
                subsumed = True
                subsumed_by_two = False
                covers_too_few = False
            else:
                if test_result.subsumed is False:
                    subsumed = False
                    # Already checked at prog_size; only the +1 inconsistent budget can still fire
                    if test_result.inconsistent:
                        subsumed_by_two = subsumer.check_subsumed_by_two(pos_covered, prog_size + 1)
                    else:
                        subsumed_by_two = False
                else:
                    subsumed = subsumer.check_subsumed(pos_covered, prog_size)
                    # An inconsistent rule needs at least one extra literal to become consistent
                    sub2_budget = prog_size + (1 if test_result.inconsistent else 0)
                    subsumed_by_two = not subsumed and subsumer.check_subsumed_by_two(pos_covered, sub2_budget)
                covers_too_few = False
                if not subsumed and not subsumed_by_two:
                    inconsistent = test_result.inconsistent
                    if not inconsistent and not (settings.recursion_enabled or settings.pi_enabled) and len(prog) == 1 and tp < state.min_pos_coverage:
                        inconsistent = tester.test_prog_inconsistent(prog)
                    covers_too_few = subsumer.check_covers_too_few(prog_size, pos_covered, prog, inconsistent=inconsistent)

        if subsumed or subsumed_by_two or covers_too_few:
            add_spec = True
            add_to_combiner_ = False

            if not has_invention and not is_recursive:
                with stats.duration('find most subsumed/covers_too_few'):
                    subsumed_progs = subsumer.subsumed_or_covers_too_few(prog, seen=set())
                pruned_more_general = pruned_more_general or len(subsumed_progs) > 0

                if not pruned_more_general and settings.verbosity > 2:
                    if subsumed:
                        logger.debug(f'\t SUBSUMED: \t {format_prog(prog)}')
                    elif subsumed_by_two:
                        logger.debug(f'\t SUBSUMED BY TWO: \t {format_prog(prog)}')
                    elif covers_too_few:
                        logger.debug(f'\t COVERS TOO FEW: \t {format_prog(prog)}')

                for subsumed_prog, message in subsumed_progs:
                    if settings.verbosity > 2:
                        logger.debug(f'\t {message}: \t {format_prog(subsumed_prog)}')
                    subsumed_prog_ = frozenset(canonicalise(rule) for rule in subsumed_prog)
                    new_cons.append((SPECIALISATION, subsumed_prog_))

    # if hypothesis is inconsistent, prune generalisations and do not add to the combiner
    if test_result.inconsistent:
        add_to_combiner_ = False
        add_gen = True
        if not pruned_more_general and is_recursive:
            combine_helper.add_inconsistent(prog)
            cons_ = frozenset(explain_inconsistent(tester, prog))
            new_cons.extend(cons_)
            pruned_sub_inconsistent = len(cons_) > 0
    else:
        # if hypothesis is consistent, prune specialisations
        add_spec = True

    # prune generalisations of rules with redundant literals
    if is_recursive:
        rec_cons, rec_add_gen = check_recursive_redundancy(settings, tester, prog)
        new_cons.extend(rec_cons)
        add_gen = add_gen or rec_add_gen

    con_set, add_spec_, pruned_more_general_, add_to_combiner__ = check_redundant_literals(settings, allsatcore_finder, prog, add_spec, pruned_more_general, has_neg, test_result.pos_covered, tp)
    new_cons.extend(con_set)
    add_spec = add_spec or add_spec_
    pruned_more_general = pruned_more_general or pruned_more_general_
    add_to_combiner_ = add_to_combiner_ and add_to_combiner__

    # BUILD CONSTRAINTS
    if not pruned_more_general:
        if add_gen and (settings.recursion_enabled or settings.pi_enabled) and not pruned_sub_inconsistent:
            new_cons.append((GENERALISATION, prog))
        elif not add_spec:
            new_cons.append((GENERALISATION, prog))

        if add_spec and not add_redund2:
            new_cons.append((SPECIALISATION, prog))

        if add_redund1:
            new_cons.append((REDUNDANCY_CONSTRAINT1, prog))

        if add_redund2:
            new_cons.append((REDUNDANCY_CONSTRAINT2, prog))

    return new_cons, add_to_combiner_

def build_constraints_noisy(settings, tester, state, unsatcore_finder, allsatcore_finder, subsumer, prog, prog_size, combine_helper, test_result):
    pos_covered = test_result.pos_covered
    inconsistent = test_result.inconsistent
    mdl = test_result.mdl
    too_few_tp, too_many_fp = test_result.too_few_tp, test_result.too_many_fp
    num_pos = tester.num_pos
    tp, fn, fp = test_result.tp, test_result.fn, test_result.fp
    # seen_hyp_spec, seen_hyp_gen = state.seen_hyp_spec, state.seen_hyp_gen
    new_cons = []
    pruned_more_general = False
    add_spec = add_gen = add_redund1 = add_redund2 = False
    noisy_subsumed = False
    spec_size = gen_size = None
    is_recursive = settings.recursion_enabled and prog_is_recursive(prog)
    has_invention = settings.pi_enabled and prog_has_invention(prog)
    has_neg = tester.num_neg > 0

    # if non-separable hypothesis has better mdl score, update best prog
    if test_result.mdl is not None and test_result.mdl < state.best_hypothesis_mdl:
        update_best_hypothesis(settings, state, prog, prog_size, test_result.conf_matrix)
        # new_cons.extend(build_cons_previous_hypotheses(test_result.mdl, prog_size, num_pos, num_neg, state))

    # if it does not cover enough example, prune specialisations
    if tp < state.min_pos_coverage:
        add_spec = True
        # if recursion and no PI, apply redundancy constraints
        if settings.recursion_enabled:
            add_redund2 = True
            if len(prog) == 1 and not settings.pi_enabled:
                add_redund1 = True

    # if consistent, prune specialisations
    if not inconsistent and not too_few_tp:
        add_spec = True

    # if covers all positive examples prune generalisations
    if tp == num_pos:
        add_gen = True

    # if the program does not cover any positive examples, check whether it has an unsat core
    if not has_invention and (tp < state.min_pos_coverage or tp <= prog_size):
        with stats.duration('find mucs'):
            cons_ = tuple(unsatcore_finder.explain_incomplete(prog, allow_headless=(tp == 0)))
            new_cons.extend(cons_)
            pruned_more_general = len(cons_) > 0

    # A clean rule of no greater size covering a superset of positives dominates this rule and its specialisations
    if not too_few_tp and state.success_sets:
        if test_result.subsumed is not None:
            is_subsumed = test_result.subsumed
        else:
            with stats.duration('check subsumed and covers_too_few'):
                subsumed = subsumer.check_subsumed(pos_covered, prog_size)
                subsumed_by_two = not subsumed and subsumer.check_subsumed_by_two(pos_covered, prog_size)
                is_subsumed = subsumed or subsumed_by_two

        if is_subsumed:
            add_spec = True
            noisy_subsumed = True

    if tp <= prog_size:
        add_spec = True

    if not too_few_tp and fp is not None:
        orig_spec_size_ = min([tp, fp + prog_size])
        spec_size_ = orig_spec_size_
        # A known rule w can replace any specialisation of this rule whose size is at least size(w) + fp(w) + the positives of this rule that w misses
        if not add_spec and len(prog) == 1 and not (settings.recursion_enabled or settings.pi_enabled):
            max_rule_size = min(settings.max_body + 1, state.max_literals)
            with stats.duration('spec_bound'):
                spec_size_ = combine_helper.best_pool_spec_bound(pos_covered, tp, orig_spec_size_, max_rule_size)
        if spec_size_ <= prog_size:
            add_spec = True
            if spec_size_ < orig_spec_size_:
                noisy_subsumed = True
        elif spec_size_ == prog_size + 1 and spec_size_ < orig_spec_size_:
            add_spec = True
        elif len(prog) == 1 and spec_size_ <= settings.max_body + 1 and spec_size_ <= state.max_literals:
            spec_size = spec_size_
        elif len(prog) > 1 and spec_size_ <= state.max_literals:
            spec_size = spec_size_

    if too_few_tp or too_many_fp or fp is None:
        gen_size_ = fn + prog_size
    else:
        gen_size_ = min([fn + prog_size, num_pos - fp, state.best_hypothesis_mdl - mdl + num_pos + prog_size])

    if fp is not None and (settings.recursion_enabled or settings.pi_enabled):
        # Every generalisation retains these false positives, even when fp is
        # only a lower bound from truncated negative testing.
        mdl_gen_size = state.best_hypothesis_mdl - fp
        best_score = state.best_hypothesis_score
        if fp == 0 and best_score is not None and (best_score[1] or best_score[3]):
            # A perfect hypothesis can still win an equal-MDL tie.
            mdl_gen_size += 1
        gen_size_ = min(gen_size_, mdl_gen_size)

    if gen_size_ <= prog_size:
        add_gen = True
    if gen_size_ < state.max_literals:
        gen_size = gen_size_

    # prune generalisations of rules with redundant literals
    if is_recursive:
        rec_cons, rec_add_gen = check_recursive_redundancy(settings, tester, prog)
        new_cons.extend(rec_cons)
        add_gen = add_gen or rec_add_gen

    con_set, add_spec_, pruned_more_general_, add_to_combiner__ = check_redundant_literals(settings, allsatcore_finder, prog, add_spec, pruned_more_general, has_neg, pos_covered, tp)
    new_cons.extend(con_set)
    add_spec = add_spec or add_spec_
    pruned_more_general = pruned_more_general or pruned_more_general_

    # BUILD CONSTRAINTS
    if not pruned_more_general:

        if add_spec and not add_redund2:
            new_cons.append((SPECIALISATION, prog))

        if not too_few_tp and not add_spec and spec_size and spec_size <= state.max_literals and (is_recursive or has_invention or spec_size <= settings.max_body + 1):
            new_cons.append((SPECIALISATION, prog, spec_size))
            # seen_hyp_spec[fp + prog_size + mdl].append((prog, fn, fp))

        if not add_gen and gen_size and gen_size <= state.max_literals and (settings.recursion_enabled or settings.pi_enabled):
            new_cons.append((GENERALISATION, prog, gen_size))
            # if mdl is not None:
                # seen_hyp_gen[fn + prog_size + mdl].append((prog, fn, fp))
            # print('seen_hyp_gen', format_prog(prog), fn, prog_size, mdl)

        if add_gen and (settings.recursion_enabled or settings.pi_enabled or not add_spec):
            new_cons.append((GENERALISATION, prog))

        if add_redund1:
            new_cons.append((REDUNDANCY_CONSTRAINT1, prog))

        if add_redund2:
            new_cons.append((REDUNDANCY_CONSTRAINT2, prog))

    if not add_spec and not add_gen:
        new_cons.append((BANISH, prog))

    add_to_combiner = (not too_few_tp) and (not too_many_fp) and (not noisy_subsumed) and (not is_recursive) and (not has_invention) and tp > prog_size and fp is not None and fp + prog_size < state.best_hypothesis_mdl and add_to_combiner__

    return new_cons, add_to_combiner

# given a program with more than one rule, look for inconsistent subrules/subprograms
def explain_inconsistent(tester, prog):
    base = []
    rec = []
    pruned_base = False

    for rule in prog:
        if rule_is_recursive(rule):
            rec.append(rule)
            continue

        base.append(rule)
        subprog = frozenset([rule])
        if tester.test_prog_inconsistent(subprog):
            pruned_base = True
            yield (GENERALISATION, subprog)

    if pruned_base or len(rec) == 1:
        return

    for r1 in base:
        for r2 in rec:
            subprog = frozenset([r1, r2])
            if tester.test_prog_inconsistent(subprog):
                yield (GENERALISATION, subprog)

def check_recursive_redundancy(settings, tester, prog):
    new_cons = []
    add_gen = False

    for rule in prog:
        if rule_is_recursive(rule) and settings.max_rules == 2:
            continue
        if tester.has_redundant_literal(frozenset([rule])):
            add_gen = True
            new_cons.append((GENERALISATION, [rule]))
            if settings.verbosity > 2:
                logger.debug(f'\t {format_rule(rule)} \t has_redundant_literal')

    # remove a subset of theta-subsumed rules when learning recursive programs with more than two rules
    if settings.max_rules > 2:
        new_cons.append((TMP_ANDY, prog))

    return new_cons, add_gen

def check_redundant_literals(settings, allsatcore_finder, prog, add_spec, pruned_more_general, has_neg, pos_covered, tp):
    # check whether a rule contains an implied literal, .e.g even(A) -> int(A)
    # https://arxiv.org/pdf/2502.01232

    # IGNORE FOR NOISY TASSKS
    new_cons = []
    add_to_combiner_ = True
    with stats.duration('check_reducible1'):
        xs, pruned_smaller = allsatcore_finder.check_redundant_literal(prog, pos_covered, tp)
        if xs:
            # Any UNSAT constraint already bans this rule and its specialisations
            pruned_more_general = True
            add_to_combiner_ = False
            add_spec = True
            for x in xs:
                if settings.verbosity > 2:
                    _tmp = ','.join(format_literal(literal) for literal in x)
                    logger.debug(f'\t REDUCIBLE_1 \t {_tmp}')
                new_cons.append((UNSAT, x))

    # check whether a rule contains an indiscriminate literal
    # https://arxiv.org/pdf/2502.01232
    if (
        not add_spec
        and not pruned_more_general
        and settings.datalog
        and not settings.recursion_enabled
        and has_neg
        # In noiseless mode, rules at max_body have no specialisations to prune
        and (settings.noisy or any(len(body) < settings.max_body for _, body in prog))
    ):
        with stats.duration('check_reducible2'):
            bad_prog = allsatcore_finder.check_neg_reducible(prog)
            if bad_prog:
                add_to_combiner_ = False
                add_spec = True
                pruned_more_general = True
                if settings.verbosity > 2:
                    logger.debug(f'\t REDUCIBLE_2: \t {format_prog(bad_prog)}')
                new_cons.append((SPECIALISATION, bad_prog))

    return new_cons, add_spec, pruned_more_general, add_to_combiner_


# def build_cons_previous_hypotheses(score, best_size, num_pos, num_neg, state):
#     # code is a mess, check with CH what it all means
#     cons = []

#     seen_hyp_spec, seen_hyp_gen = state.seen_hyp_spec, state.seen_hyp_gen

#     if seen_hyp_spec is None or seen_hyp_gen is None:
#         return cons

#     # Prune Specialisations
#     for k in [k for k in seen_hyp_spec if k > score + num_pos + best_size]:
#         to_delete = []
#         for prog, fn, fp in seen_hyp_spec[k]:
#             size = calc_prog_size(prog)
#             mdl = mdl_score(fn, fp, size)
#             if score + num_pos + best_size < fp + size + mdl:
#                 spec_size = score - mdl + num_pos + best_size
#                 if spec_size <= size:
#                     to_delete.append((prog, fn, fp))
#                     cons.append((SPECIALISATION, prog))
#                 else:
#                     cons.append((SPECIALISATION, prog, spec_size))
#         for to_del in to_delete:
#             seen_hyp_spec[k].remove(to_del)

#     # Prune Generalisations
#     for k in [k for k in seen_hyp_gen if k > score + num_neg + best_size]:
#         to_delete = []
#         for prog, fn, fp in seen_hyp_gen[k]:
#             size = calc_prog_size(prog)
#             mdl = mdl_score(fn, fp, size)
#             if score + num_neg + best_size < fn + size + mdl:
#                 gen_size = score - mdl + num_neg + best_size
#                 if gen_size <= size:
#                     to_delete.append((prog, fn, fp))
#                     cons.append((GENERALISATION, prog))
#                 else:
#                     cons.append((GENERALISATION, prog, gen_size))
#         for to_del in to_delete:
#             seen_hyp_gen[k].remove(to_del)

#     return cons


# def explain_none_functional(settings, tester, prog):
#     new_cons = []

#     if len(prog) == 1:
#         return new_cons

#     base = []
#     rec = []
#     for rule in prog:
#         if rule_is_recursive(rule):
#             rec.append(rule)
#         else:
#             base.append(rule)

#     pruned_subprog = False
#     for rule in base:
#         subprog = frozenset([rule])
#         if tester.is_non_functional(subprog):
#             new_cons.append((GENERALISATION, subprog))
#             pruned_subprog = True

#     if pruned_subprog:
#         return new_cons

#     if len(rec) == 1:
#         return new_cons

#     for r1 in base:
#         for r2 in rec:
#             subprog = frozenset([r1,r2])
#             if tester.is_non_functional(subprog):
#                 new_cons.append((GENERALISATION, subprog))

#     return new_cons
