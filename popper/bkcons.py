# Code and idea from the papers:
# Andrew Cropper, Céline Hocquette: Learning Logic Programs by Discovering Where Not to Search. AAAI 2023: 6289-6296
# Andrew Cropper, Filipe Gouveia, David M. Cerna: Honey, I shrunk the hypothesis space (through logical preprocessing). CoRR abs/2506.06739 (2025)

import math
import string
import clingo
import numpy as np
from collections import Counter, defaultdict
from itertools import permutations, combinations
from . util import generate_binary_strings
from . import logger
from . import stats


def format_tuple(items):
    """Format items as a Clingo/Prolog tuple, e.g., (V0,V1) or (V0,)."""
    items = list(items)
    s = ','.join(map(str, items))
    return f'({s},)' if len(items) == 1 else f'({s})'

def format_args(items):
    """Format items as a Clingo/Prolog argument list, e.g., (V0,V1)."""
    return f"({','.join(map(str, items))})"

def canonicalise_vars(*var_seqs):
    """Rename variables to A, B, C... in first-appearance order across all sequences."""
    lookup = {}
    def get_var(v):
        if v not in lookup:
            lookup[v] = string.ascii_uppercase[len(lookup)]
        return lookup[v]
    return [tuple(get_var(v) for v in vs) for vs in var_seqs]

def connected(xs, ys):
    """Check if two variable sequences share at least one variable."""
    return not set(xs).isdisjoint(ys)

ALPHABET_CACHE = tuple(set(string.ascii_uppercase[:i]) for i in range(20))

def uses_in_order(xs, ys):
    """Check if variables are used in order (A, B, C...) without gaps."""
    zs = set(xs) | set(ys)
    return zs == ALPHABET_CACHE[len(zs)]

def prop_patterns(settings, arities):
    """Return every variable pattern (xs, ys) to check between pairs of body predicates.

    A pattern names the arguments of a predicate P (xs) and a predicate Q (ys).
    For instance, (A,B) and (B,C) means that the second argument of P is the first
    argument of Q. Every pattern shares at least one variable. Variables are renamed
    A, B, C, ... in order of first appearance, so each pattern is generated once.
    """
    myvars = tuple(string.ascii_uppercase[:settings.max_vars])

    pairs = set()
    for a1 in arities:
        xs = tuple(myvars[:a1])
        for a2 in arities:
            candidate_vars = myvars[:min(a1 + a2, settings.max_vars)]
            for ys in permutations(candidate_vars, a2):
                if not connected(xs, ys) or not uses_in_order(xs, ys):
                    continue

                # Canonicalise to handle symmetries
                longer, shorter = sorted([xs, ys], key=len, reverse=True)
                canon = canonicalise_vars(longer, shorter)
                pairs.add((canon[0], canon[1]))
    return sorted(pairs)

def prop_constraints(patterns):
    """Return {key: template}, the constraint to add for each property that holds."""
    cons = {}
    for xs, ys in patterns:
        xs_set, ys_set = set(xs), set(ys)
        left, right = ''.join(x.lower() for x in xs), ''.join(y.lower() for y in ys)
        atom_left = format_tuple(xs)[1:-1]
        ys_masked = [y if y in xs_set else '_' for y in ys]
        atom_right = format_tuple(ys_masked)[1:-1]

        # IMPLIES NOT: P(xs) => not Q(ys). A rule with both literals is unsatisfiable.
        cons[f'not_{left}_{right}'] = f'body_literal(Rule,{{p}},{len(xs)},({atom_left})), body_literal(Rule,{{q}},{len(ys)},({atom_right})).'

        if not ys_set.issubset(xs_set):
            continue

        # IMPLIES: P(xs) => Q(ys). Q(ys) is redundant in a rule that contains P(xs).
        # no valid_var guard: every variable of ys occurs in P(xs), so it is a body variable
        cons[f'{left}_{right}'] = f'body_literal(Rule,{{p}},{len(xs)},({atom_left})), body_literal(Rule,{{q}},{len(ys)},({atom_right})).'
    return cons

def read_body_atoms(settings, solver):
    """Return {pred: rows}, each body predicate's ground atoms as an (n, arity) int array.

    Each argument symbol is replaced by an integer id. The ids are shared across
    predicates and positions, so two ids are equal exactly when their symbols are equal.
    The recall, type and property checks all read these arrays. Therefore each check
    works on integers and none of them walks clingo's atoms again.
    """
    ids = {}
    atoms = {}
    for p, a in settings.body_preds:
        flat = []
        num_atoms = 0
        for atom in solver.symbolic_atoms.by_signature(p, arity=a):
            num_atoms += 1
            for arg in atom.symbol.arguments:
                flat.append(ids.setdefault(arg, len(ids)))
        atoms[p] = np.array(flat, dtype=np.int64).reshape(num_atoms, a)
    return atoms

def max_group_sizes(rows, masks):
    """Return {mask: recall} for one predicate.

    rows has one row per ground atom, with each argument as an integer id. The atoms
    are distinct. A mask is a 0/1 tuple that marks each argument position as bound (1)
    or free (0). The recall of a mask is the largest number of atoms that agree on
    every bound position. The recall is therefore the most answers that a call with
    those positions bound can return.

    For instance, take edge(a,b), edge(a,c), and edge(b,c) with mask (1,0). The first
    argument groups the atoms as a: 2 atoms and b: 1 atom. The recall is 2.
    """
    num_atoms, arity = rows.shape

    # Renumber each column to 0..k-1, where k is the number of distinct ids in the
    # column. Small column values keep the combined keys below small.
    dense, sizes = [], []
    for c in range(arity):
        uniq, inv = np.unique(rows[:, c], return_inverse=True)
        dense.append(inv.reshape(-1).astype(np.int64))
        sizes.append(len(uniq))

    out = {}
    for mask in masks:
        # Combine the bound columns into one key per atom, like the digits of a number
        # in a mixed base. Two atoms get the same key exactly when they agree on every
        # bound position. span is the number of possible keys.
        key = np.zeros(num_atoms, dtype=np.int64)
        span = 1
        for c in range(arity):
            if mask[c]:
                if span * sizes[c] >= 2**63:
                    # The next key might not fit in 64 bits: renumber the keys seen so far
                    uniq, key = np.unique(key, return_inverse=True)
                    key = key.reshape(-1).astype(np.int64)
                    span = len(uniq)
                key = key * sizes[c] + dense[c]
                span *= sizes[c]
        # The recall is the size of the largest group of equal keys. bincount counts
        # every possible key with an array of length span. If span is too large for
        # that array, np.unique sorts the keys and counts only the keys that occur.
        if span <= (1 << 26):
            out[mask] = int(np.bincount(key, minlength=1).max())
        else:
            out[mask] = int(np.unique(key, return_counts=True)[1].max())
    return out

def deduce_recalls(settings, atoms):
    """Deduce the maximum recall of each body predicate to prune the search space.

    atoms is {pred: rows} from read_body_atoms.
    """
    all_recalls = {}
    for pred, arity in settings.body_preds:
        rows = atoms[pred]
        num_atoms = len(rows)
        # Nothing bound: a call can return every atom of the predicate.
        all_recalls[(pred, (0,) * arity)] = num_atoms
        if num_atoms == 0:
            continue
        # generate_binary_strings skips the all-free mask, set above. It also skips the
        # all-bound mask, whose recall is 1 because the atoms are distinct.
        for var_subset, recall in max_group_sizes(rows, generate_binary_strings(arity)).items():
            all_recalls[(pred, var_subset)] = recall

    settings.recalls.update(all_recalls)

    # Only bounds <= 4 become constraints. A bound on fixed positions S' is implied by an
    # emitted bound on a strict subset S with recall(S) <= recall(S'): literals agreeing on S'
    # also agree on S, so the S' group is inside the S group and can never be larger
    # A bound >= max_body is vacuous, as a rule has at most max_body body literals
    emitted = {k: r for k, r in all_recalls.items() if r <= 4 and r < settings.max_body}

    def implied(pred, key, recall):
        fixed = {i for i, bit in enumerate(key) if bit}
        for (pred2, key2), recall2 in emitted.items():
            if pred2 != pred or len(key2) != len(key) or key2 == key or recall2 > recall:
                continue
            if {i for i, bit in enumerate(key2) if bit} < fixed:
                logger.debug(f'recall {pred} {key} <= {recall} implied by {key2} <= {recall2}')
                return True
        return False

    out = []
    for (pred, key), recall in emitted.items():
        if implied(pred, key, recall):
            continue
        arity = len(key)
        args = [f'V{i}' for i in range(arity)]
        subset_str = ','.join(v for v, k in zip(args, key) if k == 0)
        args_str = format_tuple(args)[1:-1]
        # bind vars with facts, not a wildcard literal, to avoid projection atoms and shrink the ground program
        bound = [v for v, k in zip(args, key) if k]
        guard = ['clause(Rule)'] + [f'var({v})' for v in bound]
        guard += [f'{a}!={b}' for a, b in combinations(bound, 2)]
        fixed = ','.join(guard)
        con = f':- {fixed}, #count{{{subset_str}: body_literal(Rule,{pred},{arity},({args_str}))}} > {recall}.'
        out.append(con)
    return out

def deduce_type_cons(settings, atoms):
    """Deduce constraints from the number of objects of each type.

    atoms is {pred: rows} from read_body_atoms. Assume a type has n objects and
    n <= max_vars. Then a rule can use at most n distinct variables of that type.
    """
    if not settings.body_types:
        return []

    # The objects of a type are the distinct ids in the argument positions of that type
    type_objects = defaultdict(set)
    for pred, arity in settings.body_preds:
        rows = atoms[pred]
        if len(rows) == 0:
            continue
        for i in range(arity):
            type_objects[settings.body_types[pred][i]].update(np.unique(rows[:, i]).tolist())

    cons = []
    for arg_type, objects in type_objects.items():
        n = len(objects)
        # a cap of max_vars is vacuous, as a rule has at most max_vars variables
        if n < settings.max_vars:
            logger.debug(f'max_vars {arg_type} {n}')
            cons.append(f":- clause(C), #count{{V : var_type(C, V, {arg_type})}} > {n}.")
    return cons

def generate_singleton_encoding(max_size=4):
    """Return the ASP rules that find the total position sets of each body predicate.

    A set of argument positions of P is total if P contains every combination of
    domain values at those positions. The domain of a type is every value that occurs
    in a position of that type. Positions I1 < ... < In are only checked when P has
    more than n arguments. For instance, the rules for two positions are:

        not_total2(P, I1, I2) :- pred(P, A), A > 2, I1 < I2, type(P, I1, T1), type(P, I2, T2),
            domain(T1, X1), domain(T2, X2), not holds2(P, I1, I2, X1, X2).
        total2(P, I1, I2) :- pred(P, A), A > 2, I1 < I2, type(P, I1, _), type(P, I2, _),
            not not_total2(P, I1, I2).

    not_total2 holds if some combination (X1, X2) is missing from P. total2 holds otherwise.
    """
    lines = []
    for n in range(1, max_size + 1):
        suffix = str(n) if n > 1 else ""
        indices = [f"I{i}" for i in range(1, n + 1)]
        types = [f"T{i}" for i in range(1, n + 1)]
        values = [f"X{i}" for i in range(1, n + 1)]
        idx_str = ", ".join(indices)

        # P has more than n arguments, and the positions are in increasing order
        pred_cond = [f"pred(P, A), A > {n}"] if n > 1 else ["pred(P, _)"]
        order = [f"{indices[i]} < {indices[i+1]}" for i in range(n - 1)]

        # not_totalN: some combination of domain values is missing from P at these positions
        not_total_body = (pred_cond + order
                          + [f"type(P, {idx}, {t})" for idx, t in zip(indices, types)]
                          + [f"domain({t}, {v})" for t, v in zip(types, values)]
                          + [f"not holds{suffix}(P, {idx_str}, {', '.join(values)})"])
        lines.append(f"not_total{suffix}(P, {idx_str}) :- {', '.join(not_total_body)}.")

        # totalN: no combination is missing
        total_body = (pred_cond + order
                      + [f"type(P, {idx}, _)" for idx in indices]
                      + [f"not not_total{suffix}(P, {idx_str})"])
        lines.append(f"total{suffix}(P, {idx_str}) :- {', '.join(total_body)}.")

    return "\n".join(lines)

def deduce_non_singletons(settings, solver):
    """Deduce constraints that forbid body literals which cannot fail.

    Assume a set of argument positions of P is total (see generate_singleton_encoding).
    Assume also that every other variable of a P literal is a singleton, so it occurs
    nowhere else in the rule. Then the literal holds whatever the values at the total
    positions are. Therefore the literal is redundant, and a constraint forbids it.

    For instance, suppose cell(R, C, V) contains a value for every row R and column C.
    Then {R, C} is total, and the constraint forbids cell(R, C, V) when V is a singleton.
    Sets of up to four positions are checked, from the largest set down. A constraint
    is skipped if a larger total set of P already gave a constraint on fewer singletons.
    """
    if not settings.body_types:
        return []

    max_arity = max((a for p, a in settings.body_preds), default=0)
    max_size = min(max_arity, 4) # Limit to 4 as in the original code

    encoding = []
    for p, a in settings.body_preds:
        if a > 1:
            encoding.append(f'pred({p},{a}).')

        for i, t in enumerate(settings.body_types[p]):
            encoding.append(f'domain({t},X):- holds({p},{i},X).')
            encoding.append(f'type({p},{i},{t}).')

        # holdsN(p, I1..In, X1..Xn): p has values X1..Xn at positions I1..In
        args = [f'V{i}' for i in range(a)]
        arg_str = ','.join(args)
        for size in range(1, max_size + 1):
            # totalN only reads holdsN when the arity is above N, but holds also gives the domains
            if size > 1 and size >= a:
                break
            pred_name = f"holds{size}" if size > 1 else "holds"
            for indices in combinations(range(a), size):
                idx_str = ','.join(map(str, indices))
                val_str = ','.join(args[i] for i in indices)
                encoding.append(f'{pred_name}({p},{idx_str},{val_str}):- {p}({arg_str}).')

    solver.add('singletons', [], '\n'.join(encoding + [generate_singleton_encoding(max_size)]))
    solver.ground([('singletons', [])])

    arity = {p: a for p, a in settings.body_preds}
    # emitted[p]: the singleton variable sets of the constraints already added for p
    emitted, cons = defaultdict(set), []
    rec = settings.recursion_enabled and settings.max_rules == 2 and not settings.pi_enabled
    clause = 'C' if rec else '_'
    guard = 'C,' if rec else ''
    for n in range(max_size, 0, -1):
        signature = f'total{n}' if n > 1 else 'total'
        for atom in solver.symbolic_atoms.by_signature(signature, arity=n + 1):
            p = atom.symbol.arguments[0].name
            total = {arg.number for arg in atom.symbol.arguments[1:]}
            args = [f'V{i}' for i in range(arity[p])]
            singleton_vars = frozenset(v for i, v in enumerate(args) if i not in total)
            if not singleton_vars or any(x <= singleton_vars for x in emitted[p]):
                continue
            # The conditions are listed in variable order so the constraint text is the same in every run
            conditions = ','.join(f'used_at_most_once({guard}{v})' for v in args if v in singleton_vars)
            cons.append(f':- body_literal({clause}, {p}, {arity[p]}, {format_args(args)}), {conditions}.')
            emitted[p].add(singleton_vars)
    # Sorted so the order does not depend on the iteration order of settings.body_preds
    return sorted(cons)

def redundant_exclusions(found):
    """Return the (key, p, q) of implies-not properties that another found property implies.

    An implies-not property for (P,Q) is fixed by S, the set of (P position, Q position)
    pairs that share a variable. If no P atom agrees with a Q atom on S, none agrees on any
    superset of S, and the constraint for S fires whenever the one for the superset does.
    So a property is redundant if another one for the same predicates has a subset of S,
    or the same S with the two literals swapped.
    """
    def flip(s):
        return frozenset((j, i) for i, j in s)

    # orient every property from the smaller predicate name to the larger one
    groups = defaultdict(list)
    for key, p, q, shared in found:
        if shared is None:
            continue
        if p > q:
            groups[(q, p)].append((flip(shared), key, p, q))
        else:
            groups[(p, q)].append((shared, key, p, q))

    redundant = set()
    for (p, q), entries in groups.items():
        kept = []
        for s, key, p1, q1 in sorted(entries, key=lambda e: (len(e[0]), sorted(e[0]))):
            # with P == Q, swapping the literals turns S into flip(S)
            forms = (s, flip(s)) if p == q else (s,)
            if any(k <= f for k in kept for f in forms):
                redundant.add((key, p1, q1))
            else:
                kept.append(s)
    return redundant

def symmetry_ban(settings, p, key):
    """Return (i, j) such that literals of p with V_i > V_j are redundant, or None

    key says p is invariant under the argument permutation g. We keep the
    lexicographically smallest literal in each orbit, so we ban V_i > V_g(i) where i
    is the first position g moves. We skip g if it swaps an input and an output
    """
    _, ys = key.split('_')
    g = tuple(ord(c) - ord('a') for c in ys)
    if settings.has_directions:
        dirs = settings.directions[p]
        if any(dirs[k] != dirs[g[k]] for k in range(len(g))):
            return None
    i = next(k for k in range(len(g)) if g[k] != k)
    return (i, g[i])

def swap_order(key):
    """Return (X, Y) such that adding X < Y keeps one copy of the constraint for key, or None

    If ys is xs permuted by an involution g, swapping the two literals of p(xs), p(ys) gives
    the same constraint, so gringo grounds every pair twice. Of p(t) and p(g(t)), exactly one
    has t_i < t_g(i) at the first position i that g moves, so we keep only that copy
    """
    left, right = key.split('_')[-2:]
    if left == right or sorted(left) != sorted(right):
        return None
    g = [left.index(c) for c in right]
    if any(g[g[k]] != k for k in range(len(g))):
        return None
    i = next(k for k in range(len(g)) if g[k] != k)
    return (left[i].upper(), left[g[i]].upper())

def deduce_bk_props(settings, atoms):
    """Find the properties between pairs of body predicates P and Q that hold in the BK.

    atoms is {pred: rows} from read_body_atoms. For each pattern (xs, ys) from
    prop_patterns, there are two properties:
      not_<xs>_<ys>(P,Q): P(xs) implies not Q(ys). P is non-empty, and no atom of P
                          agrees with an atom of Q on the shared variables.
      <xs>_<ys>(P,Q):     P(xs) implies Q(ys). Every variable of ys occurs in xs. P is
                          non-empty, and every atom of P, projected onto ys, is an atom of Q.
    Both properties require P and Q to have the same types on the shared variables.
    If xs == ys, implies-not requires P < Q, because implies-not is symmetric. In the
    same case, implies requires P != Q.

    Each property is a set check on projections. A projection is the set of a
    predicate's atoms restricted to some argument positions. Each projection is
    computed once and reused, so no join is grounded. For instance, for the pattern
    (A,B), (B,C), implies-not holds for (P,Q) if no second argument of a P atom is
    the first argument of a Q atom.
    """
    arities = {a for _, a in settings.body_preds}
    patterns = prop_patterns(settings, arities)
    cons = prop_constraints(patterns)

    # Each body predicate's atoms as a set of tuples of integer ids. The ids come from
    # read_body_atoms, so atoms of different predicates can be compared.
    rows, preds_by_arity = {}, defaultdict(list)
    for p, a in settings.body_preds:
        rows[p] = set(map(tuple, atoms[p].tolist()))
        preds_by_arity[a].append(p)
    if settings.body_types:
        types = {p: tuple(settings.body_types[p]) for p, _ in settings.body_preds}
    else:
        types = {p: ('t',) * a for p, a in settings.body_preds}
    symbol = {p: clingo.Function(p) for p, _ in settings.body_preds}

    # proj(p, cols) is the projection of p onto the argument positions cols
    projections = {}
    def proj(p, cols):
        s = projections.get((p, cols))
        if s is None:
            s = projections[(p, cols)] = {tuple(r[c] for c in cols) for r in rows[p]}
        return s

    found = []
    for xs, ys in patterns:
        left, right = ''.join(x.lower() for x in xs), ''.join(y.lower() for y in ys)
        pos_x = {v: i for i, v in enumerate(xs)}
        # (P position, Q position) for every variable that P and Q share
        shared = [(pos_x[y], j) for j, y in enumerate(ys) if y in pos_x]
        p_shared = tuple(i for i, _ in shared)
        q_shared = tuple(j for _, j in shared)
        implies = set(ys) <= set(xs)
        p_onto_ys = tuple(pos_x[y] for y in ys) if implies else None

        for p in preds_by_arity[len(xs)]:
            if not rows[p]:
                continue
            for q in preds_by_arity[len(ys)]:
                if any(types[p][i] != types[q][j] for i, j in shared):
                    continue
                if (xs != ys or symbol[p] < symbol[q]) and proj(p, p_shared).isdisjoint(proj(q, q_shared)):
                    found.append((f'not_{left}_{right}', p, q, frozenset(shared)))
                if implies and (xs != ys or p != q) and proj(p, p_onto_ys) <= rows[q]:
                    found.append((f'{left}_{right}', p, q, None))

    redundant = redundant_exclusions(found)
    bans, constraints = set(), []
    for key, p, q, _ in found:
        logger.debug(f'BKCON prop({key},({p},{q})).')
        # a symmetry of p becomes a ban, which makes the pair constraint redundant
        if p == q and not key.startswith('not_'):
            ban = symmetry_ban(settings, p, key)
            if ban:
                bans.add(f'sym_ban({symbol[p]},{ban[0]},{ban[1]}).')
                continue
        if (key, p, q) in redundant:
            continue
        con = cons[key].format(p=p, q=q)
        order = swap_order(key) if p == q else None
        if order:
            con = f'{con[:-1]}, {order[0]} < {order[1]}.'
        constraints.append(f':- {con}')
    # The constraint order can change which of several equally good programs the
    # search finds first. Sorting makes the order independent of the loops above.
    return sorted(bans) + sorted(constraints)

def find_type_unreachable_relations(settings):
    """Body predicates whose types cannot connect to the head's types, so no rule can use them.
    Skipped with predicate invention, as invented clauses have their own heads"""
    if not settings.head_types or settings.pi_enabled:
        return set()
    reachable = set(settings.head_types)
    changed = True
    while changed:
        changed = False
        for p, _ in settings.body_preds:
            ts = set(settings.body_types[p])
            if ts & reachable and not ts <= reachable:
                reachable |= ts
                changed = True
    return {(p, a) for p, a in settings.body_preds
            if not set(settings.body_types[p]) <= reachable}

def _bk_type_domains_and_universal(settings, atoms):
    """Return (dom, univ) over BK-only ground atoms for typed body predicates.

    dom maps each type name to the set of integer atom IDs appearing in BK for that type.
    univ is the sorted list of (pred, arity, type_tuple) whose BK extension equals the
    full Cartesian product of its argument type domains.
    """
    if not settings.body_types or not settings.datalog or settings.non_datalog_flag or not settings.body_preds:
        return {}, []

    dom = defaultdict(set)
    for p, a in settings.body_preds:
        ts = settings.body_types.get(p)
        if not ts or len(ts) != a:
            return {}, []
        rows = atoms[p]
        if len(rows) > 0:
            for i, t in enumerate(ts):
                dom[t].update(rows[:, i].tolist())

    univ = []
    for p, a in sorted(settings.body_preds):
        ts = settings.body_types[p]
        prod = math.prod(len(dom[t]) for t in ts)
        if prod > 0 and len(atoms[p]) == prod:
            univ.append((p, a, tuple(ts)))
    return dom, univ

def find_safe_pointless_universal(settings, base_solver, atoms, dom, univ):
    """Return the universal body predicates (p, a) that can be dropped before search.

    A predicate is universal when its extension is the full Cartesian product of its
    argument type domains (over BK + examples). Even though universal predicates never
    rule out any examples, we cannot drop all of them for two reasons:
      1. Expressivity (Datalog head-variable binding): in `f(V0, V1) :- r(V0), role(V1)`,
         dropping `role/1` can leave `V1` with no legal binder, making the rule unlearnable.
      2. Minimality (rule size): in `h(V0, V1, V2) :- r(V2), u(V0, V1)` (size 2), dropping
         the binary universal `u/2` forces two unary binders `role(V0), role(V1)` (size 3).

    The argument univ lists the predicates that are universal over the BK only. This
    function also checks the examples.

    Note on connectivity: dropping a universal predicate `u(X, Y)` can disconnect part of
    a rule body from the head, which the generator forbids. This loses nothing because a
    component with no head variable evaluates to a constant (true/false) on all examples.

    Therefore a universal predicate is dropped only when neither expressivity nor minimal
    size is affected:
      - C1. None of its argument types appear in head_types (e.g. `index/1`, `bounds/1`).
      - C2. It has arity >= 2, at most one argument has a head type (so 1 unary binder can
        replace it at identical size, e.g. `input_drop(agent, mypos)` -> `role(agent)` when
        head_types = (ex, agent), whereas `u(t, t)` in `h(t, t, s)` is kept), and that
        head type has a kept unary universal predicate whose domain size is at least its
        multiplicity in head_types.

    A drop is applied only if the remaining predicates still cover every BK type domain.
    Therefore deduce_type_cons sees the same domains, and univ stays valid. For instance,
    this check keeps action_noop/1.
    Tester.find_pointless_relations() already removes duplicate unary universal predicates.
    """
    if (
        not univ
        or settings.all_opt
        or settings.has_directions
        or settings.non_datalog_flag
        or settings.recursion_enabled
        or settings.pi_enabled
        or not settings.head_types
    ):
        return set()

    from janus_swi import query_once

    # Require examples to be loaded in Prolog so we don't miss out-of-BK example constants
    if not query_once('current_predicate(pos_index/2) ; current_predicate(neg_index/2)')['truth']:
        return set()

    head_type_counts = Counter(settings.head_types)
    head_ts = set(head_type_counts)

    # find the head types for which an example has a constant that is not in the BK
    # a universal predicate contains every BK value of its types, so for each type
    # we read the BK values from the smallest one
    univ_types_in_head = {t for _, _, ts in univ for t in ts if t in head_ts}
    bk_str_dom = defaultdict(set)
    rep_pred = {}
    for p, a, ts in sorted(univ, key=lambda u: len(atoms[u[0]])):
        for t in ts:
            if t in univ_types_in_head and t not in rep_pred:
                rep_pred[t] = (p, a, ts)

    for t, (p, a, ts) in rep_pred.items():
        cols = [i for i, tp in enumerate(ts) if tp == t]
        for atom in base_solver.symbolic_atoms.by_signature(p, arity=a):
            args = atom.symbol.arguments
            for i in cols:
                bk_str_dom[t].add(str(args[i]))

    out_of_bk_head_types = set()
    for pos_idx, t in enumerate(settings.head_types):
        if t not in univ_types_in_head or t in out_of_bk_head_types:
            continue
        q = (
            f'(findall(_X, ('
            f'(current_predicate(pos_index/2), pos_index(_, _A) ; current_predicate(neg_index/2), neg_index(_, _A)), '
            f'_A =.. [_|_Args], nth0({pos_idx}, _Args, _X)'
            f'), _All), sort(_All, _Uniq), maplist(term_string, _Uniq, S))'
        )
        ex_vals = set(query_once(q)['S'])
        if not ex_vals.issubset(bk_str_dom[t]):
            out_of_bk_head_types.add(t)

    # Filter to predicates still universal over BK + examples
    univ_all = [
        (p, a, ts)
        for p, a, ts in univ
        if not (set(ts) & out_of_bk_head_types)
    ]
    if not univ_all:
        return set()

    # a unary predicate can bind n distinct variables only if its domain has at least n values
    c2_unary_ok = {
        ts[0]
        for _, a, ts in univ_all
        if a == 1 and ts[0] in head_ts and len(dom[ts[0]]) >= head_type_counts[ts[0]]
    }

    cand_drop = set()
    for p, a, ts in univ_all:
        hit_head = set(ts) & head_ts
        if not hit_head:
            cand_drop.add((p, a))
        elif a >= 2 and sum(t in head_ts for t in ts) <= 1 and all(t in c2_unary_ok for t in hit_head):
            cand_drop.add((p, a))

    if not cand_drop:
        return set()

    rem_dom = defaultdict(set)
    for p, a in settings.body_preds:
        if (p, a) in cand_drop:
            continue
        ts = settings.body_types[p]
        rows = atoms[p]
        if len(rows) > 0:
            for i, t in enumerate(ts):
                rem_dom[t].update(rows[:, i].tolist())

    return {
        (p, a)
        for p, a in cand_drop
        if all(rem_dom[t] == dom[t] for t in set(settings.body_types[p]))
    }

def deduce_universal_relations(settings, univ):
    """Return {(p, a)} of body predicates universal over the BK type domains.

    Tester.is_literal_redundant uses the result to skip the Prolog query for a universal
    literal whose arguments the body already binds. The skip is sound because BK atoms bind
    every variable in the body of a non-recursive, non-PI Datalog rule. So the domains
    come from the BK only, unlike find_safe_pointless_universal, which also checks the
    examples.
    """
    if settings.recursion_enabled or settings.pi_enabled:
        return set()
    return {(p, a) for p, a, _ in univ}

def get_bk_cons(settings, tester):
    """Main function to gather all BK-derived constraints."""
    with stats.duration('load bkcons'):
        logger.info(f'Finding pointless rules')
        pointless = settings.pointless = tester.find_pointless_relations()
        for p, a in pointless:
            logger.info(f'Pointless relation: {p}/{a}')
        # Remove type-unreachable predicates by the same route as pointless ones
        unreachable = find_type_unreachable_relations(settings) - pointless
        for p, a in sorted(unreachable):
            logger.info(f'Type-unreachable relation: {p}/{a}')
        pointless |= unreachable
        for p, a in pointless:
            settings.body_preds.remove((p, a))

        base_solver = clingo.Control(['-Wnone'], logger=lambda code, msg: None)
        try:
            base_solver.load(str(settings.bk_file))
            base_solver.ground([('base', [])])
        except Exception:
            logger.info('Loading recalls FAILURE')
            settings.datalog = False
            return []

        settings.datalog = True
        bkcons = []

        # Read the body predicates' ground atoms once. The recall, type, and property
        # checks all use them.
        atoms = read_body_atoms(settings, base_solver)
        dom, univ = _bk_type_domains_and_universal(settings, atoms)

        safe_univ = find_safe_pointless_universal(settings, base_solver, atoms, dom, univ)
        if safe_univ:
            for p, a in sorted(safe_univ):
                logger.info(f'Pointless universal relation: {p}/{a}')
                settings.pointless.add((p, a))
                settings.body_preds.discard((p, a))
            # Domains are preserved by the guard, so remaining universal predicates are unchanged
            univ = [u for u in univ if (u[0], u[1]) not in safe_univ]

        settings.universal_relations = deduce_universal_relations(settings, univ)

    logger.info(f'Loading recalls')
    with stats.duration('recalls'):
        recalls_cons = deduce_recalls(settings, atoms)
    for x in recalls_cons:
        logger.debug(f'recall: {x}')
    bkcons.extend(recalls_cons)

    logger.info(f'Loading BK cons')
    with stats.duration('bkcons'):
        singletons = deduce_non_singletons(settings, base_solver)
        for x in singletons:
            logger.debug(f'singletons {x}')
        bkcons.extend(singletons)

        type_cons = deduce_type_cons(settings, atoms)
        for x in type_cons:
            logger.debug(f'type_con {x}')
        bkcons.extend(type_cons)

        results = deduce_bk_props(settings, atoms)
        bkcons.extend(results)

    return bkcons

def deduce_neg_example_recalls(settings, atoms):
    """Set the recalls of neg_fact, the negative examples, in settings.recalls.

    atoms has one entry per negative example: the list of its argument strings.
    The recall of a mask is the largest number of distinct examples that agree on
    every bound position (see max_group_sizes). The all-free mask counts every
    example, duplicates included.

    The recalls order the literals of a rule for testing, so they follow:
    Jan Struyf, Hendrik Blockeel: Query Optimization in Inductive Logic Programming
    by Reordering Literals. ILP 2003: 329-346
    """
    arity = len(settings.head_literal.arguments)
    pred = 'neg_fact'
    all_recalls = {(pred, (0,) * arity): len(atoms)}

    # Replace each argument string by an integer id, then keep the distinct examples,
    # because a duplicate example is not a separate answer
    ids = {}
    rows = np.array([[ids.setdefault(args[i], len(ids)) for i in range(arity)] for args in atoms],
                    dtype=np.int64).reshape(len(atoms), arity)
    rows = np.unique(rows, axis=0)
    for var_subset, recall in max_group_sizes(rows, generate_binary_strings(arity)).items():
        all_recalls[(pred, var_subset)] = recall

    settings.recalls.update(all_recalls)
