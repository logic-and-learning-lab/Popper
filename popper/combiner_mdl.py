# Code and ideas from the papers:

# Andrew Cropper, Céline Hocquette:
# Learning Logic Programs by Combining Programs. ECAI 2023: 501-508

# Céline Hocquette, Andreas Niskanen, Matti Järvisalo, Andrew Cropper:
# Learning MDL Logic Programs from Noisy Data. AAAI 2024: 10553-10561

import heapq
from operator import itemgetter
import time
import numpy as np
from . import maxsat
from ortools.sat.python import cp_model
from pysat.formula import IDPool
from . import stats
from . import logger
from bitarray import bitarray
from bitarray.util import zeros, ones, count_and, any_and
from . util import prog_is_recursive, prog_has_invention, calc_prog_size, reduce_prog, calc_rule_size
from . state import update_best_hypothesis

POS_EXAMPLE_WEIGHT = 1
NEG_EXAMPLE_WEIGHT = 1
_DOM_MAX_WORDS = 64


class _DomBucket:
    """Dense contiguous per-size pool arrays for vectorized dominance filtering."""
    __slots__ = (
        'n', 'cap', 'w_pos', 'w_neg',
        'hashes', 'pos_bas', 'neg_bas',
        'tp', 'fp', 'pos_words', 'neg_words',
    )

    def __init__(self, w_pos, w_neg, cap=64):
        self.n = 0
        self.cap = cap
        self.w_pos = w_pos
        self.w_neg = w_neg
        self.hashes = []
        self.pos_bas = []
        self.neg_bas = []
        self.tp = np.empty(cap, dtype=np.int32)
        self.fp = np.empty(cap, dtype=np.int32)
        self.pos_words = np.empty((w_pos, cap), dtype=np.uint64)
        self.neg_words = np.empty((w_neg, cap), dtype=np.uint64)

    def _grow(self):
        new_cap = self.cap * 2
        new_tp = np.empty(new_cap, dtype=np.int32)
        new_tp[:self.n] = self.tp[:self.n]
        self.tp = new_tp

        new_fp = np.empty(new_cap, dtype=np.int32)
        new_fp[:self.n] = self.fp[:self.n]
        self.fp = new_fp

        new_pw = np.empty((self.w_pos, new_cap), dtype=np.uint64)
        new_pw[:, :self.n] = self.pos_words[:, :self.n]
        self.pos_words = new_pw

        new_nw = np.empty((self.w_neg, new_cap), dtype=np.uint64)
        new_nw[:, :self.n] = self.neg_words[:, :self.n]
        self.neg_words = new_nw

        self.cap = new_cap

    def add(self, prog_hash, tp, fp, pos_ba, neg_ba, pw, nw):
        idx = self.n
        if idx == self.cap:
            self._grow()
        self.hashes.append(prog_hash)
        self.pos_bas.append(pos_ba)
        self.neg_bas.append(neg_ba)
        self.tp[idx] = tp
        self.fp[idx] = fp
        if self.w_pos:
            self.pos_words[:, idx] = pw
        if self.w_neg:
            self.neg_words[:, idx] = nw
        self.n = idx + 1
        return idx

    def remove_at(self, idx):
        last = self.n - 1
        moved_hash = None
        if idx != last:
            moved_hash = self.hashes[last]
            self.hashes[idx] = moved_hash
            self.pos_bas[idx] = self.pos_bas[last]
            self.neg_bas[idx] = self.neg_bas[last]
            self.tp[idx] = self.tp[last]
            self.fp[idx] = self.fp[last]
            if self.w_pos:
                self.pos_words[:, idx] = self.pos_words[:, last]
            if self.w_neg:
                self.neg_words[:, idx] = self.neg_words[:, last]
        self.hashes.pop()
        self.pos_bas.pop()
        self.neg_bas.pop()
        self.n = last
        return moved_hash


def _bitarray_to_u64(ba, pad_bytes, w_limit):
    raw = ba.tobytes()
    if pad_bytes:
        raw += pad_bytes
    arr = np.frombuffer(raw, dtype=np.uint64)
    if len(arr) > w_limit:
        return arr[:w_limit]
    return arr

class SetCoverProgressPrinter(cp_model.CpSolverSolutionCallback):
    def __init__(self, rule_vars, num_pos, num_neg,
                 ruleid_to_rule, ruleid_to_size, ruleid_to_pos, ruleid_to_neg,
                 settings, state):
        cp_model.CpSolverSolutionCallback.__init__(self)
        self.rule_vars = rule_vars
        self.num_pos = num_pos
        self.num_neg = num_neg
        self.ruleid_to_rule = ruleid_to_rule
        self.ruleid_to_size = ruleid_to_size # Needed for size calculation
        self.ruleid_to_pos = ruleid_to_pos
        self.ruleid_to_neg = ruleid_to_neg
        self.settings = settings
        self.state = state

    def on_solution_callback(self):
        selected = [k for k, var in self.rule_vars.items() if self.Value(var)]

        # 1. Calculate Complexity (Size) directly from selected rules
        current_hypothesis_size = sum(self.ruleid_to_size[k] for k in selected)

        # 2. Compute exact coverage from rule bitarrays (fn_vars/fp_vars are one-sided)
        pos_covered = zeros(self.num_pos)
        neg_covered = zeros(self.num_neg)
        for k in selected:
            pos_covered |= self.ruleid_to_pos[k]
            neg_covered |= self.ruleid_to_neg[k]
        tp_count = pos_covered.count(1)
        fp_count = neg_covered.count(1)
        fn_count = self.num_pos - tp_count
        tn_count = self.num_neg - fp_count

        # 3. Reconstruct Hypothesis
        hypothesis = [self.ruleid_to_rule[k] for k in selected]

        update_best_hypothesis(
            self.settings,
            self.state,
            hypothesis,
            current_hypothesis_size,
            (tp_count, fn_count, tn_count, fp_count),
        )



class CombinerMDL:

    def __init__(self, settings, tester, state):
        self.settings = settings
        self.tester = tester
        self.state = state

        # maps hypothesis_hash:int -> pos_covered:bitarray
        self.coverage_pos = {}

        # maps hypothesis_hash:int -> neg_covered:bitarray
        self.coverage_neg = {}

        # maps hypothesis_hash:int -> hypothesis
        self.prog_lookup = {}

        # maps hypothesis_hash:int -> (size, tp, fp)
        self.scores = {}

        # stores hypothesis hashes that can be added to the combiner
        self.saved_progs = set()

        # temp store of hypothesis hashes until we need call combine
        self.to_combine = set()

        self.inconsistent = set()

        self._pool_version = 0
        self._p1_witnesses = None
        self._p1_version = (-1, -1)

        # Buckets for best_pool_spec_bound: noisy rules (fp > 0) indexed by
        # base = size + fp <= max_body + 1, lazily sorted descending by tp
        self._spec_max_base = settings.max_body + 1
        self._spec_sorted = [[] for _ in range(self._spec_max_base + 1)]
        self._spec_buf = [[] for _ in range(self._spec_max_base + 1)]
        self._spec_dirty_removals = [0] * (self._spec_max_base + 1)
        self._ss_version = -1
        self._ss_buckets = []

        # Dense per-size buckets for decide_whether_to_combine dominance checks
        pos_bytes = (tester.num_pos + 7) // 8
        neg_bytes = (tester.num_neg + 7) // 8
        self._pos_pad = b'\x00' * ((-pos_bytes) % 8)
        self._neg_pad = b'\x00' * ((-neg_bytes) % 8)
        self._w_pos = min((pos_bytes + len(self._pos_pad)) // 8, _DOM_MAX_WORDS)
        self._w_neg = min((neg_bytes + len(self._neg_pad)) // 8, _DOM_MAX_WORDS)
        self._dom_buckets = {}
        self._dom_loc = {}

    def add_prog(self, prog, prog_size, test_result):
        with stats.duration('add_prog'):
            if self.decide_whether_to_combine(prog, prog_size, test_result):
                state = self.state
                
                # MOVE SOMEWHERE ELSE LATER
                if state.min_size is None:
                    state.min_size = prog_size
                self.to_combine.add(hash(prog))

    def _remove_prog(self, prog_hash):
        if prog_hash in self.saved_progs:
            self.saved_progs.remove(prog_hash)
        else:
            self.to_combine.remove(prog_hash)

        k_pos = self.coverage_pos.pop(prog_hash)
        k_neg = self.coverage_neg.pop(prog_hash)

        self.state.success_sets_noise.discard((k_pos, k_neg))

        size, _tp, fp = self.scores.pop(prog_hash)
        del self.prog_lookup[prog_hash]

        if fp > 0:
            base = size + fp
            if base <= self._spec_max_base:
                self._spec_dirty_removals[base] += 1

        loc = self._dom_loc.pop(prog_hash, None)
        if loc is not None:
            size1, idx = loc
            moved = self._dom_buckets[size1].remove_at(idx)
            if moved is not None:
                self._dom_loc[moved] = (size1, idx)

    def _flush_spec_bucket(self, base):
        buf = self._spec_buf[base]
        sorted_list = self._spec_sorted[base]
        if self._spec_dirty_removals[base]:
            scores = self.scores
            sorted_list = [e for e in sorted_list if e[2] in scores]
            if buf:
                buf = [e for e in buf if e[2] in scores]
            self._spec_dirty_removals[base] = 0
        if buf:
            sorted_list.extend(buf)
            sorted_list.sort(key=itemgetter(0), reverse=True)
            self._spec_buf[base] = []
        self._spec_sorted[base] = sorted_list

    def _get_ss_buckets(self):
        if self.state.success_sets_version != self._ss_version:
            max_base = self._spec_max_base
            buckets = [[] for _ in range(max_base + 1)]
            for known_pos, known_size in self.state.success_sets.items():
                if known_size <= max_base:
                    buckets[known_size].append((known_pos.count(1), known_pos))
            for bucket in buckets:
                if len(bucket) > 1:
                    bucket.sort(key=itemgetter(0), reverse=True)
            self._ss_buckets = buckets
            self._ss_version = self.state.success_sets_version
        return self._ss_buckets

    # Returns the smallest size from which every specialisation of a new rule r can be pruned, given that r covers pos_covered (tp positives)
    # current_bound is the bound we already have for r and max_rule_size is the largest size a rule can have
    # A known rule w is either a clean rule from success_sets or a rule in the pool
    # Suppose r has a specialisation r' and w covers most of the positives of r
    # Swapping r' for w adds at most size(w) + fp(w) + missed to the MDL, where missed is the number of positives of r that w does not cover
    # The swap also removes at least size(r') from the MDL, so no r' of size at least size(w) + fp(w) + missed can beat w
    # For instance, if w has size 3, covers 1 negative and covers {e1, e2, e3}, and r covers {e1, e2, e3, e4}, then w misses only e4
    # So the bound is 3 + 1 + 1 = 5 and we prune every specialisation of r of size 5 or more
    # The swap may replace a perfect r' with an imperfect w of equal MDL, which is fine because we only need one optimal hypothesis
    def best_pool_spec_bound(self, pos_covered, tp, current_bound, max_rule_size):
        # A bound above max_rule_size prunes nothing, so we only look for bounds up to max_rule_size
        best_bound = current_bound if current_bound < max_rule_size + 1 else max_rule_size + 1
        max_b = best_bound - 1
        if max_b > self._spec_max_base:
            max_b = self._spec_max_base

        # A clean rule covers no negatives, so its bound is its size plus the positives of r it misses
        if self.state.success_sets:
            ss_buckets = self._get_ss_buckets()
            base = 1
            while base < best_bound and base <= max_b:
                bucket = ss_buckets[base]
                if bucket:
                    min_tp = tp - (best_bound - base) + 1
                    for known_tp, known_pos in bucket:
                        if known_tp < min_tp:
                            break
                        bound = base + tp - count_and(pos_covered, known_pos)
                        if bound < best_bound:
                            best_bound = bound
                            min_tp = tp - (best_bound - base) + 1
                base += 1

        # Noisy pool rules with base = known_size + known_fp < best_bound (clean rules are already checked above)
        spec_sorted = self._spec_sorted
        spec_buf = self._spec_buf
        spec_dirty = self._spec_dirty_removals
        scores = self.scores

        base = 1
        while base < best_bound and base <= max_b:
            buf = spec_buf[base]
            dirty = spec_dirty[base]
            if len(buf) >= 64 or (dirty >= 64 and dirty * 2 >= len(spec_sorted[base]) + len(buf)):
                self._flush_spec_bucket(base)
                buf = spec_buf[base]
                dirty = spec_dirty[base]

            min_tp = tp - (best_bound - base) + 1
            if dirty:
                for known_tp, known_pos, h in spec_sorted[base]:
                    if known_tp < min_tp:
                        break
                    if h not in scores:
                        continue
                    bound = base + tp - count_and(pos_covered, known_pos)
                    if bound < best_bound:
                        best_bound = bound
                        min_tp = tp - (best_bound - base) + 1
                if buf:
                    for known_tp, known_pos, h in buf:
                        if known_tp < min_tp or h not in scores:
                            continue
                        bound = base + tp - count_and(pos_covered, known_pos)
                        if bound < best_bound:
                            best_bound = bound
                            min_tp = tp - (best_bound - base) + 1
            else:
                for known_tp, known_pos, _ in spec_sorted[base]:
                    if known_tp < min_tp:
                        break
                    bound = base + tp - count_and(pos_covered, known_pos)
                    if bound < best_bound:
                        best_bound = bound
                        min_tp = tp - (best_bound - base) + 1
                if buf:
                    for known_tp, known_pos, _ in buf:
                        if known_tp < min_tp:
                            continue
                        bound = base + tp - count_and(pos_covered, known_pos)
                        if bound < best_bound:
                            best_bound = bound
                            min_tp = tp - (best_bound - base) + 1
            base += 1

        # Nothing gave a usable bound, so return the bound we were given
        if best_bound > max_rule_size:
            return current_bound
        return best_bound

    def combine(self, size_change, last_combine_stage=False):        
        
        call_combine = len(self.to_combine) > 0 and (len(self.to_combine) >= self.settings.batch_size or size_change)
        
        if self.settings.recursion_enabled:
            call_combine = len(self.to_combine) > 0

        if not call_combine:
            return False

        with stats.duration('combine'):
            combine_result = self.update_best_prog(last_combine_stage=last_combine_stage)
        self.to_combine.clear()
        
        return combine_result

    def _dom_check(self, prog_size, pos_covered, neg_covered, tp, fp, pw, nw):
        buckets = self._dom_buckets
        if not buckets:
            return False, []

        best_wi = -1
        p_w = np.uint64(0)
        if self._w_pos:
            best_wi = int(np.argmax(np.bitwise_count(pw)))
            p_w = pw[best_wi]
            if not p_w:
                best_wi = -1

        # Pass 1: check if an existing rule (size1 <= prog_size) dominates the new rule
        for size1, bucket in buckets.items():
            if size1 > prog_size or bucket.n == 0:
                continue
            n = bucket.n
            slack = prog_size - size1
            tp_a = bucket.tp[:n]
            fp_a = bucket.fp[:n]

            if slack == 0:
                idx = np.flatnonzero((tp_a >= tp) & (fp_a <= fp))
                if idx.size == 0:
                    continue
                if best_wi >= 0:
                    idx = idx[(p_w & ~bucket.pos_words[best_wi, idx]) == 0]
                    if idx.size == 0:
                        continue
                pos_bas = bucket.pos_bas
                neg_bas = bucket.neg_bas
                for i in idx.tolist():
                    if count_and(pos_covered, pos_bas[i]) == tp:
                        if count_and(neg_bas[i], neg_covered) == int(fp_a[i]):
                            return True, []
            else:
                idx = np.flatnonzero((tp_a >= tp - slack) & (fp_a <= fp + slack))
                if idx.size == 0:
                    continue
                dtp = tp - tp_a[idx]
                np.maximum(dtp, 0, out=dtp)
                dfp = fp_a[idx] - fp
                np.maximum(dfp, 0, out=dfp)
                keep = (dtp + dfp) <= slack
                if not keep.any():
                    continue
                idx = idx[keep]
                if best_wi >= 0:
                    idx = idx[np.bitwise_count(p_w & ~bucket.pos_words[best_wi, idx]) <= slack]
                    if idx.size == 0:
                        continue
                pos_bas = bucket.pos_bas
                neg_bas = bucket.neg_bas
                for i in idx.tolist():
                    lost_pos_new = tp - count_and(pos_covered, pos_bas[i])
                    if lost_pos_new <= slack:
                        added_neg_old = int(fp_a[i]) - count_and(neg_bas[i], neg_covered)
                        if lost_pos_new + added_neg_old <= slack:
                            return True, []

        # Pass 2: check if the new rule dominates existing rules (size1 >= prog_size)
        local_delete = []
        best_nwi = -1
        n_w = np.uint64(0)
        if fp > 0 and self._w_neg:
            best_nwi = int(np.argmax(np.bitwise_count(nw)))
            n_w = nw[best_nwi]
            if not n_w:
                best_nwi = -1

        for size1, bucket in buckets.items():
            if size1 < prog_size or bucket.n == 0:
                continue
            n = bucket.n
            slack_b = size1 - prog_size
            tp_a = bucket.tp[:n]
            fp_a = bucket.fp[:n]

            if slack_b == 0:
                idx = np.flatnonzero((tp_a <= tp) & (fp_a >= fp))
                if idx.size == 0:
                    continue
                if best_nwi >= 0:
                    idx = idx[(n_w & ~bucket.neg_words[best_nwi, idx]) == 0]
                    if idx.size == 0:
                        continue
                pos_bas = bucket.pos_bas
                neg_bas = bucket.neg_bas
                hashes = bucket.hashes
                for i in idx.tolist():
                    if count_and(pos_bas[i], pos_covered) == int(tp_a[i]):
                        if count_and(neg_covered, neg_bas[i]) == fp:
                            local_delete.append(hashes[i])
            else:
                idx = np.flatnonzero((tp_a <= tp + slack_b) & (fp_a >= fp - slack_b))
                if idx.size == 0:
                    continue
                dtp = tp_a[idx] - tp
                np.maximum(dtp, 0, out=dtp)
                dfp = fp - fp_a[idx]
                np.maximum(dfp, 0, out=dfp)
                keep = (dtp + dfp) <= slack_b
                if not keep.any():
                    continue
                idx = idx[keep]
                if best_nwi >= 0:
                    idx = idx[np.bitwise_count(n_w & ~bucket.neg_words[best_nwi, idx]) <= slack_b]
                    if idx.size == 0:
                        continue
                pos_bas = bucket.pos_bas
                neg_bas = bucket.neg_bas
                hashes = bucket.hashes
                for i in idx.tolist():
                    lost_pos_old = int(tp_a[i]) - count_and(pos_bas[i], pos_covered)
                    if lost_pos_old <= slack_b:
                        added_neg_new = fp - count_and(neg_covered, neg_bas[i])
                        if lost_pos_old + added_neg_new <= slack_b:
                            local_delete.append(hashes[i])

        return False, local_delete

    def decide_whether_to_combine(self, prog, prog_size, test_result):
        pos_covered, neg_covered = test_result.pos_covered, test_result.neg_covered
        tp, fp = test_result.tp, test_result.fp

        # check whether we have already seen a program that covers these positives and negatives
        ignore_this_prog = (pos_covered, neg_covered) in self.state.success_sets_noise

        if not ignore_this_prog:
            pw = _bitarray_to_u64(pos_covered, self._pos_pad, self._w_pos) if self._w_pos else None
            nw = _bitarray_to_u64(neg_covered, self._neg_pad, self._w_neg) if self._w_neg else None
            ignore_this_prog, local_delete = self._dom_check(prog_size, pos_covered, neg_covered, tp, fp, pw, nw)
        else:
            local_delete = []

        # Only delete old candidates if their replacement will be retained.
        if ignore_this_prog:
            if fp == 0:
                if pos_covered not in self.state.success_sets or prog_size < self.state.success_sets[pos_covered]:
                    self.state.success_sets[pos_covered] = prog_size
                    self.state.success_sets_version += 1
            return False

        for k in local_delete:
            self._remove_prog(k)

        self.state.success_sets_noise.add((pos_covered, neg_covered))
        k = hash(prog)

        self.coverage_pos[k] = pos_covered
        self.coverage_neg[k] = neg_covered
        self.scores[k] = (prog_size, tp, fp)
        self.prog_lookup[k] = prog

        bucket = self._dom_buckets.get(prog_size)
        if bucket is None:
            bucket = _DomBucket(self._w_pos, self._w_neg)
            self._dom_buckets[prog_size] = bucket
        idx = bucket.add(k, tp, fp, pos_covered, neg_covered, pw, nw)
        self._dom_loc[k] = (prog_size, idx)

        if fp == 0:
            if pos_covered not in self.state.success_sets or prog_size < self.state.success_sets[pos_covered]:
                self.state.success_sets[pos_covered] = prog_size
                self.state.success_sets_version += 1
        else:
            base = prog_size + fp
            if base <= self._spec_max_base:
                self._spec_buf[base].append((tp, pos_covered, k))

        return True

    # Before the last combine stage apply only Filter 0, because later rules can break the bounds of the other filters and a removed rule never returns
    # At the last combine stage apply Filter 1 and then Filter 4 in rounds
    # We stop when a round removes less than 1% of the pool, because later rounds then cost much more than they remove
    # Filters 2 and 3 are temporarily disabled because they are too slow on large pools
    def filter_combine_programs(self, to_combine_set, last_combine_stage):
        xs = self.saved_progs | to_combine_set
        if not last_combine_stage:
            filters = [self._too_costly_rules_any_stage]
        else:
            filters = [self._too_costly_rules, self._conflict_group_rules]
            # filters.append(self._droppable_rules)
            # filters.append(self._dominated_rules)
        while xs:
            pool_size = len(xs)
            for f in filters:
                if not xs:
                    break
                to_delete = f(xs)
                for prog_hash in to_delete:
                    self._remove_prog(prog_hash)
                xs -= to_delete
            if pool_size - len(xs) < max(1, pool_size / 100):
                break

    # Filter 0: remove rule r if size(r) + fp(r) + min_sz >= best MDL, where min_sz is the smallest size of a pool rule
    # The bound also holds for rules generated later, because Popper generates rules in increasing size, so a later partner of r has size at least min_sz
    def _too_costly_rules_any_stage(self, xs):
        min_sz = min(self.scores[prog_hash][0] for prog_hash in xs)
        must_beat = self.state.best_hypothesis_mdl - min_sz
        return {prog_hash for prog_hash in xs if self.scores[prog_hash][0] + self.scores[prog_hash][2] >= must_beat}

    # Every single rule is scored as a hypothesis on its own, so a hypothesis with rule r that beats the best MDL has another rule, which we call its partner
    # The partner of r has size at least min_sz(r), the smallest size of a pool rule other than r, which is infinite if r is the only pool rule
    def _min_partner_sizes(self, xs):
        sizes = heapq.nsmallest(2, (self.scores[prog_hash][0] for prog_hash in xs))
        smallest = sizes[0]
        second = sizes[1] if len(sizes) == 2 else float('inf')
        return {prog_hash: second if self.scores[prog_hash][0] == smallest else smallest for prog_hash in xs}

    # Filter 1: remove rule r if num_uncovered + size(r) + fp(r) + min_sz(r) >= best MDL, where num_uncovered is the number of positive examples no pool rule covers
    # For instance, with best MDL 128, num_uncovered 90, and min_sz(r) 2, a rule of size 5 with 32 false positives costs at least 129, so we remove it
    def _too_costly_rules(self, xs):
        covered = zeros(self.tester.num_pos)
        for prog_hash in xs:
            covered |= self.coverage_pos[prog_hash]
        num_uncovered = self.tester.num_pos - covered.count(1)
        min_sz = self._min_partner_sizes(xs)
        must_beat = self.state.best_hypothesis_mdl - num_uncovered
        return {prog_hash for prog_hash in xs if self.scores[prog_hash][0] + self.scores[prog_hash][2] + min_sz[prog_hash] >= must_beat}

    # Filter 4: a group is a positive p, negatives N, and rules R0, where every pool rule that covers p either covers a negative in N or is in R0
    # Any hypothesis then misses p, covers a negative in N, or pays one literal of a rule in R0, so each group forces a cost of at least 1
    # Groups share no examples and each rule r is in R0 of at most size(r) groups, so the costs of different groups never coincide
    # For instance, if only r1, r2, and r3 cover p1, only r1 and r2 cover n1, and only r3 covers n2, then (p1, {n1, n2}, {}) forces one error
    # If a rule r4 with no negatives also covers p1, then (p1, {n1, n2}, {r4}) forces one error or one literal of r4
    # Remove rule r if size(r) + fp(r) + E(r) + max(min_sz(r), R(r)) >= best MDL, where E(r) and R(r) count the groups with empty and non-empty R0 that r does not touch
    # A rule touches a group if it covers a negative in N or is in R0, and we use max because a partner rule may pay for the R0 groups with its own literals
    def _conflict_group_rules(self, xs):
        num_pos, num_neg = self.tester.num_pos, self.tester.num_neg
        rules_covering = [[] for _ in range(num_pos)]
        for prog_hash in xs:
            for p in self.coverage_pos[prog_hash].search(1):
                rules_covering[p].append(prog_hash)

        # greedily pack groups, starting with the positives that the fewest rules cover
        unused_neg = ones(num_neg)
        budget = {prog_hash: self.scores[prog_hash][0] for prog_hash in xs}
        neg_group = {}
        r0_groups = {}
        group_has_r0 = []
        for p in sorted(range(num_pos), key=lambda p: len(rules_covering[p])):
            chosen = zeros(num_neg)
            r0 = []
            packed = True
            for prog_hash in rules_covering[p]:
                neg = self.coverage_neg[prog_hash]
                if any_and(neg, chosen):
                    continue
                i = (neg & unused_neg).find(1)
                if i >= 0:
                    chosen[i] = 1
                elif budget[prog_hash] > 0:
                    r0.append(prog_hash)
                else:
                    packed = False
                    break
            if not packed:
                continue
            g = len(group_has_r0)
            group_has_r0.append(bool(r0))
            for n in chosen.search(1):
                unused_neg[n] = 0
                neg_group[n] = g
            for prog_hash in r0:
                budget[prog_hash] -= 1
                r0_groups.setdefault(prog_hash, set()).add(g)

        num_r0 = sum(group_has_r0)
        num_plain = len(group_has_r0) - num_r0
        min_sz = self._min_partner_sizes(xs)
        best = self.state.best_hypothesis_mdl
        to_delete = set()
        for prog_hash in xs:
            size, _, fp = self.scores[prog_hash]
            partner = min_sz[prog_hash]
            # touching groups only lowers the bound, so skip rules that cannot reach the best MDL even if they touch no group
            if size + fp + num_plain + max(partner, num_r0) < best:
                continue
            touched = {neg_group[n] for n in self.coverage_neg[prog_hash].search(1) if n in neg_group}
            touched |= r0_groups.get(prog_hash, set())
            touched_r0 = sum(1 for g in touched if group_has_r0[g])
            plain = num_plain - (len(touched) - touched_r0)
            with_r0 = num_r0 - touched_r0
            if size + fp + plain + max(partner, with_r0) >= best:
                to_delete.add(prog_hash)
        return to_delete

    # For each negative example n, neg_count[n] is the number of pool rules that cover n, and neg_inter[n] is the positives that all of them cover
    # neg_inter[n] is None once it is empty, because an empty intersection stays empty and n then cancels nothing
    # If needed is given, we only compute these for the negatives in needed
    def _negative_coverage(self, xs, needed=None):
        neg_count, neg_inter = {}, {}
        for prog_hash in xs:
            pos = self.coverage_pos[prog_hash]
            neg = self.coverage_neg[prog_hash]
            if needed is not None:
                neg = neg & needed
            for n in neg.search(1):
                count = neg_count.get(n)
                if count is None:
                    neg_count[n] = 1
                    neg_inter[n] = pos
                    continue
                neg_count[n] = count + 1
                inter = neg_inter[n]
                if inter is None:
                    continue
                # copy on the second hit, then intersect in place
                if count == 1:
                    inter = bitarray(inter)
                inter &= pos
                neg_inter[n] = inter if inter.any() else None
        return neg_count, neg_inter

    # A negative n of rule r cancels a positive p of r if every pool rule that covers n also covers p, because dropping r then either keeps p covered or uncovers n
    # The credit of r is the number of negatives only r covers plus a greedy matching of its other negatives to the eligible positives they cancel
    # If need is given, we stop as soon as the credit reaches need
    def _credit(self, prog_hash, eligible, neg_count, neg_inter, need=None):
        credit = 0
        used = zeros(self.tester.num_pos)
        for n in self.coverage_neg[prog_hash].search(1):
            if neg_count[n] == 1:
                credit += 1
            else:
                inter = neg_inter[n]
                if inter is None:
                    continue
                i = (inter & eligible & ~used).find(1)
                if i < 0:
                    continue
                used[i] = 1
                credit += 1
            if credit == need:
                break
        return credit

    # Filter 3 is temporarily disabled in filter_combine_programs because it is too slow on large pools
    # Filter 3: remove rule r if tp(r) - credit(r) <= size(r), because dropping r from any hypothesis then never increases the MDL
    # For instance, r has size 4, covers positives p1 to p5 and negative n1, and the only other rule that covers n1 also covers p5, so n1 cancels p5 and 5 - 1 <= 4
    def _droppable_rules(self, xs):
        to_delete = set()
        candidates = []
        needed = zeros(self.tester.num_neg)
        for prog_hash in xs:
            size, tp, fp = self.scores[prog_hash]
            # the credit is at most fp, so a rule with tp - fp > size can never be removed
            if fp == 0 or tp - fp > size:
                continue
            if tp <= size:
                to_delete.add(prog_hash)
                continue
            candidates.append(prog_hash)
            needed |= self.coverage_neg[prog_hash]
        if not candidates:
            return to_delete
        # only the negatives of candidates matter, but we count every pool rule that covers them
        neg_count, neg_inter = self._negative_coverage(xs, needed)
        for prog_hash in candidates:
            size, tp, _ = self.scores[prog_hash]
            need = tp - size
            if self._credit(prog_hash, self.coverage_pos[prog_hash], neg_count, neg_inter, need) >= need:
                to_delete.add(prog_hash)
        return to_delete

    # Filter 2 is temporarily disabled in filter_combine_programs because it is too slow on large pools
    # Filter 2: remove rule r2 if a kept rule r1 has size(r1) + missed + extra <= size(r2) + credit, so swapping r2 for r1 never increases the MDL
    # Here missed counts positives r2 covers and r1 does not, extra counts negatives r1 covers and r2 does not, and credit is the credit of r2 over the missed positives
    # For instance, r1 has size 4 and covers positives p1 to p5 and no negatives, r2 has size 4 and covers positives p1 to p6 and negatives n1 and n2, and no other pool rule covers n1
    # Then missed is 1 (p6), extra is 0, and credit is at least 1 (n1), so 4 + 1 + 0 <= 4 + 1
    # Swapping r2 for r1 in any hypothesis costs at most 4 (r1) + 1 (p6) and saves at least 4 (r2) + 1 (n1), so the MDL never increases and we remove r2
    # A rule with credit 0 needs no check, because decide_whether_to_combine already compared it with every pool rule
    def _dominated_rules(self, xs):
        neg_count, neg_inter = self._negative_coverage(xs)
        by_size = sorted(xs, key=lambda prog_hash: self.scores[prog_hash][0])
        to_delete = set()
        for r2 in xs:
            size2, tp2, fp2 = self.scores[r2]
            if fp2 == 0:
                continue
            pos2, neg2 = self.coverage_pos[r2], self.coverage_neg[r2]
            # the credit over all positives of r2 bounds the credit over any subset of them
            max_credit = self._credit(r2, pos2, neg_count, neg_inter)
            if max_credit == 0:
                continue
            limit = size2
            for r1 in by_size:
                size1, tp1, fp1 = self.scores[r1]
                if size1 - max_credit > limit:
                    break
                # a rule already marked for removal cannot justify removing another one
                if r1 == r2 or r1 in to_delete:
                    continue
                if size1 + max(0, tp2 - tp1) + max(0, fp1 - fp2) - max_credit > limit:
                    continue
                missed_pos = pos2 & ~self.coverage_pos[r1]
                missed = missed_pos.count(1)
                if size1 + missed + max(0, fp1 - fp2) - max_credit > limit:
                    continue
                extra = count_and(self.coverage_neg[r1], ~neg2)
                cost = size1 + missed + extra
                if cost - max_credit > limit:
                    continue
                if cost - self._credit(r2, missed_pos, neg_count, neg_inter) <= limit:
                    to_delete.add(r2)
                    break
        return to_delete

    def add_inconsistent(self, prog):
        self.inconsistent.add(prog)

    def find_combination_norec_cp(self):
        # time left of the run, measured as the generator loop in loop.py measures it
        time_left = self.settings.timeout - (time.time() - self.state._start_time)
        if time_left <= 0:
            return False

        model, rule_vars, ruleid_to_rule, ruleid_to_size, ruleid_to_pos, ruleid_to_neg, total_mdl_expr = self._build_mdl_model()

        mdl_limit = self.state.best_hypothesis_mdl if self.state.best_hypothesis_mdl else float('inf')
        if mdl_limit != float('inf'):
            model.Add(total_mdl_expr < int(mdl_limit))

        model.Minimize(total_mdl_expr)

        if self.state.best_hypothesis:
            best_set = {hash(r) for r in self.state.best_hypothesis}
            for k, var in rule_vars.items():
                rule = ruleid_to_rule[k]
                model.AddHint(var, 1 if hash(rule) in best_set else 0)

        solver = cp_model.CpSolver()
        solver.parameters.num_search_workers = 1
        solver.parameters.linearization_level = 2
        # if the solve runs out of time, the best hypothesis found so far (by ILS or this solve) stands
        solver.parameters.max_time_in_seconds = time_left

        printer = SetCoverProgressPrinter(
            rule_vars=rule_vars,
            num_pos=self.tester.num_pos,
            num_neg=self.tester.num_neg,
            ruleid_to_rule=ruleid_to_rule,
            ruleid_to_size=ruleid_to_size,
            ruleid_to_pos=ruleid_to_pos,
            ruleid_to_neg=ruleid_to_neg,
            settings=self.settings,
            state=self.state,
        )

        # the printer updates the state for every improving solution, so compare
        # the best hypothesis before and after the solve to see whether it improved
        best_before = self.state.best_hypothesis
        solver.Solve(model, printer)
        return self.state.best_hypothesis is not best_before


    def _build_mdl_model(self):
        """Builds the CP-SAT model and returns it along with all supporting data structures."""
        num_pos = self.tester.num_pos
        num_neg = self.tester.num_neg
        N = len(self.saved_progs)

        ruleid_to_rule = {}
        ruleid_to_size = {}
        ruleid_to_pos = {}
        ruleid_to_neg = {}
        rules_covering_pos = [[] for _ in range(num_pos)]
        rules_covering_neg = [[] for _ in range(num_neg)]

        for k, prog_hash in enumerate(self.saved_progs, start=1):
            prog = self.prog_lookup[prog_hash]
            rule = next(iter(prog))
            pos_cov = self.coverage_pos[prog_hash]
            neg_cov = self.coverage_neg[prog_hash]
            ruleid_to_rule[k] = rule
            ruleid_to_size[k] = self.scores[prog_hash][0]
            ruleid_to_pos[k] = pos_cov
            ruleid_to_neg[k] = neg_cov

            for ex in pos_cov.search(1):
                rules_covering_pos[ex].append(k)
            for ex in neg_cov.search(1):
                rules_covering_neg[ex].append(k)

        model = cp_model.CpModel()
        rule_vars = {k: model.NewBoolVar(f'r_{k}') for k in range(1, N + 1)}
        fn_vars = [model.NewBoolVar(f'fn_{i}') for i in range(num_pos)]
        fp_vars = [model.NewBoolVar(f'fp_{j}') for j in range(num_neg)]

        for i in range(num_pos):
            rules = [rule_vars[k] for k in rules_covering_pos[i]]
            model.AddBoolOr(rules + [fn_vars[i]])

        neg_rule_vars = {k: var.Not() for k, var in rule_vars.items()}
        for j in range(num_neg):
            if rules_covering_neg[j]:
                model.AddBoolAnd([neg_rule_vars[k] for k in rules_covering_neg[j]]).OnlyEnforceIf(fp_vars[j].Not())

        total_mdl_expr = (
            cp_model.LinearExpr.WeightedSum(list(rule_vars.values()), list(ruleid_to_size.values()))
            + cp_model.LinearExpr.Sum(fn_vars)
            + cp_model.LinearExpr.Sum(fp_vars)
        )

        return model, rule_vars, ruleid_to_rule, ruleid_to_size, ruleid_to_pos, ruleid_to_neg, total_mdl_expr

    def find_combination(self):
        encoding = []

        rulehash_to_id = {}
        ruleid_to_rule = {}
        ruleid_to_size = {}
        rule_var = {}

        programs_covering_pos_example = {}
        programs_covering_neg_example = {}
        program_var = {}
        vpool = IDPool()

        pos_example_covered_var = {}
        neg_example_covered_var = {}

        pos_index = list(range(self.tester.num_pos))
        neg_index = list(range(self.tester.num_neg))

        for i in pos_index:
            pos_example_covered_var[i] = vpool.id("pos_example_covered({0})".format(i))
            programs_covering_pos_example[i] = []

        for i in neg_index:
            neg_example_covered_var[i] = vpool.id("neg_example_covered({0})".format(i))
            programs_covering_neg_example[i] = []

        for program_count, prog_hash in enumerate(self.saved_progs):

            prog = self.prog_lookup[prog_hash]

            pos_covered = self.coverage_pos[prog_hash]
            neg_covered = self.coverage_neg[prog_hash]

            for ex in pos_covered.search(1):
                # AC: REALLY REALLY HACKY
                # WE NEED TO +1 BECAUSE OF POS_INDEX BELOW
                programs_covering_pos_example[ex].append(program_count)

            for ex in neg_covered.search(1):
                programs_covering_neg_example[ex].append(program_count)

            rule_vars = []
            for rule in prog:
                rule_hash = hash(rule)
                if rule_hash not in rulehash_to_id:
                    k = len(rulehash_to_id) + 1
                    rulehash_to_id[rule_hash] = k
                    ruleid_to_rule[k] = rule
                    ruleid_to_size[k] = calc_rule_size(rule)

                rule_id = rulehash_to_id[rule_hash]
                if rule_id not in rule_var:
                    rule_var[rule_id] = vpool.id("rule({0}))".format(rule_id))
                rule_vars.append(rule_var[rule_id])

            if len(rule_vars) == 1:
                program_var[program_count] = rule_vars[0]
            else:
                program_var[program_count] = vpool.id("program({0})".format(program_count))
                pvar = program_var[program_count]

                encoding.append([pvar] + [-var for var in rule_vars])
                for var in rule_vars:
                    encoding.append([-pvar, var])

        for ex in pos_index:
            encoding.append([-pos_example_covered_var[ex]] + [program_var[p] for p in programs_covering_pos_example[ex]])

        for ex in neg_index:
            for p in programs_covering_neg_example[ex]:
                encoding.append([neg_example_covered_var[ex], -program_var[p]])

        soft_clauses = []
        weights = []

        for rule_id in rule_var:
            if rule_var[rule_id] is not None:
                soft_clauses.append([-rule_var[rule_id]])
                weights.append(ruleid_to_size[rule_id])
        for i in pos_index:
            soft_clauses.append([pos_example_covered_var[i]])
            weights.append(POS_EXAMPLE_WEIGHT)

        for i in neg_index:
            soft_clauses.append([-neg_example_covered_var[i]])
            weights.append(NEG_EXAMPLE_WEIGHT)

        # PRUNE INCONSISTENT
        for prog in self.inconsistent:
            should_add = True
            ids = []
            for rule in prog:
                k = hash(rule)
                if k not in rulehash_to_id:
                    should_add = False
                    break
                ids.append(k)
            if not should_add:
                continue
            ids = [rulehash_to_id[k] for k in ids]
            clause = [-rule_var[k] for k in ids]
            encoding.append(clause)

        best_prog = []
        best_fp = False
        best_fn = False
        best_size = False

        if self.state.best_hypothesis_mdl:
            mdl_ = self.state.best_hypothesis_mdl

        while True:
            _, model = maxsat.exact_maxsat_solve(encoding, soft_clauses, weights)

            if model is None:
                print("WARNING: No solution found, exit combiner.")
                break

            fn = sum(1 for i in pos_index if model[pos_example_covered_var[i]-1] < 0)
            fp = sum(1 for i in neg_index if model[neg_example_covered_var[i]-1] > 0)
            size = sum([ruleid_to_size[rule_id] for rule_id in ruleid_to_size if model[rule_var[rule_id]-1] > 0])

            if self.state.best_hypothesis_score:
                if mdl_ <= POS_EXAMPLE_WEIGHT * fn + NEG_EXAMPLE_WEIGHT * fp + size:
                    break

            rules = [rule_id for rule_id in ruleid_to_rule if model[rule_var[rule_id]-1] > 0]
            model_prog = [ruleid_to_rule[k] for k in rules]

            if not prog_is_recursive(model_prog) and not prog_has_invention(model_prog):
                best_prog = rules
                best_fp = fp
                best_fn = fn
                best_size = size
                break

            else:
                if not self.settings.lex:
                    print("ERROR: Combining rec or pi programs not supported with MDL objective. Exiting.")
                    assert(False)

                if not self.tester.test_prog_inconsistent(model_prog):
                    best_prog = rules
                    best_fp = fp
                    best_fn = fn
                    best_size = size
                    break

                smaller = self.tester.reduce_inconsistent(model_prog)
                ids = [rulehash_to_id[hash(rule)] for rule in smaller]
                clause = [-rule_var[k] for k in ids]
                encoding.append(clause)

        best_prog = [ruleid_to_rule[k] for k in best_prog]
        return best_prog, best_fn + best_fp + best_size

    def ils_upper_bound(self):
        """Find a low-MDL subset of saved rules using multi-start local search.

        Combines:
          1. Greedy Fill (vectorized NumPy bitwise_count with lazy FP counting)
          2. Local Descent: 1-Drop, 1-for-1 Swap, and Greedy Fill to a local minimum
          3. Warm-start from the previous best hypothesis + FP-weighted initial seeds
             (suppresses over-general decoy rules)
        """
        num_pos = self.tester.num_pos
        num_neg = self.tester.num_neg
        pos_coverage = self.coverage_pos
        neg_coverage = self.coverage_neg
        scores = self.scores

        # Adding a rule changes MDL by: size + new_fp - new_tp >= size - tp.
        # Any rule with size - tp >= 0 can never improve MDL, so filter it out.
        # Sorting ascending by this lower bound lets swap scans slice a prefix via searchsorted.
        items = []
        for rule_hash in self.saved_progs:
            rule_size, rule_tp, _ = scores[rule_hash]
            lower_bound = rule_size - rule_tp
            if lower_bound < 0:
                items.append((lower_bound, rule_size, rule_hash))

        if not items:
            return False
        items.sort(key=itemgetter(0))

        M = len(items)
        pos_bytes = (num_pos + 7) // 8
        neg_bytes = (num_neg + 7) // 8
        w_pos = (pos_bytes + ((-pos_bytes) % 8)) // 8
        w_neg = (neg_bytes + ((-neg_bytes) % 8)) // 8

        lb_arr = np.empty(M, dtype=np.int32)
        sz_arr = np.empty(M, dtype=np.int32)
        hashes = [None] * M
        h_to_idx = {}

        # Pack bitarrays into contiguous (M, W) uint64 matrices (zero-padded tail bits)
        pos_stride = w_pos * 8
        neg_stride = w_neg * 8
        pos_buf = bytearray(M * pos_stride)
        neg_buf = bytearray(M * neg_stride) if w_neg else None

        for i, (lb, sz, rule_hash) in enumerate(items):
            lb_arr[i] = lb
            sz_arr[i] = sz
            hashes[i] = rule_hash
            h_to_idx[rule_hash] = i
            pb = pos_coverage[rule_hash].tobytes()
            pos_buf[i * pos_stride : i * pos_stride + len(pb)] = pb
            if w_neg:
                nb = neg_coverage[rule_hash].tobytes()
                neg_buf[i * neg_stride : i * neg_stride + len(nb)] = nb

        pos_mat = np.frombuffer(pos_buf, dtype=np.uint64).reshape(M, w_pos)
        neg_mat = np.frombuffer(neg_buf, dtype=np.uint64).reshape(M, w_neg) if w_neg else None
        min_global_lb = int(lb_arr[0])

        def compute_coverage_counts(selected_idxs):
            """Return uint64 masks of examples covered by >=1 rule and by >=2 rules."""
            p1 = np.zeros(w_pos, dtype=np.uint64)
            p2 = np.zeros(w_pos, dtype=np.uint64)
            n1 = np.zeros(w_neg, dtype=np.uint64) if w_neg else None
            n2 = np.zeros(w_neg, dtype=np.uint64) if w_neg else None
            for idx in selected_idxs:
                p = pos_mat[idx]
                p2 |= p1 & p
                p1 |= p
                if w_neg:
                    n = neg_mat[idx]
                    n2 |= n1 & n
                    n1 |= n
            return p1, p2, n1, n2

        def evaluate_mdl(selected_idxs):
            """Compute exact (mdl, total_size, tp, fn, fp) for a set of rule indices."""
            p1 = np.zeros(w_pos, dtype=np.uint64)
            n1 = np.zeros(w_neg, dtype=np.uint64) if w_neg else None
            total_size = 0
            for idx in selected_idxs:
                total_size += int(sz_arr[idx])
                p1 |= pos_mat[idx]
                if w_neg:
                    n1 |= neg_mat[idx]
            tp = int(np.bitwise_count(p1).sum())
            fp = int(np.bitwise_count(n1).sum()) if w_neg else 0
            fn = num_pos - tp
            return int(total_size + fp + fn), total_size, tp, fn, fp

        def greedy_fill(initial_idxs, fp_weight=1):
            """Greedily add rules while (size + fp_weight * new_fp - new_tp) < 0."""
            selected = set(initial_idxs)
            sel_mask = np.zeros(M, dtype=bool)
            if selected:
                sel_mask[list(selected)] = True
            p1, _, n1, _ = compute_coverage_counts(selected)

            while True:
                up = ~p1
                new_tp = np.bitwise_count(pos_mat & up).sum(axis=1, dtype=np.int32)
                opt_delta = sz_arr - new_tp
                opt_delta[sel_mask] = 0
                cand = np.flatnonzero(opt_delta < 0)
                if cand.size == 0:
                    break

                if w_neg:
                    new_fp = np.bitwise_count(neg_mat[cand] & ~n1).sum(axis=1, dtype=np.int32)
                    deltas = opt_delta[cand] + fp_weight * new_fp
                else:
                    deltas = opt_delta[cand]

                bi = int(np.argmin(deltas))
                if deltas[bi] >= 0:
                    break
                best_idx = int(cand[bi])
                selected.add(best_idx)
                sel_mask[best_idx] = True
                p1 |= pos_mat[best_idx]
                if w_neg:
                    n1 |= neg_mat[best_idx]

            return selected

        def local_descent(initial_idxs):
            """Descend to a local minimum via 1-Drop, 1-for-1 Swap, and Greedy Fill."""
            selected = set(initial_idxs)
            sel_mask = np.zeros(M, dtype=bool)
            if selected:
                sel_mask[list(selected)] = True

            while True:
                p1, p2, n1, n2 = compute_coverage_counts(selected)
                np2 = ~p2
                nn2 = ~n2 if w_neg else None

                # 1. 1-Drop: dropping a rule saves its size and unique FPs, but loses unique TPs.
                # Accept 0-cost drops (<= 0) to shrink |selected| and open room for swaps.
                best_drop_idx = None
                best_drop_delta = 1
                for idx in selected:
                    unique_tp = int(np.bitwise_count(pos_mat[idx] & np2).sum())
                    unique_fp = int(np.bitwise_count(neg_mat[idx] & nn2).sum()) if w_neg else 0
                    drop_delta = -int(sz_arr[idx]) - unique_fp + unique_tp
                    if drop_delta < best_drop_delta:
                        best_drop_idx = idx
                        best_drop_delta = drop_delta

                if best_drop_delta <= 0:
                    selected.remove(best_drop_idx)
                    sel_mask[best_drop_idx] = False
                    continue

                # 2. 1-for-1 Swap: apply the best replacement for the first improving out_idx.
                np1 = ~p1
                nn1 = ~n1 if w_neg else None
                swapped = False

                for out_idx in list(selected):
                    up_out = pos_mat[out_idx] & np2
                    un_out = neg_mat[out_idx] & nn2 if w_neg else None
                    utp_out = int(np.bitwise_count(up_out).sum())
                    ufp_out = int(np.bitwise_count(un_out).sum()) if w_neg else 0
                    drop_delta = -int(sz_arr[out_idx]) - ufp_out + utp_out

                    if drop_delta + min_global_lb >= 0:
                        continue

                    hi = int(np.searchsorted(lb_arr, -drop_delta, side='left'))
                    if hi == 0:
                        continue

                    up_after = np1 | up_out
                    new_tp = np.bitwise_count(pos_mat[:hi] & up_after).sum(axis=1, dtype=np.int32)
                    opt_swap = drop_delta + sz_arr[:hi] - new_tp
                    opt_swap[sel_mask[:hi]] = 0
                    cand = np.flatnonzero(opt_swap < 0)
                    if cand.size == 0:
                        continue

                    if w_neg:
                        un_after = nn1 | un_out
                        new_fp = np.bitwise_count(neg_mat[cand] & un_after).sum(axis=1, dtype=np.int32)
                        swap_deltas = opt_swap[cand] + new_fp
                    else:
                        swap_deltas = opt_swap[cand]

                    bi = int(np.argmin(swap_deltas))
                    if swap_deltas[bi] < 0:
                        in_idx = int(cand[bi])
                        selected.remove(out_idx)
                        sel_mask[out_idx] = False
                        selected.add(in_idx)
                        sel_mask[in_idx] = True
                        swapped = True
                        break

                if swapped:
                    continue

                # 3. Greedy Fill: check if any new rule became beneficial after drops/swaps
                filled = greedy_fill(selected)
                if len(filled) > len(selected):
                    selected = filled
                    sel_mask[:] = False
                    sel_mask[list(selected)] = True
                    continue

                return selected

        best_idxs = set()
        best_eval = (num_pos + 1, 0, 0, num_pos, 0)  # (mdl, total_size, tp, fn, fp)

        def record_if_better(candidate_idxs):
            """Update global best on strictly lower true MDL (tie-break on fewer rules)."""
            nonlocal best_idxs, best_eval
            candidate_eval = evaluate_mdl(candidate_idxs)
            if candidate_eval[0] < best_eval[0] or (
                candidate_eval[0] == best_eval[0] and len(candidate_idxs) < len(best_idxs)
            ):
                best_idxs = candidate_idxs
                best_eval = candidate_eval
                return True
            return False

        # Seed 1: standard forward greedy + local descent
        record_if_better(local_descent(greedy_fill(())))

        # Seed 2: warm-start from previous best hypothesis if its rules remain in the pool
        if self.state.best_hypothesis:
            prev_rule_hashes = {hash(r) for r in self.state.best_hypothesis}
            prev_best_idxs = [
                h_to_idx[rule_hash] for rule_hash in self.saved_progs
                if rule_hash in h_to_idx
                and hash(next(iter(self.prog_lookup[rule_hash]))) in prev_rule_hashes
            ]
            if prev_best_idxs:
                record_if_better(local_descent(prev_best_idxs))

        # Seed 3: FP-weighted greedy seeds suppress stacked over-general decoys during fill,
        # while local_descent and record_if_better always optimize true unweighted MDL
        for fp_weight in (2, 3, 4):
            record_if_better(local_descent(greedy_fill((), fp_weight=fp_weight)))

        prog_mdl, total_size, tp, fn, fp = best_eval
        mdl_limit = self.state.best_hypothesis_mdl if self.state.best_hypothesis_mdl else float('inf')

        if prog_mdl >= mdl_limit:
            return False

        prog = []
        for idx in best_idxs:
            for rule in self.prog_lookup[hashes[idx]]:
                prog.append(rule)

        tn = num_neg - fp
        update_best_hypothesis(
            self.settings,
            self.state,
            prog,
            total_size,
            (tp, fn, tn, fp),
        )
        logger.info(f'New bound from ILS search: {prog_mdl}')

        return True

    def update_best_prog(self, last_combine_stage=False):
        if not self.saved_progs and not self.to_combine:
            return False

        # filter here rather than in combine() so the last combine stage, which
        # loop.py calls directly, also filters its batch
        self.filter_combine_programs(self.to_combine, last_combine_stage)
        self.saved_progs.update(self.to_combine)
        self.to_combine.clear()
        if not self.saved_progs:
            return False

        if not self.settings.recursion_enabled:
            new_hyp_found = self.ils_upper_bound()
            if not last_combine_stage:
                return new_hyp_found
            # ILS may have lowered the best MDL, so filter again before the exact solve
            if new_hyp_found:
                self.filter_combine_programs(set(), last_combine_stage)
            logger.info(f'Calling CP solver for final noisy combine stage with {len(self.saved_progs)} rules')
            # the CP solver updates the best hypothesis itself (via SetCoverProgressPrinter)
            if self.saved_progs and self.find_combination_norec_cp():
                new_hyp_found = True
            return new_hyp_found

        new_solution, cost = self.find_combination()

        if len(new_solution) == 0:
            return False

        if cost > self.state.best_hypothesis_mdl:
            assert(False)

        new_solution = reduce_prog(new_solution)
        pos_covered, neg_covered = self.tester.test_prog_all(new_solution)
        tp = pos_covered.count(1)
        fp = neg_covered.count(1)
        tn = self.tester.num_neg - fp
        fn = self.tester.num_pos - tp
        size = calc_prog_size(new_solution)

        update_best_hypothesis(self.settings, self.state, new_solution, size, (tp, fn, tn, fp))
        return True
