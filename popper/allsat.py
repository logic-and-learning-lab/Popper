# Code and idea from the paper: # Andrew Cropper, David M. Cerna: # Efficient rule induction by ignoring pointless rules. AAAI 2026.
# allsay.py takes a rule and tries to identify literals implied by the other literals in the rule, e.g. in r = f(A):- int(A), even(A)  then even(A) implies int(A), so int(A) is redundant

from popper.util import connected, has_valid_directions, canonicalise_prog_hash

class BodyLiteralSeen:
    """
    A memory-optimised cache for tracking which literals have been checked
    against specific rule bodies. Uses a bitmask approach to compress
    the (body, literal) space. Bodies retain their original variable numbers
    so the literal's relationship to the body is preserved.
    """
    __slots__ = (
        'body_to_mask',
        'literal_to_id'
    )

    def __init__(self):
        self.body_to_mask = {}
        self.literal_to_id = {}

    def seen_or_add(self, body, literal) -> bool:
        """
        Checks if the (body, literal) pair has been seen.
        If not, it records the pair and returns False.
        If it has, it returns True.
        """
        # 1. Get or assign an integer ID to the literal
        lit_id = self.literal_to_id.get(literal)
        if lit_id is None:
            lit_id = len(self.literal_to_id)
            self.literal_to_id[literal] = lit_id

        # 2. Calculate the bit mask for this literal
        bit = 1 << lit_id

        # 3. Retrieve the current bitmask for the body (default 0)
        mask = self.body_to_mask.get(body, 0)

        # 4. Check if the literal's bit is already set in the body's mask
        if mask & bit:
            return True

        # 5. Not seen: update the mask by setting the literal's bit
        self.body_to_mask[body] = mask | bit
        return False


class AllSatCoreFinder:
    def __init__(self, settings, tester):
        self.settings = settings
        self.tester = tester
        # self.seen_prog_hash = set()
        self.seen_progs = BodyLiteralSeen()

    def check_redundant_literal(self, prog):
        if len(prog) > 1:
            return [], False

        (rule,) = prog
        head, body = rule

        if len(body) == 1:
            return [], False

        out = []
        max_vars = self.settings.max_vars
        pos_cache_get = self.tester.compact_pos_covered.get
        full_idx = pos_cache_get(canonicalise_prog_hash(prog, max_vars), -1)

        # loop through each body literal
        for redundant_literal in body:
            new_body = body - {redundant_literal}
            # If dropping this literal changed positive coverage, it cannot be implied by the rest of the body
            if full_idx >= 0:
                sub_idx = pos_cache_get(canonicalise_prog_hash(frozenset([(head, new_body)]), max_vars), -1)
                if sub_idx >= 0 and sub_idx != full_idx:
                    continue
            allsat_cache, not_all_sat_cache = set(), set()
            out.extend(self.check_redundant_literal_aux(new_body, redundant_literal, allsat_cache, not_all_sat_cache, pruned_smaller=False))

        pruned_smaller = False
        new_out = []
        seen_bodies = set()
        for rule_body, smaller in out:
            pruned_smaller = pruned_smaller or smaller
            if rule_body not in seen_bodies:
                seen_bodies.add(rule_body)
                new_out.append(rule_body)
        return new_out, pruned_smaller

    def check_redundant_literal_aux(self, body, literal, allsat_cache, not_all_sat_cache, pruned_smaller):
        out = []

        if not body:
            return out

        body_vars = {x for atom in body for x in atom.arguments}
        if not set(literal.arguments).issubset(body_vars):
            return out

        if self.seen_progs.seen_or_add(body, literal):
            return out

        if not connected(body | {literal}):
            for atom in body:
                new_body = body - {atom}
                out.extend(self.check_redundant_literal_aux(new_body, literal, allsat_cache, not_all_sat_cache, True))
            return out

        if any(body.issubset(seen_body) for seen_body in not_all_sat_cache):
            return out

        if any(seen_body.issubset(body) for seen_body in allsat_cache):
            return out

        if not has_valid_directions((None, body), self.settings):
            # Removing a literal can remove an unbound input requirement.
            for atom in body:
                new_body = body - {atom}
                out.extend(self.check_redundant_literal_aux(new_body, literal, allsat_cache, not_all_sat_cache, True))
            return out

        if not self.tester.is_literal_redundant(body, literal):
            not_all_sat_cache.add(body)
            return out

        allsat_cache.add(body)

        for atom in body:
            new_body = body - {atom}
            out.extend(self.check_redundant_literal_aux(new_body, literal, allsat_cache, not_all_sat_cache, True))

        if out:
            return out

        to_prune = body | {literal}
        return [(to_prune, pruned_smaller)]

    def check_neg_reducible(self, prog):
        for rule in prog:
            head, body = rule

            head_vars = set(head.arguments)

            for literal in body:
                _, literal_args = literal
                literal_args = set(literal_args)

                if len(body) == 1:
                    # AC: SPECIAL CASE FOR A SINGLE BODY LITERAL IMPLIED BY THE HEAD
                    if self.settings.non_datalog_flag and literal_args.issubset(head_vars) and self.tester.diff_subs_single(literal):
                        bad_rule = (head, frozenset([literal]))
                        bad_prog = frozenset([bad_rule])
                        return bad_prog
                    continue

                body_ = body - {literal}
                body_vars = {x for p, args in body_ for x in args}

                if not literal_args.issubset(body_vars | head_vars):
                    continue

                if not self.settings.non_datalog_flag and not set(head_vars).issubset(body_vars):
                    continue

                new_rule = (head, body_)

                if not has_valid_directions(new_rule, self.settings):
                    continue

                if self.tester.is_neg_reducible(body_, literal):
                    return frozenset([rule])
        return None
