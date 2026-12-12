# Code and idea from the paper: # Andrew Cropper, David M. Cerna: # Efficient rule induction by ignoring pointless rules. AAAI 2026.
# allsay.py takes a rule and tries to identify literals implied by the other literals in the rule, e.g. in r = f(A):- int(A), even(A)  then even(A) implies int(A), so int(A) is redundant

from popper.util import connected, has_valid_directions, canonicalise_body_lit_hash
from cykhash import Int64Set


class AllSatCoreFinder:
    def __init__(self, settings, tester):
        self.settings = settings
        self.tester = tester
        self.seen_progs = Int64Set()

    def check_redundant_literal(self, prog, pos_covered, tp):
        if len(prog) > 1:
            return [], False

        (rule,) = prog
        head, body = rule

        if len(body) == 1:
            return [], False

        out = []
        may_share_pos = self.tester.cache.may_share_pos

        # loop through each body literal
        for redundant_literal in body:
            new_body = body - {redundant_literal}
            # If dropping this literal changed positive coverage, it cannot be implied by the rest of the body
            if not may_share_pos(frozenset([(head, new_body)]), pos_covered, tp):
                continue
            allsat_cache, not_all_sat_cache, visited = set(), set(), {}
            cores, _ = self.check_redundant_literal_aux(
                new_body, redundant_literal, allsat_cache, not_all_sat_cache, visited, pruned_smaller=False
            )
            out.extend(cores)

        pruned_smaller = False
        new_out = []
        seen_bodies = set()
        for rule_body, smaller in out:
            pruned_smaller = pruned_smaller or smaller
            if rule_body not in seen_bodies:
                seen_bodies.add(rule_body)
                new_out.append(rule_body)
        return new_out, pruned_smaller

    def check_redundant_literal_aux(self, body, literal, allsat_cache, not_all_sat_cache, visited, pruned_smaller):
        if not body:
            return [], False

        body_vars = {x for atom in body for x in atom.arguments}
        if not set(literal.arguments).issubset(body_vars):
            return [], False

        prev_visit = visited.get(body)
        if prev_visit is not None:
            return [], prev_visit

        canon_key = canonicalise_body_lit_hash(body, literal, self.settings.max_vars)
        if canon_key in self.seen_progs:
            visited[body] = False
            return [], False

        if not connected(body | {literal}):
            out = []
            any_skipped = False
            for atom in body:
                c_out, c_skip = self.check_redundant_literal_aux(
                    body - {atom}, literal, allsat_cache, not_all_sat_cache, visited, True
                )
                out.extend(c_out)
                any_skipped = any_skipped or c_skip
            flag = bool(out) or any_skipped
            visited[body] = flag
            if not flag:
                self.seen_progs.add(canon_key)
            return out, flag

        if any(body.issubset(seen_body) for seen_body in not_all_sat_cache):
            visited[body] = False
            self.seen_progs.add(canon_key)
            return [], False

        if any(seen_body.issubset(body) for seen_body in allsat_cache):
            visited[body] = True
            return [], True

        if not has_valid_directions((None, body), self.settings):
            # Removing a literal can remove an unbound input requirement.
            out = []
            any_skipped = False
            for atom in body:
                c_out, c_skip = self.check_redundant_literal_aux(
                    body - {atom}, literal, allsat_cache, not_all_sat_cache, visited, True
                )
                out.extend(c_out)
                any_skipped = any_skipped or c_skip
            flag = bool(out) or any_skipped
            visited[body] = flag
            if not flag:
                self.seen_progs.add(canon_key)
            return out, flag

        if not self.tester.is_literal_redundant(body, literal):
            not_all_sat_cache.add(body)
            visited[body] = False
            self.seen_progs.add(canon_key)
            return [], False

        allsat_cache.add(body)

        out = []
        for atom in body:
            c_out, _ = self.check_redundant_literal_aux(
                body - {atom}, literal, allsat_cache, not_all_sat_cache, visited, True
            )
            out.extend(c_out)

        visited[body] = True
        if out:
            return out, True

        to_prune = body | {literal}
        return [(to_prune, pruned_smaller)], True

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
