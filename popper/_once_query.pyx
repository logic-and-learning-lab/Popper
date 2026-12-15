# cython: language_level=3, boundscheck=False, wraparound=False

# Once query builder, see once_query below and _not_literal_query in tester.py
# variables are bits of a 64-bit mask, so every variable must be below 64

ctypedef unsigned long long Mask

cdef enum:
    MAX_GOALS = 64


# Independent groups. The goals at goal_ids[0..count) split into groups linked by
# variables outside bound, written to group_of[k] as the group number of goal_ids[k]
# groups are numbered by their first goal; returns the number of groups
cdef int independent_groups(const int* goal_ids, int count, const Mask* masks, Mask bound, int* group_of) noexcept:
    cdef int k, j, num_groups = 0
    cdef Mask group_vars
    cdef bint changed
    for k in range(count):
        group_of[k] = -1
    for k in range(count):
        if group_of[k] != -1:
            continue
        group_of[k] = num_groups
        group_vars = masks[goal_ids[k]] & ~bound
        changed = True
        while changed:
            changed = False
            for j in range(k + 1, count):
                if group_of[j] == -1 and (masks[goal_ids[j]] & group_vars):
                    group_of[j] = num_groups
                    group_vars |= masks[goal_ids[j]] & ~bound
                    changed = True
        num_groups += 1
    return num_groups


# Once conjunction of goal_ids[0..count) given the variables in bound, see once_conjunction in tester.py
# first_is_linked: the goals are known to form one group, so the first goal needs no split check
cdef str once_conjunction(const int* goal_ids, int count, const Mask* masks, list texts, Mask bound, bint first_is_linked):
    cdef list parts = []
    cdef int position, k, group, num_groups, group_count
    cdef int group_of[MAX_GOALS]
    cdef int group_ids[MAX_GOALS]
    cdef Mask group_unbound
    cdef str text
    for position in range(count):
        if not (position == 0 and first_is_linked):
            num_groups = independent_groups(goal_ids + position, count - position, masks, bound, group_of)
            if num_groups > 1:
                for group in range(num_groups):
                    group_count = 0
                    group_unbound = 0
                    for k in range(count - position):
                        if group_of[k] == group:
                            group_ids[group_count] = goal_ids[position + k]
                            group_unbound |= masks[goal_ids[position + k]] & ~bound
                            group_count += 1
                    text = once_conjunction(group_ids, group_count, masks, texts, bound, True)
                    if group < num_groups - 1 and group_unbound:
                        text = f'({text} -> true)'
                    parts.append(text)
                return ','.join(parts)
        parts.append(texts[goal_ids[position]])
        bound |= masks[goal_ids[position]]
    return ','.join(parts)


# Once query. The query "B, \+ l" with \+ l at the earliest point where every variable of l
# is bound and independent groups wrapped in (G -> true)
# literal_texts and literal_masks describe the ordered body B; negated_text is '\+ l'
def once_query(tuple literal_texts, tuple literal_masks, str negated_text, Mask negated_mask):
    cdef int num_literals = len(literal_texts)
    cdef int count = num_literals + 1
    cdef int position, insert_pos = num_literals
    cdef Mask bound_so_far = 0
    cdef Mask masks[MAX_GOALS]
    cdef int goal_ids[MAX_GOALS]
    if count > MAX_GOALS:
        raise ValueError(f'once_query supports at most {MAX_GOALS - 1} literals')

    for position in range(num_literals):
        if negated_mask & ~bound_so_far == 0:
            insert_pos = position
            break
        bound_so_far |= <Mask>literal_masks[position]

    cdef list texts = list(literal_texts)
    texts.insert(insert_pos, negated_text)
    for position in range(count):
        goal_ids[position] = position
        if position < insert_pos:
            masks[position] = <Mask>literal_masks[position]
        elif position == insert_pos:
            masks[position] = negated_mask
        else:
            masks[position] = <Mask>literal_masks[position - 1]

    return once_conjunction(goal_ids, count, masks, texts, 0, False)
