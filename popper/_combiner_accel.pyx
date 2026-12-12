# cython: language_level=3, boundscheck=False, wraparound=False, cdivision=True
from libc.stdint cimport uint64_t, int32_t, uint8_t
from libc.stdlib cimport malloc, calloc, realloc, free
from libc.string cimport memcpy, memset
from cpython.buffer cimport PyObject_GetBuffer, PyBuffer_Release, PyBUF_SIMPLE, Py_buffer
from cpython.list cimport PyList_GET_ITEM
from cpython.long cimport PyLong_AsLong
from cpython.set cimport PySet_New, PySet_Add, PySet_Discard, PySet_Contains, PySet_GET_SIZE
from cpython.tuple cimport PyTuple_GET_ITEM

cdef extern from *:
    int __builtin_popcountll(unsigned long long) nogil


cdef void _transpose_u64_tiled(
    const uint64_t* src, uint64_t* dst, Py_ssize_t M, Py_ssize_t W
) noexcept nogil:
    cdef Py_ssize_t i0 = 0, w0, i, w, i_end, w_end
    while i0 < M:
        i_end = i0 + 32 if i0 + 32 < M else M
        w0 = 0
        while w0 < W:
            w_end = w0 + 32 if w0 + 32 < W else W
            for i in range(i0, i_end):
                for w in range(w0, w_end):
                    dst[w * M + i] = src[i * W + w]
            w0 += 32
        i0 += 32


cdef inline void _sub_masked_counts(
    int32_t* target, const uint64_t* mat_T, const uint64_t* mask, Py_ssize_t M, Py_ssize_t W
) noexcept nogil:
    cdef Py_ssize_t w, i
    cdef uint64_t mw
    cdef const uint64_t* col
    for w in range(W):
        mw = mask[w]
        if mw != 0:
            col = mat_T + w * M
            for i in range(M):
                target[i] -= __builtin_popcountll(col[i] & mw)


cdef inline void _add_masked_counts(
    int32_t* target, const uint64_t* mat_T, const uint64_t* mask, Py_ssize_t M, Py_ssize_t W
) noexcept nogil:
    cdef Py_ssize_t w, i
    cdef uint64_t mw
    cdef const uint64_t* col
    for w in range(W):
        mw = mask[w]
        if mw != 0:
            col = mat_T + w * M
            for i in range(M):
                target[i] += __builtin_popcountll(col[i] & mw)


cdef uint8_t _tail_byte_mask(int n_bits, bint is_big_endian) noexcept nogil:
    cdef int rem = n_bits & 7
    if rem == 0:
        return 0xFF
    if is_big_endian:
        return <uint8_t>((0xFF << (8 - rem)) & 0xFF)
    return <uint8_t>((1 << rem) - 1)


def ils_upper_bound_cython(object combiner):
    """Find a low-MDL subset of saved rules using multi-start local search.

    Exact bit-for-bit native implementation of CombinerMDL.ils_upper_bound:
      1. Single-pass pool filtering + O(M) stable counting sort on (size - tp)
      2. Greedy Fill + Local Descent (1-Drop, 1-for-1 Swap, Greedy Fill)
      3. Warm-start from best_hypothesis + FP-weighted seeds (fp_weight = 1, 2, 3, 4)

    Returns (prog, total_size, (tp, fn, tn, fp), prog_mdl) if strictly better than
    combiner.state.best_hypothesis_mdl, else None.
    """
    cdef object tester = combiner.tester
    cdef object state = combiner.state
    cdef object saved_progs = combiner.saved_progs
    cdef dict scores = <dict>combiner.scores
    cdef dict coverage_pos = <dict>combiner.coverage_pos
    cdef dict coverage_neg = <dict>combiner.coverage_neg
    cdef dict prog_lookup = <dict>combiner.prog_lookup

    cdef int num_pos = tester.num_pos
    cdef int num_neg = tester.num_neg
    cdef object best_hyp = state.best_hypothesis
    cdef object best_mdl_obj = state.best_hypothesis_mdl
    cdef bint has_mdl_limit = bool(best_mdl_obj)
    cdef int mdl_limit = <int>best_mdl_obj if has_mdl_limit else 0

    cdef Py_ssize_t N_max = len(saved_progs)
    if N_max <= 0:
        return None

    cdef object settings = getattr(combiner, "settings", None)
    cdef bint single_rule_pool = (getattr(settings, "max_rules", None) == 1)
    cdef set prev_prog_hashes = None
    cdef set prev_rule_hashes = None
    cdef bint check_prev = False
    if best_hyp:
        if single_rule_pool:
            prev_prog_hashes = {hash(frozenset((r,))) for r in best_hyp}
        else:
            prev_rule_hashes = {hash(r) for r in best_hyp}
        check_prev = True

    cdef int32_t* raw_lb = NULL
    cdef int32_t* raw_sz = NULL
    cdef int32_t* raw_tp = NULL
    cdef int32_t* raw_fp = NULL
    cdef Py_ssize_t* prev_raw = NULL
    cdef Py_ssize_t* offsets = NULL
    cdef Py_ssize_t* sorted_to_raw = NULL
    cdef Py_ssize_t* raw_to_sorted = NULL

    cdef int32_t* lb_arr = NULL
    cdef int32_t* sz_arr = NULL
    cdef int32_t* tp_arr = NULL
    cdef int32_t* fp_arr = NULL
    cdef uint64_t* pos_mat = NULL
    cdef uint64_t* pos_T = NULL
    cdef uint64_t* neg_mat = NULL
    cdef uint64_t* neg_T = NULL
    cdef uint8_t* sel_mask = NULL
    cdef int32_t* cur_tp = NULL
    cdef int32_t* cur_fp = NULL
    cdef int32_t* base_delta = NULL
    cdef uint64_t* p1 = NULL
    cdef uint64_t* p2 = NULL
    cdef uint64_t* n1 = NULL
    cdef uint64_t* n2 = NULL
    cdef uint64_t* tmp_mask = NULL

    cdef list raw_keys = []
    cdef list prev_list = None
    cdef Py_ssize_t M = 0, n_prev = 0, i, b, acc, cnt, dst, lb_range, cl
    cdef int32_t sz, tp, lb, min_lb = 0, max_lb = -1, min_global_lb
    cdef bint pos_big = True, neg_big = True
    cdef uint8_t pos_tail_mask, neg_tail_mask
    cdef object key, first_key, sc_obj, pba, nba, p_fset, end_attr
    cdef Py_buffer view
    cdef uint8_t* dst_b

    cdef Py_ssize_t pos_bytes = (num_pos + 7) // 8
    cdef Py_ssize_t neg_bytes = (num_neg + 7) // 8
    cdef Py_ssize_t Wp = (pos_bytes + ((8 - (pos_bytes % 8)) % 8)) // 8
    cdef Py_ssize_t Wn = (neg_bytes + ((8 - (neg_bytes % 8)) % 8)) // 8

    try:
        raw_lb = <int32_t*>malloc(N_max * sizeof(int32_t))
        raw_sz = <int32_t*>malloc(N_max * sizeof(int32_t))
        raw_tp = <int32_t*>malloc(N_max * sizeof(int32_t))
        raw_fp = <int32_t*>malloc(N_max * sizeof(int32_t))
        if check_prev:
            prev_raw = <Py_ssize_t*>malloc(N_max * sizeof(Py_ssize_t))
        if raw_lb == NULL or raw_sz == NULL or raw_tp == NULL or raw_fp == NULL or (check_prev and prev_raw == NULL):
            raise MemoryError()

        for key in saved_progs:
            sc_obj = scores[key]
            sz = <int32_t>PyLong_AsLong(<object>PyTuple_GET_ITEM(sc_obj, 0))
            tp = <int32_t>PyLong_AsLong(<object>PyTuple_GET_ITEM(sc_obj, 1))
            lb = sz - tp
            if lb < 0:
                if M == 0:
                    min_lb = lb
                    max_lb = lb
                else:
                    if lb < min_lb:
                        min_lb = lb
                    if lb > max_lb:
                        max_lb = lb
                raw_lb[M] = lb
                raw_sz[M] = sz
                raw_tp[M] = tp
                raw_fp[M] = <int32_t>PyLong_AsLong(<object>PyTuple_GET_ITEM(sc_obj, 2))
                raw_keys.append(key)
                if check_prev:
                    if single_rule_pool:
                        if PySet_Contains(prev_prog_hashes, key) == 1:
                            prev_raw[n_prev] = M
                            n_prev += 1
                    else:
                        p_fset = prog_lookup[key]
                        if len(p_fset) > 0 and PySet_Contains(prev_rule_hashes, hash(next(iter(p_fset)))) == 1:
                            prev_raw[n_prev] = M
                            n_prev += 1
                M += 1

        if M == 0:
            return None

        # Stable O(M) counting sort on raw_lb in [min_lb, max_lb]
        lb_range = (<Py_ssize_t>(max_lb - min_lb)) + 1
        offsets = <Py_ssize_t*>calloc(lb_range, sizeof(Py_ssize_t))
        lb_arr = <int32_t*>malloc(M * sizeof(int32_t))
        sz_arr = <int32_t*>malloc(M * sizeof(int32_t))
        tp_arr = <int32_t*>malloc(M * sizeof(int32_t))
        fp_arr = <int32_t*>malloc(M * sizeof(int32_t))
        sorted_to_raw = <Py_ssize_t*>malloc(M * sizeof(Py_ssize_t))
        if n_prev > 0:
            raw_to_sorted = <Py_ssize_t*>malloc(M * sizeof(Py_ssize_t))

        pos_mat = <uint64_t*>calloc(M * (Wp if Wp > 0 else 1), sizeof(uint64_t))
        pos_T = <uint64_t*>malloc(M * (Wp if Wp > 0 else 1) * sizeof(uint64_t))
        if Wn > 0:
            neg_mat = <uint64_t*>calloc(M * Wn, sizeof(uint64_t))
            neg_T = <uint64_t*>malloc(M * Wn * sizeof(uint64_t))

        sel_mask = <uint8_t*>malloc(M * sizeof(uint8_t))
        cur_tp = <int32_t*>malloc(M * sizeof(int32_t))
        if Wn > 0:
            cur_fp = <int32_t*>malloc(M * sizeof(int32_t))
        base_delta = <int32_t*>malloc(M * sizeof(int32_t))
        p1 = <uint64_t*>malloc((Wp + 1) * sizeof(uint64_t))
        p2 = <uint64_t*>malloc((Wp + 1) * sizeof(uint64_t))
        n1 = <uint64_t*>malloc((Wn + 1) * sizeof(uint64_t))
        n2 = <uint64_t*>malloc((Wn + 1) * sizeof(uint64_t))
        tmp_mask = <uint64_t*>malloc((Wp + Wn + 2) * sizeof(uint64_t))

        if (
            offsets == NULL or lb_arr == NULL or sz_arr == NULL or tp_arr == NULL or fp_arr == NULL
            or sorted_to_raw == NULL or (n_prev > 0 and raw_to_sorted == NULL)
            or pos_mat == NULL or pos_T == NULL or (Wn > 0 and (neg_mat == NULL or neg_T == NULL))
            or sel_mask == NULL or cur_tp == NULL or (Wn > 0 and cur_fp == NULL)
            or base_delta == NULL or p1 == NULL or p2 == NULL or n1 == NULL or n2 == NULL or tmp_mask == NULL
        ):
            raise MemoryError()

        with nogil:
            for i in range(M):
                offsets[raw_lb[i] - min_lb] += 1
            acc = 0
            for b in range(lb_range):
                cnt = offsets[b]
                offsets[b] = acc
                acc += cnt
            for i in range(M):
                dst = offsets[raw_lb[i] - min_lb]
                offsets[raw_lb[i] - min_lb] = dst + 1
                lb_arr[dst] = raw_lb[i]
                sz_arr[dst] = raw_sz[i]
                tp_arr[dst] = raw_tp[i]
                fp_arr[dst] = raw_fp[i]
                sorted_to_raw[dst] = i
                if raw_to_sorted != NULL:
                    raw_to_sorted[i] = dst

        free(offsets); offsets = NULL
        free(raw_lb); raw_lb = NULL
        free(raw_sz); raw_sz = NULL
        free(raw_tp); raw_tp = NULL
        free(raw_fp); raw_fp = NULL

        first_key = <object>PyList_GET_ITEM(raw_keys, sorted_to_raw[0])
        if pos_bytes > 0:
            pba = coverage_pos[first_key]
            end_attr = getattr(pba, "endian", "big")
            pos_big = ((end_attr() if callable(end_attr) else end_attr) == "big")
        if Wn > 0 and neg_bytes > 0:
            nba = coverage_neg[first_key]
            end_attr = getattr(nba, "endian", "big")
            neg_big = ((end_attr() if callable(end_attr) else end_attr) == "big")
        pos_tail_mask = _tail_byte_mask(num_pos, pos_big)
        neg_tail_mask = _tail_byte_mask(num_neg, neg_big)

        for i in range(M):
            key = <object>PyList_GET_ITEM(raw_keys, sorted_to_raw[i])
            if pos_bytes > 0:
                pba = coverage_pos[key]
                PyObject_GetBuffer(pba, &view, PyBUF_SIMPLE)
                cl = view.len if view.len <= pos_bytes else pos_bytes
                dst_b = <uint8_t*>(pos_mat + i * Wp)
                memcpy(dst_b, view.buf, cl)
                PyBuffer_Release(&view)
                if cl == pos_bytes:
                    dst_b[pos_bytes - 1] &= pos_tail_mask
            if Wn > 0 and neg_bytes > 0:
                nba = coverage_neg[key]
                PyObject_GetBuffer(nba, &view, PyBUF_SIMPLE)
                cl = view.len if view.len <= neg_bytes else neg_bytes
                dst_b = <uint8_t*>(neg_mat + i * Wn)
                memcpy(dst_b, view.buf, cl)
                PyBuffer_Release(&view)
                if cl == neg_bytes:
                    dst_b[neg_bytes - 1] &= neg_tail_mask

        with nogil:
            _transpose_u64_tiled(pos_mat, pos_T, M, Wp)
            if Wn > 0:
                _transpose_u64_tiled(neg_mat, neg_T, M, Wn)

        if n_prev > 0:
            prev_list = [raw_to_sorted[prev_raw[i]] for i in range(n_prev)]
        free(prev_raw); prev_raw = NULL
        free(raw_to_sorted); raw_to_sorted = NULL

        min_global_lb = lb_arr[0]

        def _greedy_fill_in_place(set selected, int fp_weight):
            cdef Py_ssize_t r, w, best_idx
            cdef int32_t best_delta, opt, d
            cdef int added = 0
            cdef const uint64_t* brow

            while True:
                best_idx = -1
                best_delta = 0
                with nogil:
                    if Wn > 0:
                        for r in range(M):
                            if sel_mask[r] == 0:
                                opt = sz_arr[r] - cur_tp[r]
                                if opt < best_delta:
                                    d = opt + fp_weight * cur_fp[r]
                                    if d < best_delta:
                                        best_delta = d
                                        best_idx = r
                    else:
                        for r in range(M):
                            if sel_mask[r] == 0:
                                opt = sz_arr[r] - cur_tp[r]
                                if opt < best_delta:
                                    best_delta = opt
                                    best_idx = r

                    if best_idx >= 0:
                        sel_mask[best_idx] = 1
                        brow = pos_mat + best_idx * Wp
                        for w in range(Wp):
                            tmp_mask[w] = brow[w] & (~p1[w])
                            p1[w] |= brow[w]
                        _sub_masked_counts(cur_tp, pos_T, tmp_mask, M, Wp)

                        if Wn > 0:
                            brow = neg_mat + best_idx * Wn
                            for w in range(Wn):
                                tmp_mask[w] = brow[w] & (~n1[w])
                                n1[w] |= brow[w]
                            _sub_masked_counts(cur_fp, neg_T, tmp_mask, M, Wn)

                if best_idx < 0:
                    break
                PySet_Add(selected, best_idx)
                added += 1
            return added

        def _local_descent(object initial_iter, bint state_ready):
            cdef set selected = PySet_New(initial_iter)
            cdef Py_ssize_t K, idx_i, w, r, lo, hi, mid, j, k_up, k_un
            cdef int32_t o, best_drop_idx, best_drop_delta, utp, ufp, dd
            cdef int32_t target_lb, bd, ext_tp, ext_fp, rem, sd, best_swap_delta, local_in, best_in, swapped_out
            cdef bint any_can_fill
            cdef const uint64_t* row_p
            cdef const uint64_t* row_n

            cdef Py_ssize_t cap_sel = PySet_GET_SIZE(selected) + 64
            cdef int32_t* sel_arr = <int32_t*>malloc(cap_sel * sizeof(int32_t))
            cdef uint64_t* up_out = <uint64_t*>malloc((Wp + 1) * sizeof(uint64_t))
            cdef uint64_t* un_out = <uint64_t*>malloc((Wn + 1) * sizeof(uint64_t))
            cdef Py_ssize_t* nz_up = <Py_ssize_t*>malloc((Wp + 1) * sizeof(Py_ssize_t))
            cdef uint64_t* mask_up = <uint64_t*>malloc((Wp + 1) * sizeof(uint64_t))
            cdef Py_ssize_t* nz_un = <Py_ssize_t*>malloc((Wn + 1) * sizeof(Py_ssize_t))
            cdef uint64_t* mask_un = <uint64_t*>malloc((Wn + 1) * sizeof(uint64_t))

            try:
                if (
                    sel_arr == NULL or up_out == NULL or un_out == NULL
                    or nz_up == NULL or mask_up == NULL or nz_un == NULL or mask_un == NULL
                ):
                    raise MemoryError()

                if not state_ready:
                    memset(sel_mask, 0, M * sizeof(uint8_t))
                    memset(p1, 0, Wp * sizeof(uint64_t))
                    if Wn > 0:
                        memset(n1, 0, Wn * sizeof(uint64_t))
                    for py_idx in selected:
                        idx_i = <Py_ssize_t>py_idx
                        sel_mask[idx_i] = 1
                        for w in range(Wp):
                            p1[w] |= pos_mat[idx_i * Wp + w]
                        for w in range(Wn):
                            n1[w] |= neg_mat[idx_i * Wn + w]
                    with nogil:
                        memcpy(cur_tp, tp_arr, M * sizeof(int32_t))
                        _sub_masked_counts(cur_tp, pos_T, p1, M, Wp)
                        if Wn > 0:
                            memcpy(cur_fp, fp_arr, M * sizeof(int32_t))
                            _sub_masked_counts(cur_fp, neg_T, n1, M, Wn)

                while True:
                    K = PySet_GET_SIZE(selected)
                    if K > cap_sel:
                        free(sel_arr)
                        cap_sel = K + 64
                        sel_arr = <int32_t*>malloc(cap_sel * sizeof(int32_t))
                        if sel_arr == NULL:
                            raise MemoryError()
                    idx_i = 0
                    for py_idx in selected:
                        sel_arr[idx_i] = <int32_t>py_idx
                        idx_i += 1

                    with nogil:
                        memset(p1, 0, Wp * sizeof(uint64_t))
                        memset(p2, 0, Wp * sizeof(uint64_t))
                        if Wn > 0:
                            memset(n1, 0, Wn * sizeof(uint64_t))
                            memset(n2, 0, Wn * sizeof(uint64_t))
                        for idx_i in range(K):
                            o = sel_arr[idx_i]
                            row_p = pos_mat + (<Py_ssize_t>o) * Wp
                            for w in range(Wp):
                                p2[w] |= p1[w] & row_p[w]
                                p1[w] |= row_p[w]
                            if Wn > 0:
                                row_n = neg_mat + (<Py_ssize_t>o) * Wn
                                for w in range(Wn):
                                    n2[w] |= n1[w] & row_n[w]
                                    n1[w] |= row_n[w]

                        # 1. 1-Drop
                        best_drop_idx = -1
                        best_drop_delta = 1
                        for idx_i in range(K):
                            o = sel_arr[idx_i]
                            row_p = pos_mat + (<Py_ssize_t>o) * Wp
                            utp = 0
                            for w in range(Wp):
                                utp += __builtin_popcountll(row_p[w] & (~p2[w]))
                            ufp = 0
                            if Wn > 0:
                                row_n = neg_mat + (<Py_ssize_t>o) * Wn
                                for w in range(Wn):
                                    ufp += __builtin_popcountll(row_n[w] & (~n2[w]))
                            dd = -sz_arr[o] - ufp + utp
                            if dd < best_drop_delta:
                                best_drop_delta = dd
                                best_drop_idx = o

                        if best_drop_delta <= 0:
                            row_p = pos_mat + (<Py_ssize_t>best_drop_idx) * Wp
                            for w in range(Wp):
                                up_out[w] = row_p[w] & (~p2[w])
                            _add_masked_counts(cur_tp, pos_T, up_out, M, Wp)
                            if Wn > 0:
                                row_n = neg_mat + (<Py_ssize_t>best_drop_idx) * Wn
                                for w in range(Wn):
                                    un_out[w] = row_n[w] & (~n2[w])
                                _add_masked_counts(cur_fp, neg_T, un_out, M, Wn)
                            sel_mask[best_drop_idx] = 0

                    if best_drop_delta <= 0:
                        PySet_Discard(selected, best_drop_idx)
                        continue

                    # 2. 1-for-1 Swap (precompute base_delta once per outer pass)
                    best_in = -1
                    swapped_out = -1
                    with nogil:
                        if Wn > 0:
                            for r in range(M):
                                base_delta[r] = sz_arr[r] - cur_tp[r] + cur_fp[r]
                        else:
                            for r in range(M):
                                base_delta[r] = sz_arr[r] - cur_tp[r]

                        for idx_i in range(K):
                            o = sel_arr[idx_i]
                            row_p = pos_mat + (<Py_ssize_t>o) * Wp
                            utp = 0
                            k_up = 0
                            for w in range(Wp):
                                up_out[w] = row_p[w] & (~p2[w])
                                if up_out[w] != 0:
                                    nz_up[k_up] = w
                                    mask_up[k_up] = up_out[w]
                                    k_up += 1
                                    utp += __builtin_popcountll(up_out[w])
                            ufp = 0
                            k_un = 0
                            if Wn > 0:
                                row_n = neg_mat + (<Py_ssize_t>o) * Wn
                                for w in range(Wn):
                                    un_out[w] = row_n[w] & (~n2[w])
                                    if un_out[w] != 0:
                                        nz_un[k_un] = w
                                        mask_un[k_un] = un_out[w]
                                        k_un += 1
                                        ufp += __builtin_popcountll(un_out[w])

                            dd = -sz_arr[o] - ufp + utp
                            if dd + min_global_lb >= 0:
                                continue

                            target_lb = -dd
                            lo = 0
                            hi = M
                            while lo < hi:
                                mid = (lo + hi) >> 1
                                if lb_arr[mid] < target_lb:
                                    lo = mid + 1
                                else:
                                    hi = mid
                            if hi == 0:
                                continue

                            best_swap_delta = 0
                            local_in = -1
                            for r in range(hi):
                                if sel_mask[r] != 0:
                                    continue
                                bd = base_delta[r]
                                if dd + bd - utp >= best_swap_delta:
                                    continue
                                ext_tp = 0
                                if k_up > 0:
                                    row_p = pos_mat + r * Wp
                                    for j in range(k_up):
                                        ext_tp += __builtin_popcountll(row_p[nz_up[j]] & mask_up[j])
                                rem = dd + bd - ext_tp
                                if rem >= best_swap_delta:
                                    continue
                                ext_fp = 0
                                if k_un > 0:
                                    row_n = neg_mat + r * Wn
                                    for j in range(k_un):
                                        ext_fp += __builtin_popcountll(row_n[nz_un[j]] & mask_un[j])
                                        if rem + ext_fp >= best_swap_delta:
                                            break
                                sd = rem + ext_fp
                                if sd < best_swap_delta:
                                    best_swap_delta = sd
                                    local_in = <int32_t>r

                            if local_in >= 0:
                                best_in = local_in
                                swapped_out = o
                                row_p = pos_mat + (<Py_ssize_t>best_in) * Wp
                                for w in range(Wp):
                                    tmp_mask[w] = up_out[w] & (~row_p[w])
                                _add_masked_counts(cur_tp, pos_T, tmp_mask, M, Wp)
                                for w in range(Wp):
                                    tmp_mask[w] = row_p[w] & (~p1[w])
                                _sub_masked_counts(cur_tp, pos_T, tmp_mask, M, Wp)

                                if Wn > 0:
                                    row_n = neg_mat + (<Py_ssize_t>best_in) * Wn
                                    for w in range(Wn):
                                        tmp_mask[w] = un_out[w] & (~row_n[w])
                                    _add_masked_counts(cur_fp, neg_T, tmp_mask, M, Wn)
                                    for w in range(Wn):
                                        tmp_mask[w] = row_n[w] & (~n1[w])
                                    _sub_masked_counts(cur_fp, neg_T, tmp_mask, M, Wn)

                                sel_mask[swapped_out] = 0
                                sel_mask[best_in] = 1
                                break

                    if best_in >= 0:
                        PySet_Discard(selected, swapped_out)
                        PySet_Add(selected, best_in)
                        continue

                    # 3. Greedy Fill check (reuses precomputed base_delta)
                    any_can_fill = False
                    with nogil:
                        for r in range(M):
                            if sel_mask[r] == 0 and base_delta[r] < 0:
                                any_can_fill = True
                                break
                    if not any_can_fill:
                        return selected
                    selected = PySet_New(selected)
                    if _greedy_fill_in_place(selected, 1) > 0:
                        continue
                    return selected
            finally:
                free(sel_arr)
                free(up_out)
                free(un_out)
                free(nz_up)
                free(mask_up)
                free(nz_un)
                free(mask_un)

        def _run_seed_from_empty(int fp_weight):
            cdef set sel = set()
            memset(sel_mask, 0, M * sizeof(uint8_t))
            memset(p1, 0, Wp * sizeof(uint64_t))
            if Wn > 0:
                memset(n1, 0, Wn * sizeof(uint64_t))
            memcpy(cur_tp, tp_arr, M * sizeof(int32_t))
            if Wn > 0:
                memcpy(cur_fp, fp_arr, M * sizeof(int32_t))
            _greedy_fill_in_place(sel, fp_weight)
            return _local_descent(sel, True)

        def _evaluate_mdl(set sel):
            cdef Py_ssize_t w, idx_i
            cdef int total_size = 0, tp_c = 0, fp_c = 0, fn_c
            memset(p1, 0, Wp * sizeof(uint64_t))
            if Wn > 0:
                memset(n1, 0, Wn * sizeof(uint64_t))
            for py_idx in sel:
                idx_i = <Py_ssize_t>py_idx
                total_size += sz_arr[idx_i]
                for w in range(Wp):
                    p1[w] |= pos_mat[idx_i * Wp + w]
                for w in range(Wn):
                    n1[w] |= neg_mat[idx_i * Wn + w]
            for w in range(Wp):
                tp_c += __builtin_popcountll(p1[w])
            for w in range(Wn):
                fp_c += __builtin_popcountll(n1[w])
            fn_c = num_pos - tp_c
            return (total_size + fp_c + fn_c, total_size, tp_c, fn_c, fp_c)

        best_idxs = set()
        best_eval = (num_pos + 1, 0, 0, num_pos, 0)

        for fpw in (1, 2, 3, 4):
            cand = _run_seed_from_empty(fpw)
            ce = _evaluate_mdl(cand)
            if ce[0] < best_eval[0] or (ce[0] == best_eval[0] and len(cand) < len(best_idxs)):
                best_idxs = cand
                best_eval = ce
            if fpw == 1 and prev_list is not None:
                cand2 = _local_descent(prev_list, False)
                ce2 = _evaluate_mdl(cand2)
                if ce2[0] < best_eval[0] or (ce2[0] == best_eval[0] and len(cand2) < len(best_idxs)):
                    best_idxs = cand2
                    best_eval = ce2

        prog_mdl, total_size, tp_f, fn_f, fp_f = best_eval
        if has_mdl_limit and prog_mdl >= mdl_limit:
            return None

        prog = []
        for py_idx in best_idxs:
            key = <object>PyList_GET_ITEM(raw_keys, sorted_to_raw[<Py_ssize_t>py_idx])
            p_fset = prog_lookup[key]
            for rule in p_fset:
                prog.append(rule)

        return (prog, total_size, (tp_f, fn_f, num_neg - fp_f, fp_f), prog_mdl)

    finally:
        free(raw_lb)
        free(raw_sz)
        free(raw_tp)
        free(raw_fp)
        free(prev_raw)
        free(offsets)
        free(sorted_to_raw)
        free(raw_to_sorted)
        free(lb_arr)
        free(sz_arr)
        free(tp_arr)
        free(fp_arr)
        free(pos_mat)
        free(pos_T)
        free(neg_mat)
        free(neg_T)
        free(sel_mask)
        free(cur_tp)
        free(cur_fp)
        free(base_delta)
        free(p1)
        free(p2)
        free(n1)
        free(n2)
        free(tmp_mask)


cdef inline void _unpack_bitarray_u64(
    object ba, uint64_t* out_words, Py_ssize_t W_eff, Py_ssize_t n_bytes, uint8_t tail_mask
) except *:
    cdef Py_buffer view
    cdef Py_ssize_t cl
    cdef uint8_t* dst_b = <uint8_t*>out_words
    memset(out_words, 0, W_eff * sizeof(uint64_t))
    if n_bytes <= 0:
        return
    PyObject_GetBuffer(ba, &view, PyBUF_SIMPLE)
    cl = view.len if view.len <= n_bytes else n_bytes
    if cl > 0:
        memcpy(dst_b, view.buf, cl)
        if cl == n_bytes:
            dst_b[n_bytes - 1] &= tail_mask
    PyBuffer_Release(&view)


cdef struct _SpecBucket:
    Py_ssize_t n_sorted
    Py_ssize_t cap_sorted
    Py_ssize_t n_buf
    Py_ssize_t n_dead
    int32_t* s_tp
    int32_t* s_wid
    uint64_t* s_cols     # word-major: [W_eff * cap_sorted]
    int32_t b_tp[64]
    int32_t b_wid[64]
    uint64_t* b_cols     # word-major fixed 64-stride append buffer: [W_eff * 64]


cdef void _spec_bucket_init(_SpecBucket* b, Py_ssize_t W_eff) except *:
    b.n_sorted = 0
    b.cap_sorted = 0
    b.n_buf = 0
    b.n_dead = 0
    b.s_tp = NULL
    b.s_wid = NULL
    b.s_cols = NULL
    b.b_cols = <uint64_t*>calloc(64 * W_eff, sizeof(uint64_t))
    if b.b_cols == NULL:
        raise MemoryError()


cdef void _spec_bucket_free(_SpecBucket* b) noexcept nogil:
    free(b.s_tp); b.s_tp = NULL
    free(b.s_wid); b.s_wid = NULL
    free(b.s_cols); b.s_cols = NULL
    free(b.b_cols); b.b_cols = NULL


cdef void _spec_bucket_flush(
    _SpecBucket* b, const uint8_t* alive, Py_ssize_t W, Py_ssize_t W_eff
) except *:
    cdef Py_ssize_t i, j, w, n_b_live = 0, n_s_live, total, cap_s, new_cap
    cdef Py_ssize_t ia, ib, out_i, tmp_ord
    cdef int32_t key_tp
    cdef Py_ssize_t b_ord[64]
    cdef int32_t* new_tp = NULL
    cdef int32_t* new_wid = NULL
    cdef uint64_t* new_cols = NULL

    for i in range(b.n_buf):
        if alive[b.b_wid[i]]:
            b_ord[n_b_live] = i
            n_b_live += 1
    for i in range(1, n_b_live):
        tmp_ord = b_ord[i]
        key_tp = b.b_tp[tmp_ord]
        j = i - 1
        while j >= 0 and b.b_tp[b_ord[j]] < key_tp:
            b_ord[j + 1] = b_ord[j]
            j -= 1
        b_ord[j + 1] = tmp_ord

    if b.n_dead == 0:
        n_s_live = b.n_sorted
    else:
        n_s_live = 0
        for i in range(b.n_sorted):
            if alive[b.s_wid[i]]:
                n_s_live += 1

    total = n_s_live + n_b_live
    if total == 0:
        b.n_sorted = 0
        b.n_buf = 0
        b.n_dead = 0
        return

    if total <= b.cap_sorted:
        cap_s = b.cap_sorted
        with nogil:
            if b.n_dead > 0:
                out_i = 0
                for i in range(b.n_sorted):
                    if alive[b.s_wid[i]]:
                        if out_i != i:
                            b.s_tp[out_i] = b.s_tp[i]
                            b.s_wid[out_i] = b.s_wid[i]
                            for w in range(W):
                                b.s_cols[w * cap_s + out_i] = b.s_cols[w * cap_s + i]
                        out_i += 1

            ia = n_s_live - 1
            ib = n_b_live - 1
            out_i = total - 1
            while ib >= 0:
                j = b_ord[ib]
                if ia >= 0 and b.s_tp[ia] < b.b_tp[j]:
                    b.s_tp[out_i] = b.s_tp[ia]
                    b.s_wid[out_i] = b.s_wid[ia]
                    for w in range(W):
                        b.s_cols[w * cap_s + out_i] = b.s_cols[w * cap_s + ia]
                    ia -= 1
                else:
                    b.s_tp[out_i] = b.b_tp[j]
                    b.s_wid[out_i] = b.b_wid[j]
                    for w in range(W):
                        b.s_cols[w * cap_s + out_i] = b.b_cols[w * 64 + j]
                    ib -= 1
                out_i -= 1

        b.n_sorted = total
        b.n_buf = 0
        b.n_dead = 0
        return

    new_cap = b.cap_sorted * 2 if b.cap_sorted * 2 >= total else (total + 64)
    new_tp = <int32_t*>malloc(new_cap * sizeof(int32_t))
    new_wid = <int32_t*>malloc(new_cap * sizeof(int32_t))
    new_cols = <uint64_t*>malloc(W_eff * new_cap * sizeof(uint64_t))
    if new_tp == NULL or new_wid == NULL or new_cols == NULL:
        free(new_tp); free(new_wid); free(new_cols)
        raise MemoryError()
    if W == 0:
        memset(new_cols, 0, new_cap * sizeof(uint64_t))

    cap_s = b.cap_sorted
    with nogil:
        ia = 0
        ib = 0
        out_i = 0
        while ia < b.n_sorted or ib < n_b_live:
            while ia < b.n_sorted and not alive[b.s_wid[ia]]:
                ia += 1
            if ia < b.n_sorted and (ib >= n_b_live or b.s_tp[ia] >= b.b_tp[b_ord[ib]]):
                new_tp[out_i] = b.s_tp[ia]
                new_wid[out_i] = b.s_wid[ia]
                for w in range(W):
                    new_cols[w * new_cap + out_i] = b.s_cols[w * cap_s + ia]
                ia += 1
                out_i += 1
            elif ib < n_b_live:
                j = b_ord[ib]
                new_tp[out_i] = b.b_tp[j]
                new_wid[out_i] = b.b_wid[j]
                for w in range(W):
                    new_cols[w * new_cap + out_i] = b.b_cols[w * 64 + j]
                ib += 1
                out_i += 1

    free(b.s_tp)
    free(b.s_wid)
    free(b.s_cols)
    b.s_tp = new_tp
    b.s_wid = new_wid
    b.s_cols = new_cols
    b.cap_sorted = new_cap
    b.n_sorted = out_i
    b.n_buf = 0
    b.n_dead = 0


cdef inline int _scan_spec_block(
    int b,
    int tp,
    int best_bound,
    Py_ssize_t n_items,
    Py_ssize_t col_stride,
    const int32_t* tp_arr,
    const int32_t* wid_arr,
    const uint64_t* cols,
    const uint8_t* alive,
    Py_ssize_t w0,
    uint64_t q0,
    Py_ssize_t k_nz,
    const Py_ssize_t* nz_idx,
    const uint64_t* nz_mask,
    bint is_sorted,
    bint check_alive,
) noexcept nogil:
    cdef int max_missed = best_bound - b
    cdef int min_tp = tp - max_missed + 1
    cdef int missed
    cdef Py_ssize_t i, p
    cdef const uint64_t* col0 = cols + w0 * col_stride

    for i in range(n_items):
        if tp_arr[i] < min_tp:
            if is_sorted:
                break
            continue
        missed = __builtin_popcountll(q0 & (~col0[i]))
        if missed >= max_missed:
            continue
        if check_alive and not alive[wid_arr[i]]:
            continue
        for p in range(1, k_nz):
            missed += __builtin_popcountll(nz_mask[p] & (~cols[nz_idx[p] * col_stride + i]))
            if missed >= max_missed:
                break
        if missed < max_missed:
            best_bound = b + missed
            max_missed = missed
            if max_missed == 0:
                break
            min_tp = tp - max_missed + 1
    return best_bound


cdef class SpecPoolScanner:
    """Columnar Cython witness scanner for CombinerMDL.best_pool_spec_bound.

    Groups known clean and noisy rules by base = size(w) + fp(w) <= max_body + 1,
    sorted descending by tp(w). Stores each bucket's positive coverage in columnar
    64-bit words, checks the query's densest non-zero word first, and skips a witness
    as soon as missed positives reach best_bound - base.
    """
    cdef int num_pos
    cdef int max_base
    cdef Py_ssize_t pos_bytes
    cdef Py_ssize_t W
    cdef Py_ssize_t W_eff
    cdef bint endian_known
    cdef bint pos_big
    cdef uint8_t tail_mask
    cdef object state
    cdef long long ss_version

    cdef dict clean_map        # pos_covered -> (int wid, int base)
    cdef dict noisy_map        # prog_hash -> (int wid, int base)
    cdef Py_ssize_t n_wids
    cdef Py_ssize_t cap_wids
    cdef uint8_t* alive
    cdef _SpecBucket* buckets

    cdef uint64_t* q_words
    cdef Py_ssize_t* q_nz_idx
    cdef uint64_t* q_nz_mask
    cdef int* q_nz_pop

    def __cinit__(self, int num_pos, int max_base, object state=None):
        cdef int b
        self.num_pos = num_pos
        self.max_base = max_base
        self.pos_bytes = (num_pos + 7) // 8
        self.W = (self.pos_bytes + 7) // 8
        self.W_eff = self.W if self.W > 0 else 1
        self.endian_known = False
        self.pos_big = True
        self.tail_mask = 0xFF
        self.state = state
        self.ss_version = -1

        self.clean_map = {}
        self.noisy_map = {}
        self.n_wids = 0
        self.cap_wids = 256
        self.alive = <uint8_t*>malloc(self.cap_wids * sizeof(uint8_t))
        self.buckets = <_SpecBucket*>calloc(max_base + 1, sizeof(_SpecBucket))
        self.q_words = <uint64_t*>malloc(self.W_eff * sizeof(uint64_t))
        self.q_nz_idx = <Py_ssize_t*>malloc(self.W_eff * sizeof(Py_ssize_t))
        self.q_nz_mask = <uint64_t*>malloc(self.W_eff * sizeof(uint64_t))
        self.q_nz_pop = <int*>malloc(self.W_eff * sizeof(int))
        if (
            self.alive == NULL or self.buckets == NULL or self.q_words == NULL
            or self.q_nz_idx == NULL or self.q_nz_mask == NULL or self.q_nz_pop == NULL
        ):
            raise MemoryError()
        for b in range(1, max_base + 1):
            _spec_bucket_init(&self.buckets[b], self.W_eff)
        if state is not None:
            self.sync_clean()

    def __dealloc__(self):
        cdef int b
        if self.buckets != NULL:
            for b in range(1, self.max_base + 1):
                _spec_bucket_free(&self.buckets[b])
            free(self.buckets)
        free(self.alive)
        free(self.q_words)
        free(self.q_nz_idx)
        free(self.q_nz_mask)
        free(self.q_nz_pop)

    cdef inline void _ensure_endian(self, object ba):
        cdef object end_attr
        if not self.endian_known:
            end_attr = getattr(ba, "endian", "big")
            self.pos_big = ((end_attr() if callable(end_attr) else end_attr) == "big")
            self.tail_mask = _tail_byte_mask(self.num_pos, self.pos_big)
            self.endian_known = True

    cdef int32_t _new_wid(self) except -1:
        cdef Py_ssize_t wid = self.n_wids
        cdef Py_ssize_t new_cap
        cdef uint8_t* p
        if wid == self.cap_wids:
            new_cap = self.cap_wids * 2
            p = <uint8_t*>realloc(self.alive, new_cap * sizeof(uint8_t))
            if p == NULL:
                raise MemoryError()
            self.alive = p
            self.cap_wids = new_cap
        self.alive[wid] = 1
        self.n_wids = wid + 1
        return <int32_t>wid

    cdef void _insert_clean(self, object pos_ba, int prog_size, int tp_val) except *:
        cdef object prev
        cdef int32_t wid
        cdef int old_b, pop = 0
        cdef Py_ssize_t w, idx
        cdef _SpecBucket* bkt
        if prog_size > self.max_base or prog_size < 1:
            return
        prev = self.clean_map.get(pos_ba)
        if prev is not None:
            old_b = <int>prev[1]
            if prog_size >= old_b:
                return
            self.alive[<int32_t>prev[0]] = 0
            self.buckets[old_b].n_dead += 1
        self._ensure_endian(pos_ba)
        _unpack_bitarray_u64(pos_ba, self.q_words, self.W_eff, self.pos_bytes, self.tail_mask)
        if tp_val < 0:
            for w in range(self.W):
                pop += __builtin_popcountll(self.q_words[w])
            tp_val = pop
        bkt = &self.buckets[prog_size]
        if bkt.n_buf == 64:
            _spec_bucket_flush(bkt, self.alive, self.W, self.W_eff)
        wid = self._new_wid()
        idx = bkt.n_buf
        bkt.b_tp[idx] = tp_val
        bkt.b_wid[idx] = wid
        for w in range(self.W):
            bkt.b_cols[w * 64 + idx] = self.q_words[w]
        bkt.n_buf = idx + 1
        self.clean_map[pos_ba] = (wid, prog_size)

    cpdef void add_clean(
        self, object pos_ba, int prog_size, int tp_val=-1, long long new_ss_version=-1
    ):
        if new_ss_version < 0:
            self._insert_clean(pos_ba, prog_size, tp_val)
        elif self.ss_version == new_ss_version - 1:
            self._insert_clean(pos_ba, prog_size, tp_val)
            self.ss_version = new_ss_version

    cpdef void sync_clean(self):
        cdef object pos_ba, sz_obj, pair
        cdef dict success_sets
        cdef long long target_ver
        if self.state is None:
            return
        success_sets = <dict>self.state.success_sets
        target_ver = <long long>self.state.success_sets_version
        for pair in self.clean_map.values():
            self.alive[<int32_t>pair[0]] = 0
            self.buckets[<int>pair[1]].n_dead += 1
        self.clean_map.clear()
        for pos_ba, sz_obj in success_sets.items():
            self._insert_clean(pos_ba, <int>sz_obj, -1)
        self.ss_version = target_ver

    cpdef void add_noisy(
        self, object prog_hash, object pos_ba, int prog_size, int tp_val, int fp_val
    ):
        cdef int base = prog_size + fp_val
        cdef object prev = self.noisy_map.pop(prog_hash, None)
        cdef int32_t wid
        cdef Py_ssize_t w, idx
        cdef _SpecBucket* bkt
        if prev is not None:
            self.alive[<int32_t>prev[0]] = 0
            self.buckets[<int>prev[1]].n_dead += 1
        if fp_val <= 0 or base > self.max_base or base < 1:
            return
        self._ensure_endian(pos_ba)
        _unpack_bitarray_u64(pos_ba, self.q_words, self.W_eff, self.pos_bytes, self.tail_mask)
        bkt = &self.buckets[base]
        if bkt.n_buf == 64:
            _spec_bucket_flush(bkt, self.alive, self.W, self.W_eff)
        wid = self._new_wid()
        idx = bkt.n_buf
        bkt.b_tp[idx] = tp_val
        bkt.b_wid[idx] = wid
        for w in range(self.W):
            bkt.b_cols[w * 64 + idx] = self.q_words[w]
        bkt.n_buf = idx + 1
        self.noisy_map[prog_hash] = (wid, base)

    cpdef void remove_prog(self, object prog_hash):
        cdef object pair = self.noisy_map.pop(prog_hash, None)
        if pair is None:
            return
        self.alive[<int32_t>pair[0]] = 0
        self.buckets[<int>pair[1]].n_dead += 1

    cpdef int query(
        self,
        object pos_covered,
        int tp,
        int current_bound,
        int max_rule_size,
    ):
        cdef int best_bound = current_bound if current_bound < max_rule_size + 1 else max_rule_size + 1
        cdef int max_b = best_bound - 1
        cdef int b, pop
        cdef Py_ssize_t w, k_nz = 0, j, w0
        cdef uint64_t qw, q0
        cdef _SpecBucket* buckets
        cdef _SpecBucket* bkt
        cdef uint64_t* q_words
        cdef Py_ssize_t* nz_idx
        cdef uint64_t* nz_mask
        cdef int* nz_pop
        cdef const uint8_t* alive

        if self.state is not None and <long long>self.state.success_sets_version != self.ss_version:
            self.sync_clean()

        if max_b > self.max_base:
            max_b = self.max_base
        if max_b < 1:
            return current_bound if best_bound > max_rule_size else best_bound

        q_words = self.q_words
        nz_idx = self.q_nz_idx
        nz_mask = self.q_nz_mask
        nz_pop = self.q_nz_pop

        self._ensure_endian(pos_covered)
        _unpack_bitarray_u64(pos_covered, q_words, self.W_eff, self.pos_bytes, self.tail_mask)

        with nogil:
            for w in range(self.W):
                qw = q_words[w]
                if qw != 0:
                    pop = __builtin_popcountll(qw)
                    j = k_nz
                    while j > 0 and nz_pop[j - 1] < pop:
                        nz_idx[j] = nz_idx[j - 1]
                        nz_mask[j] = nz_mask[j - 1]
                        nz_pop[j] = nz_pop[j - 1]
                        j -= 1
                    nz_idx[j] = w
                    nz_mask[j] = qw
                    nz_pop[j] = pop
                    k_nz += 1

        buckets = self.buckets
        b = 1
        while b < best_bound and b <= max_b:
            bkt = &buckets[b]
            if bkt.n_dead >= 64 and bkt.n_dead * 2 >= bkt.n_sorted + bkt.n_buf:
                _spec_bucket_flush(bkt, self.alive, self.W, self.W_eff)
            b += 1

        alive = self.alive
        with nogil:
            w0 = nz_idx[0] if k_nz > 0 else 0
            q0 = nz_mask[0] if k_nz > 0 else 0
            b = 1
            while b < best_bound and b <= max_b:
                bkt = &buckets[b]
                if bkt.n_sorted > 0:
                    if bkt.n_dead == 0:
                        best_bound = _scan_spec_block(
                            b, tp, best_bound, bkt.n_sorted, bkt.cap_sorted,
                            bkt.s_tp, bkt.s_wid, bkt.s_cols, alive,
                            w0, q0, k_nz, nz_idx, nz_mask, True, False,
                        )
                    else:
                        best_bound = _scan_spec_block(
                            b, tp, best_bound, bkt.n_sorted, bkt.cap_sorted,
                            bkt.s_tp, bkt.s_wid, bkt.s_cols, alive,
                            w0, q0, k_nz, nz_idx, nz_mask, True, True,
                        )
                if bkt.n_buf > 0 and best_bound > b:
                    best_bound = _scan_spec_block(
                        b, tp, best_bound, bkt.n_buf, 64,
                        bkt.b_tp, bkt.b_wid, bkt.b_cols, alive,
                        w0, q0, k_nz, nz_idx, nz_mask, False, True,
                    )
                b += 1

        if best_bound > max_rule_size:
            return current_bound
        return best_bound
