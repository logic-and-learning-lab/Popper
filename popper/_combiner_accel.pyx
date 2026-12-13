# cython: language_level=3, boundscheck=False, wraparound=False, cdivision=True
from libc.stdint cimport uint64_t, int32_t, uint8_t
from libc.stdlib cimport malloc, calloc, realloc, free
from libc.string cimport memcpy, memset
from cpython.buffer cimport PyObject_GetBuffer, PyBuffer_Release, PyBUF_SIMPLE, Py_buffer
from cpython.list cimport PyList_GET_ITEM
from cpython.long cimport PyLong_AsLong
from cpython.set cimport PySet_New, PySet_Add, PySet_Discard, PySet_Contains, PySet_GET_SIZE
from cpython.tuple cimport PyTuple_GET_ITEM
from bitarray import frozenbitarray

cdef extern from *:
    int __builtin_popcountll(unsigned long long) nogil
    int __builtin_ctzll(unsigned long long) nogil
    int __builtin_clzll(unsigned long long) nogil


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


cdef inline uint64_t _rotl64(uint64_t x, int s) noexcept nogil:
    return x if s == 0 else ((x << s) | (x >> (64 - s)))


cdef inline Py_ssize_t _dom_pos_sigs_and_nz(
    const uint64_t* pos_w, const uint64_t* valid_mask, Py_ssize_t Wp,
    uint64_t* out_psig, uint64_t* out_pbar, Py_ssize_t* nz_idx, uint64_t* nz_mask,
) noexcept nogil:
    cdef Py_ssize_t w, kp = 0
    cdef int sh
    cdef uint64_t psig = 0, pbar = 0, pw, bw
    for w in range(Wp):
        sh = <int>((w * 19) & 63)
        pw = pos_w[w]
        if pw != 0:
            psig |= _rotl64(pw, sh)
            nz_idx[kp] = w
            nz_mask[kp] = pw
            kp += 1
        bw = (~pw) & valid_mask[w]
        if bw != 0:
            pbar |= _rotl64(bw, sh)
    out_psig[0] = psig
    out_pbar[0] = pbar
    return kp


cdef inline Py_ssize_t _dom_neg_sig_and_nz(
    const uint64_t* neg_w, Py_ssize_t Wn,
    uint64_t* out_nsig, Py_ssize_t* nz_idx, uint64_t* nz_mask,
) noexcept nogil:
    cdef Py_ssize_t w, kn = 0
    cdef uint64_t nsig = 0, nw
    for w in range(Wn):
        nw = neg_w[w]
        if nw != 0:
            nsig |= _rotl64(nw, <int>((w * 19) & 63))
            nz_idx[kn] = w
            nz_mask[kn] = nw
            kn += 1
    out_nsig[0] = nsig
    return kn


cdef inline void _dom_prepare_nz_rem(
    Py_ssize_t k, Py_ssize_t* nz_idx, uint64_t* nz_mask, int* nz_pop, int* nz_rem,
) noexcept nogil:
    cdef Py_ssize_t i, j, idx_i
    cdef uint64_t mask_i
    cdef int pop_i, acc = 0
    for i in range(k):
        nz_pop[i] = __builtin_popcountll(nz_mask[i])
    for i in range(1, k):
        idx_i = nz_idx[i]; mask_i = nz_mask[i]; pop_i = nz_pop[i]
        j = i - 1
        while j >= 0 and nz_pop[j] < pop_i:
            nz_idx[j + 1] = nz_idx[j]
            nz_mask[j + 1] = nz_mask[j]
            nz_pop[j + 1] = nz_pop[j]
            j -= 1
        nz_idx[j + 1] = idx_i; nz_mask[j + 1] = mask_i; nz_pop[j + 1] = pop_i
    j = k - 1
    while j >= 0:
        nz_rem[j] = acc
        acc += nz_pop[j]
        j -= 1


cdef inline void _transpose_64x64(const uint64_t* src, int n_valid, uint64_t* dst) noexcept nogil:
    cdef uint64_t t[64]
    cdef uint64_t masks[6]
    cdef int i, k, st, step
    cdef uint64_t mask, x, y
    masks[0] = 0x00000000FFFFFFFFULL; masks[1] = 0x0000FFFF0000FFFFULL
    masks[2] = 0x00FF00FF00FF00FFULL; masks[3] = 0x0F0F0F0F0F0F0F0FULL
    masks[4] = 0x3333333333333333ULL; masks[5] = 0x5555555555555555ULL
    for i in range(n_valid):
        t[i] = src[i]
    for i in range(n_valid, 64):
        t[i] = 0
    for st in range(6):
        step = 32 >> st
        mask = masks[st]
        k = 0
        while k < 64:
            for i in range(k, k + step):
                x = t[i]; y = t[i + step]
                t[i] = (x & mask) | ((y & mask) << step)
                t[i + step] = ((x >> step) & mask) | (y & (~mask))
            k += step << 1
    memcpy(dst, t, 64 * sizeof(uint64_t))


cdef struct _DomHotBlock64:
    int32_t max_tp
    int32_t min_tp
    int32_t n_slots
    uint64_t live_mask
    uint64_t tp_slice[31]
    uint64_t psig_slice[64]
    uint64_t pbar_slice[64]
    uint64_t nsig_slice[64]


cdef struct _DomColdMeta64:
    int32_t tp[64]
    int32_t wid[64]
    uint64_t psig[64]
    uint64_t pbar[64]
    uint64_t nsig[64]


cdef struct _DomSortItem:
    int32_t tp
    int32_t wid
    uint64_t psig
    uint64_t pbar
    uint64_t nsig


cdef struct _DomSubBkt:
    Py_ssize_t n_live
    Py_ssize_t n_blocks
    Py_ssize_t n_sorted_blocks
    Py_ssize_t cap_blocks
    _DomHotBlock64* blocks
    _DomColdMeta64* meta


cdef struct _DomSizeGrp:
    int fp_cap
    int fp_words_cap
    int max_fp_seen
    uint64_t* active_fp_bits
    int32_t* max_tp_by_fp
    int32_t* min_tp_by_fp
    _DomSubBkt* fp_bkts


cdef struct _DomQueryCtx:
    int tp_bits
    bint use_pbar
    bint exact_from_sigs
    bint nz_ready
    uint64_t q_psig
    uint64_t q_pbar
    uint64_t q_nsig
    Py_ssize_t Wp_eff
    Py_ssize_t Wn_eff
    const uint64_t* pos_arena
    const uint64_t* neg_arena
    Py_ssize_t kp
    Py_ssize_t* p_nz_idx
    uint64_t* p_nz_mask
    int* p_nz_pop
    int* p_nz_rem
    Py_ssize_t kn
    Py_ssize_t* n_nz_idx
    uint64_t* n_nz_mask
    int* n_nz_pop
    int* n_nz_rem


cdef inline uint64_t _dom_tp_ge_mask(const _DomHotBlock64* blk, int thr, int tp_bits) noexcept nogil:
    cdef uint64_t ge = ~(<uint64_t>0)
    cdef int k
    for k in range(tp_bits):
        if (thr >> k) & 1:
            ge &= blk.tp_slice[k]
        else:
            ge |= blk.tp_slice[k]
    return ge


cdef void _dom_sort_sub_nogil(
    _DomSubBkt* sub, int fp1, int tp_bits,
    int32_t* max_tp_by_fp, int32_t* min_tp_by_fp, int32_t* wid_loc, _DomSortItem* buf,
) noexcept nogil:
    cdef Py_ssize_t bi, nb = sub.n_blocks, n = 0, i, j, gap, nb_full, nb_new, base
    cdef int slot, rem, k, tp_v, g_idx
    cdef uint64_t m, bit_j
    cdef _DomHotBlock64* blk
    cdef _DomColdMeta64* mt
    cdef _DomSortItem key
    cdef int gaps[8]
    gaps[0] = 701; gaps[1] = 301; gaps[2] = 132; gaps[3] = 57
    gaps[4] = 23;  gaps[5] = 10;  gaps[6] = 4;   gaps[7] = 1

    for bi in range(nb):
        m = sub.blocks[bi].live_mask
        mt = &sub.meta[bi]
        while m != 0:
            slot = __builtin_ctzll(m)
            m &= m - 1
            buf[n].tp = mt.tp[slot]; buf[n].wid = mt.wid[slot]
            buf[n].psig = mt.psig[slot]; buf[n].pbar = mt.pbar[slot]; buf[n].nsig = mt.nsig[slot]
            n += 1

    if n == 0:
        sub.n_blocks = 0; sub.n_sorted_blocks = 0
        return

    for g_idx in range(8):
        gap = gaps[g_idx]
        if gap >= n:
            continue
        for i in range(gap, n):
            key = buf[i]
            j = i
            while j >= gap and buf[j - gap].tp < key.tp:
                buf[j] = buf[j - gap]
                j -= gap
            buf[j] = key

    nb_full = n >> 6
    rem = <int>(n & 63)
    nb_new = nb_full + (1 if rem > 0 else 0)

    for bi in range(nb_full):
        base = bi << 6
        blk = &sub.blocks[bi]; mt = &sub.meta[bi]
        blk.n_slots = 64
        blk.max_tp = buf[base].tp
        blk.min_tp = buf[base + 63].tp
        blk.live_mask = ~(<uint64_t>0)
        for slot in range(64):
            mt.tp[slot] = buf[base + slot].tp; mt.wid[slot] = buf[base + slot].wid
            mt.psig[slot] = buf[base + slot].psig; mt.pbar[slot] = buf[base + slot].pbar
            mt.nsig[slot] = buf[base + slot].nsig
            wid_loc[mt.wid[slot]] = ((<int32_t>bi) << 6) | slot
        _transpose_64x64(mt.psig, 64, blk.psig_slice)
        _transpose_64x64(mt.pbar, 64, blk.pbar_slice)
        _transpose_64x64(mt.nsig, 64, blk.nsig_slice)

    if rem > 0:
        bi = nb_full
        base = bi << 6
        blk = &sub.blocks[bi]; mt = &sub.meta[bi]
        memset(blk, 0, sizeof(_DomHotBlock64))
        blk.n_slots = rem
        blk.max_tp = buf[base].tp
        blk.min_tp = buf[base + rem - 1].tp
        blk.live_mask = ((<uint64_t>1) << rem) - 1
        for slot in range(rem):
            tp_v = buf[base + slot].tp
            mt.tp[slot] = tp_v; mt.wid[slot] = buf[base + slot].wid
            mt.psig[slot] = buf[base + slot].psig; mt.pbar[slot] = buf[base + slot].pbar
            mt.nsig[slot] = buf[base + slot].nsig
            wid_loc[mt.wid[slot]] = ((<int32_t>bi) << 6) | slot
            bit_j = (<uint64_t>1) << slot
            k = 0
            while (tp_v >> k) != 0 and k < tp_bits:
                if (tp_v >> k) & 1:
                    blk.tp_slice[k] |= bit_j
                k += 1
        _transpose_64x64(mt.psig, rem, blk.psig_slice)
        _transpose_64x64(mt.pbar, rem, blk.pbar_slice)
        _transpose_64x64(mt.nsig, rem, blk.nsig_slice)

    sub.n_blocks = nb_new
    sub.n_sorted_blocks = nb_full
    max_tp_by_fp[fp1] = buf[0].tp
    min_tp_by_fp[fp1] = buf[n - 1].tp


cdef void _dom_grp_free(_DomSizeGrp* g) noexcept nogil:
    cdef int f
    if g.fp_bkts != NULL:
        for f in range(g.fp_cap):
            free(g.fp_bkts[f].blocks); g.fp_bkts[f].blocks = NULL
            free(g.fp_bkts[f].meta);   g.fp_bkts[f].meta = NULL
        free(g.fp_bkts); g.fp_bkts = NULL
    free(g.active_fp_bits); g.active_fp_bits = NULL
    free(g.max_tp_by_fp);   g.max_tp_by_fp = NULL
    free(g.min_tp_by_fp);   g.min_tp_by_fp = NULL
    g.fp_cap = 0; g.fp_words_cap = 0; g.max_fp_seen = -1


cdef void _dom_grp_ensure_fp(_DomSizeGrp* g, int fp_val) except *:
    cdef int old_cap = g.fp_cap, new_cap, old_w, new_w, f
    cdef _DomSubBkt* nb
    cdef uint64_t* nbits
    cdef int32_t* nmax
    cdef int32_t* nmin
    if fp_val < old_cap:
        return
    new_cap = 64 if old_cap == 0 else old_cap * 2
    while new_cap <= fp_val:
        new_cap *= 2
    new_w = (new_cap + 63) // 64
    old_w = g.fp_words_cap

    nb = <_DomSubBkt*>realloc(g.fp_bkts, new_cap * sizeof(_DomSubBkt))
    if nb == NULL:
        raise MemoryError()
    memset(nb + old_cap, 0, (new_cap - old_cap) * sizeof(_DomSubBkt))
    g.fp_bkts = nb

    nbits = <uint64_t*>realloc(g.active_fp_bits, new_w * sizeof(uint64_t))
    if nbits == NULL:
        raise MemoryError()
    memset(nbits + old_w, 0, (new_w - old_w) * sizeof(uint64_t))
    g.active_fp_bits = nbits

    nmax = <int32_t*>realloc(g.max_tp_by_fp, new_cap * sizeof(int32_t))
    if nmax == NULL:
        raise MemoryError()
    g.max_tp_by_fp = nmax

    nmin = <int32_t*>realloc(g.min_tp_by_fp, new_cap * sizeof(int32_t))
    if nmin == NULL:
        raise MemoryError()
    g.min_tp_by_fp = nmin

    for f in range(old_cap, new_cap):
        g.max_tp_by_fp[f] = -1
        g.min_tp_by_fp[f] = 0x7FFFFFFF

    g.fp_cap = new_cap
    g.fp_words_cap = new_w


# Exact check of |Q_a \ W_a| + |W_b \ Q_b| <= budget using sparse non-zero query words
cdef inline bint _dom_exact_pair(
    _DomQueryCtx* q,
    int32_t wid,
    int budget,
    int w_b_card,
    bint pass1,
) noexcept nogil:
    cdef Py_ssize_t p, ka, kb, Wa_eff, Wb_eff
    cdef const Py_ssize_t* a_idx
    cdef const uint64_t* a_mask
    cdef const Py_ssize_t* b_idx
    cdef const uint64_t* b_mask
    cdef const int* b_rem
    cdef const uint64_t* wa
    cdef const uint64_t* wb
    cdef int miss_a = 0, inter_b = 0

    if not q.nz_ready:
        if q.kp > 1:
            _dom_prepare_nz_rem(q.kp, q.p_nz_idx, q.p_nz_mask, q.p_nz_pop, q.p_nz_rem)
        elif q.kp == 1:
            q.p_nz_rem[0] = 0
        if q.kn > 1:
            _dom_prepare_nz_rem(q.kn, q.n_nz_idx, q.n_nz_mask, q.n_nz_pop, q.n_nz_rem)
        elif q.kn == 1:
            q.n_nz_rem[0] = 0
        q.nz_ready = True

    if pass1:
        ka = q.kp; a_idx = q.p_nz_idx; a_mask = q.p_nz_mask; Wa_eff = q.Wp_eff; wa = q.pos_arena + (<Py_ssize_t>wid) * Wa_eff
        kb = q.kn; b_idx = q.n_nz_idx; b_mask = q.n_nz_mask; b_rem = q.n_nz_rem; Wb_eff = q.Wn_eff; wb = q.neg_arena + (<Py_ssize_t>wid) * Wb_eff
    else:
        ka = q.kn; a_idx = q.n_nz_idx; a_mask = q.n_nz_mask; Wa_eff = q.Wn_eff; wa = q.neg_arena + (<Py_ssize_t>wid) * Wa_eff
        kb = q.kp; b_idx = q.p_nz_idx; b_mask = q.p_nz_mask; b_rem = q.p_nz_rem; Wb_eff = q.Wp_eff; wb = q.pos_arena + (<Py_ssize_t>wid) * Wb_eff

    if budget == 0:
        for p in range(ka):
            if (a_mask[p] & (~wa[a_idx[p]])) != 0:
                return False
    else:
        for p in range(ka):
            miss_a += __builtin_popcountll(a_mask[p] & (~wa[a_idx[p]]))
            if miss_a > budget:
                return False

    if w_b_card <= budget - miss_a:
        return True
    if kb == 0:
        return False
    for p in range(kb):
        inter_b += __builtin_popcountll(b_mask[p] & wb[b_idx[p]])
        if miss_a + w_b_card - inter_b - b_rem[p] > budget:
            return False
    return (miss_a + w_b_card - inter_b) <= budget


# 64-way bit-parallel threshold filter across two 64-slice signature streams
cdef inline uint64_t _dom_slice_filter64(
    uint64_t cand,
    int budget,
    uint64_t bits1, const uint64_t* slices1, uint64_t inv1,
    uint64_t bits2, const uint64_t* slices2, uint64_t inv2,
) noexcept nogil:
    cdef uint64_t m[16]
    cdef uint64_t s, m0, m1
    cdef int b, r
    if budget == 0:
        while (cand & (cand - 1)) != 0 and bits1 != 0:
            b = __builtin_ctzll(bits1); bits1 &= bits1 - 1
            cand &= slices1[b] ^ inv1
        while (cand & (cand - 1)) != 0 and bits2 != 0:
            b = __builtin_ctzll(bits2); bits2 &= bits2 - 1
            cand &= slices2[b] ^ inv2
        return cand
    if budget == 1:
        m0 = cand; m1 = cand
        while (m1 & (m1 - 1)) != 0 and bits1 != 0:
            b = __builtin_ctzll(bits1); bits1 &= bits1 - 1
            s = slices1[b] ^ inv1
            m1 = (m1 & s) | m0; m0 &= s
        if m1 == 0:
            return 0
        while (m1 & (m1 - 1)) != 0 and bits2 != 0:
            b = __builtin_ctzll(bits2); bits2 &= bits2 - 1
            s = slices2[b] ^ inv2
            m1 = (m1 & s) | m0; m0 &= s
        return m1
    if budget > 15:
        return cand
    for r in range(budget + 1):
        m[r] = cand
    while (m[budget] & (m[budget] - 1)) != 0 and bits1 != 0:
        b = __builtin_ctzll(bits1); bits1 &= bits1 - 1
        s = slices1[b] ^ inv1
        for r in range(budget, 0, -1):
            m[r] = (m[r] & s) | m[r - 1]
        m[0] &= s
    if m[budget] == 0:
        return 0
    while (m[budget] & (m[budget] - 1)) != 0 and bits2 != 0:
        b = __builtin_ctzll(bits2); bits2 &= bits2 - 1
        s = slices2[b] ^ inv2
        for r in range(budget, 0, -1):
            m[r] = (m[r] & s) | m[r - 1]
        m[0] &= s
    return m[budget]


cdef inline bint _dom_verify_pass1(
    _DomQueryCtx* q, const _DomHotBlock64* blk, const _DomColdMeta64* mt,
    uint64_t cand, int slack, int fp1,
) noexcept nogil:
    cdef int slot, l1, l2
    cdef uint64_t bits1 = (~q.q_pbar) if q.use_pbar else q.q_psig
    cdef const uint64_t* sl1 = <const uint64_t*>blk.pbar_slice
    if not q.use_pbar:
        sl1 = <const uint64_t*>blk.psig_slice
    cdef uint64_t inv1 = (~(<uint64_t>0)) if q.use_pbar else 0
    cdef uint64_t bits2 = (~q.q_nsig) if fp1 > 0 else 0
    cand = _dom_slice_filter64(cand, slack, bits1, sl1, inv1, bits2, blk.nsig_slice, ~(<uint64_t>0))
    while cand != 0:
        slot = __builtin_ctzll(cand); cand &= cand - 1
        if slack == 0:
            if (q.q_psig & (~mt.psig[slot])) != 0 or (mt.nsig[slot] & (~q.q_nsig)) != 0 or (mt.pbar[slot] & (~q.q_pbar)) != 0:
                continue
        else:
            l1 = __builtin_popcountll(q.q_psig & (~mt.psig[slot]))
            l2 = __builtin_popcountll(mt.pbar[slot] & (~q.q_pbar))
            if l2 > l1:
                l1 = l2
            if l1 > slack or (fp1 > slack - l1 and l1 + __builtin_popcountll(mt.nsig[slot] & (~q.q_nsig)) > slack):
                continue
        if q.exact_from_sigs or _dom_exact_pair(q, mt.wid[slot], slack, fp1, True):
            return True
    return False


cdef inline void _dom_verify_pass2(
    _DomQueryCtx* q, const _DomHotBlock64* blk, const _DomColdMeta64* mt,
    uint64_t cand, int slack_b, int32_t* out_wids, Py_ssize_t* n_del_ptr,
) noexcept nogil:
    cdef int slot, a1, l1, l2
    cdef uint64_t bits2 = q.q_pbar if q.use_pbar else (~q.q_psig)
    cdef const uint64_t* sl2 = <const uint64_t*>blk.pbar_slice
    if not q.use_pbar:
        sl2 = <const uint64_t*>blk.psig_slice
    cdef uint64_t inv2 = 0 if q.use_pbar else (~(<uint64_t>0))
    cand = _dom_slice_filter64(cand, slack_b, q.q_nsig, blk.nsig_slice, 0, bits2, sl2, inv2)
    while cand != 0:
        slot = __builtin_ctzll(cand); cand &= cand - 1
        if slack_b == 0:
            if (q.q_nsig & (~mt.nsig[slot])) != 0 or (mt.psig[slot] & (~q.q_psig)) != 0 or (q.q_pbar & (~mt.pbar[slot])) != 0:
                continue
        else:
            a1 = __builtin_popcountll(q.q_nsig & (~mt.nsig[slot]))
            l1 = __builtin_popcountll(mt.psig[slot] & (~q.q_psig))
            l2 = __builtin_popcountll(q.q_pbar & (~mt.pbar[slot]))
            if l2 > l1:
                l1 = l2
            if a1 + l1 > slack_b:
                continue
        if q.exact_from_sigs or _dom_exact_pair(q, mt.wid[slot], slack_b, mt.tp[slot], False):
            out_wids[n_del_ptr[0]] = mt.wid[slot]
            n_del_ptr[0] += 1


cdef inline bint _dom_sub_pass1(_DomQueryCtx* q, const _DomSubBkt* sub, int min_tp, int slack, int fp1) noexcept nogil:
    cdef Py_ssize_t bi, ns = sub.n_sorted_blocks, nb = sub.n_blocks
    cdef int lo, hi, mid
    cdef const _DomHotBlock64* blk
    cdef const _DomColdMeta64* mt
    cdef uint64_t cand

    for bi in range(ns):
        blk = &sub.blocks[bi]
        if blk.max_tp < min_tp:
            break
        cand = blk.live_mask
        if cand == 0:
            continue
        mt = &sub.meta[bi]
        if blk.min_tp < min_tp:
            lo = 0; hi = blk.n_slots
            while lo < hi:
                mid = (lo + hi) >> 1
                if mt.tp[mid] >= min_tp:
                    lo = mid + 1
                else:
                    hi = mid
            if lo == 0:
                continue
            if lo < 64:
                cand &= ((<uint64_t>1) << lo) - 1
            if cand == 0:
                continue
        if _dom_verify_pass1(q, blk, mt, cand, slack, fp1):
            return True

    for bi in range(ns, nb):
        blk = &sub.blocks[bi]
        if blk.max_tp < min_tp:
            continue
        cand = blk.live_mask
        if cand == 0:
            continue
        if blk.min_tp < min_tp:
            cand &= _dom_tp_ge_mask(blk, min_tp, q.tp_bits)
            if cand == 0:
                continue
        if _dom_verify_pass1(q, blk, &sub.meta[bi], cand, slack, fp1):
            return True
    return False


cdef inline void _dom_sub_pass2(
    _DomQueryCtx* q, const _DomSubBkt* sub, int max_tp, int slack_b,
    int32_t* out_wids, Py_ssize_t* n_del_ptr,
) noexcept nogil:
    cdef Py_ssize_t bi, ns = sub.n_sorted_blocks, nb = sub.n_blocks, blo, bhi, bmid
    cdef int lo, hi, mid
    cdef const _DomHotBlock64* blk
    cdef const _DomColdMeta64* mt
    cdef uint64_t cand

    if ns > 0 and sub.blocks[ns - 1].min_tp <= max_tp:
        blo = 0; bhi = ns
        while blo < bhi:
            bmid = (blo + bhi) >> 1
            if sub.blocks[bmid].min_tp > max_tp:
                blo = bmid + 1
            else:
                bhi = bmid
        for bi in range(blo, ns):
            blk = &sub.blocks[bi]
            if blk.min_tp > max_tp:
                continue
            cand = blk.live_mask
            if cand == 0:
                continue
            mt = &sub.meta[bi]
            if blk.max_tp > max_tp:
                lo = 0; hi = blk.n_slots
                while lo < hi:
                    mid = (lo + hi) >> 1
                    if mt.tp[mid] > max_tp:
                        lo = mid + 1
                    else:
                        hi = mid
                if lo >= blk.n_slots:
                    continue
                cand &= (~(<uint64_t>0)) << lo
                if cand == 0:
                    continue
            _dom_verify_pass2(q, blk, mt, cand, slack_b, out_wids, n_del_ptr)

    for bi in range(ns, nb):
        blk = &sub.blocks[bi]
        if blk.min_tp > max_tp:
            continue
        cand = blk.live_mask
        if cand == 0:
            continue
        if blk.max_tp > max_tp:
            cand &= ~_dom_tp_ge_mask(blk, max_tp + 1, q.tp_bits)
            if cand == 0:
                continue
        _dom_verify_pass2(q, blk, &sub.meta[bi], cand, slack_b, out_wids, n_del_ptr)


cdef class DomPoolScanner:
    """2D (size, fp)-partitioned, 64-witness vertical bit-sliced MDL dominance index.

    - Stores rotated 64-bit partition signatures (psig, pbar_sig, nsig) transposed into
      64-witness vertical bit-slices so 64 candidates are filtered simultaneously via
      bitwise intersections (slack == 0) or a monotone shift register (slack >= 1)
    - Appends new witnesses in O(1) into an unsorted tail block with bit-sliced tp range
      masks; multi-block sub-buckets (>= 4 blocks) lazily tp-sort full 64-witness blocks
      at geometric intervals so Pass 1 breaks early and Pass 2 binary-searches blocks
    - Full positive and negative bitvectors live once in a flat wid-indexed row arena
      and are read only for the < 0.1% signature survivors
    """
    cdef int num_pos
    cdef int num_neg
    cdef int half_pos
    cdef int tp_bits
    cdef Py_ssize_t pos_bytes
    cdef Py_ssize_t neg_bytes
    cdef Py_ssize_t Wp
    cdef Py_ssize_t Wp_eff
    cdef Py_ssize_t Wn
    cdef Py_ssize_t Wn_eff
    cdef bint pos_endian_known
    cdef bint neg_endian_known
    cdef uint8_t pos_tail_mask
    cdef uint8_t neg_tail_mask
    cdef uint64_t* pos_valid_mask

    cdef int max_size_cap
    cdef int max_size_seen
    cdef _DomSizeGrp* groups

    cdef dict hash_to_info
    cdef list wid_to_hash
    cdef Py_ssize_t n_wids
    cdef Py_ssize_t cap_wids
    cdef Py_ssize_t n_live_total
    cdef Py_ssize_t n_free_wids
    cdef int32_t* free_wids
    cdef int32_t* wid_loc
    cdef _DomSortItem* sort_buf
    cdef uint64_t* pos_arena
    cdef uint64_t* neg_arena

    cdef object last_pos_obj
    cdef object last_neg_obj
    cdef uint64_t last_psig
    cdef uint64_t last_pbar
    cdef uint64_t last_nsig

    cdef uint64_t* q_pos
    cdef uint64_t* q_neg
    cdef Py_ssize_t* p_nz_idx
    cdef uint64_t* p_nz_mask
    cdef int* p_nz_pop
    cdef int* p_nz_rem
    cdef Py_ssize_t* n_nz_idx
    cdef uint64_t* n_nz_mask
    cdef int* n_nz_pop
    cdef int* n_nz_rem
    cdef int32_t* del_wids
    cdef Py_ssize_t cap_del

    def __cinit__(self, int num_pos, int num_neg):
        cdef int s, tb = 1
        while tb < 31 and (1 << tb) <= num_pos:
            tb += 1
        self.num_pos = num_pos
        self.num_neg = num_neg
        self.half_pos = num_pos >> 1
        self.tp_bits = tb
        self.pos_bytes = (num_pos + 7) // 8
        self.neg_bytes = (num_neg + 7) // 8
        self.Wp = (self.pos_bytes + 7) // 8
        self.Wp_eff = self.Wp if self.Wp > 0 else 1
        self.Wn = (self.neg_bytes + 7) // 8
        self.Wn_eff = self.Wn if self.Wn > 0 else 1
        self.pos_endian_known = False
        self.neg_endian_known = False
        self.pos_tail_mask = 0xFF
        self.neg_tail_mask = 0xFF
        self.pos_valid_mask = <uint64_t*>calloc(self.Wp_eff, sizeof(uint64_t))

        self.max_size_cap = 32
        self.max_size_seen = -1
        self.groups = <_DomSizeGrp*>calloc(self.max_size_cap, sizeof(_DomSizeGrp))
        if self.groups == NULL or self.pos_valid_mask == NULL:
            raise MemoryError()
        for s in range(self.max_size_cap):
            self.groups[s].max_fp_seen = -1

        self.hash_to_info = {}
        self.wid_to_hash = []
        self.n_wids = 0
        self.cap_wids = 512
        self.n_live_total = 0
        self.n_free_wids = 0
        self.free_wids = <int32_t*>malloc(self.cap_wids * sizeof(int32_t))
        self.wid_loc = <int32_t*>malloc(self.cap_wids * sizeof(int32_t))
        self.sort_buf = <_DomSortItem*>malloc(self.cap_wids * sizeof(_DomSortItem))
        self.pos_arena = <uint64_t*>malloc(self.cap_wids * self.Wp_eff * sizeof(uint64_t))
        self.neg_arena = <uint64_t*>malloc(self.cap_wids * self.Wn_eff * sizeof(uint64_t))

        self.last_pos_obj = None
        self.last_neg_obj = None
        self.last_psig = 0
        self.last_pbar = 0
        self.last_nsig = 0

        self.q_pos = <uint64_t*>malloc(self.Wp_eff * sizeof(uint64_t))
        self.q_neg = <uint64_t*>malloc(self.Wn_eff * sizeof(uint64_t))
        self.p_nz_idx = <Py_ssize_t*>malloc(self.Wp_eff * sizeof(Py_ssize_t))
        self.p_nz_mask = <uint64_t*>malloc(self.Wp_eff * sizeof(uint64_t))
        self.p_nz_pop = <int*>malloc(self.Wp_eff * sizeof(int))
        self.p_nz_rem = <int*>malloc(self.Wp_eff * sizeof(int))
        self.n_nz_idx = <Py_ssize_t*>malloc(self.Wn_eff * sizeof(Py_ssize_t))
        self.n_nz_mask = <uint64_t*>malloc(self.Wn_eff * sizeof(uint64_t))
        self.n_nz_pop = <int*>malloc(self.Wn_eff * sizeof(int))
        self.n_nz_rem = <int*>malloc(self.Wn_eff * sizeof(int))
        self.cap_del = 256
        self.del_wids = <int32_t*>malloc(self.cap_del * sizeof(int32_t))
        if (
            self.free_wids == NULL or self.wid_loc == NULL or self.sort_buf == NULL
            or self.pos_arena == NULL or self.neg_arena == NULL
            or self.q_pos == NULL or self.q_neg == NULL
            or self.p_nz_idx == NULL or self.p_nz_mask == NULL or self.p_nz_pop == NULL or self.p_nz_rem == NULL
            or self.n_nz_idx == NULL or self.n_nz_mask == NULL or self.n_nz_pop == NULL or self.n_nz_rem == NULL
            or self.del_wids == NULL
        ):
            raise MemoryError()

    def __dealloc__(self):
        cdef int s
        if self.groups != NULL:
            for s in range(self.max_size_cap):
                _dom_grp_free(&self.groups[s])
            free(self.groups)
        free(self.pos_valid_mask)
        free(self.free_wids)
        free(self.wid_loc)
        free(self.sort_buf)
        free(self.pos_arena)
        free(self.neg_arena)
        free(self.q_pos); free(self.q_neg)
        free(self.p_nz_idx); free(self.p_nz_mask); free(self.p_nz_pop); free(self.p_nz_rem)
        free(self.n_nz_idx); free(self.n_nz_mask); free(self.n_nz_pop); free(self.n_nz_rem)
        free(self.del_wids)

    cdef void _ensure_size_cap(self, int prog_size) except *:
        cdef int old_cap = self.max_size_cap, new_cap, s
        cdef _DomSizeGrp* ng
        if prog_size < old_cap:
            return
        new_cap = old_cap * 2
        while new_cap <= prog_size:
            new_cap *= 2
        ng = <_DomSizeGrp*>realloc(self.groups, new_cap * sizeof(_DomSizeGrp))
        if ng == NULL:
            raise MemoryError()
        memset(ng + old_cap, 0, (new_cap - old_cap) * sizeof(_DomSizeGrp))
        for s in range(old_cap, new_cap):
            ng[s].max_fp_seen = -1
        self.groups = ng
        self.max_size_cap = new_cap

    cdef void _ensure_wid_cap(self) except *:
        cdef Py_ssize_t new_cap
        cdef int32_t* pf
        cdef int32_t* pw
        cdef _DomSortItem* ps
        cdef uint64_t* pp
        cdef uint64_t* pn
        if self.n_wids < self.cap_wids:
            return
        new_cap = self.cap_wids * 2
        pf = <int32_t*>realloc(self.free_wids, new_cap * sizeof(int32_t))
        if pf == NULL:
            raise MemoryError()
        self.free_wids = pf
        pw = <int32_t*>realloc(self.wid_loc, new_cap * sizeof(int32_t))
        if pw == NULL:
            raise MemoryError()
        self.wid_loc = pw
        ps = <_DomSortItem*>realloc(self.sort_buf, new_cap * sizeof(_DomSortItem))
        if ps == NULL:
            raise MemoryError()
        self.sort_buf = ps
        pp = <uint64_t*>realloc(self.pos_arena, new_cap * self.Wp_eff * sizeof(uint64_t))
        if pp == NULL:
            raise MemoryError()
        self.pos_arena = pp
        pn = <uint64_t*>realloc(self.neg_arena, new_cap * self.Wn_eff * sizeof(uint64_t))
        if pn == NULL:
            raise MemoryError()
        self.neg_arena = pn
        self.cap_wids = new_cap

    cdef inline void _unpack_pair(self, object pos_ba, object neg_ba, uint64_t* dst_pos, uint64_t* dst_neg) except *:
        cdef object end_attr
        cdef bint is_big
        cdef uint8_t* vbytes
        if not self.pos_endian_known:
            end_attr = getattr(pos_ba, "endian", "big")
            is_big = ((end_attr() if callable(end_attr) else end_attr) == "big")
            self.pos_tail_mask = _tail_byte_mask(self.num_pos, is_big)
            memset(self.pos_valid_mask, 0, self.Wp_eff * sizeof(uint64_t))
            if self.pos_bytes > 0:
                vbytes = <uint8_t*>self.pos_valid_mask
                memset(vbytes, 0xFF, self.pos_bytes)
                vbytes[self.pos_bytes - 1] = self.pos_tail_mask
            self.pos_endian_known = True
        _unpack_bitarray_u64(pos_ba, dst_pos, self.Wp_eff, self.pos_bytes, self.pos_tail_mask)
        if not self.neg_endian_known and self.Wn > 0:
            end_attr = getattr(neg_ba, "endian", "big")
            is_big = ((end_attr() if callable(end_attr) else end_attr) == "big")
            self.neg_tail_mask = _tail_byte_mask(self.num_neg, is_big)
            self.neg_endian_known = True
        _unpack_bitarray_u64(neg_ba, dst_neg, self.Wn_eff, self.neg_bytes, self.neg_tail_mask)

    cdef void _ensure_del_cap(self, Py_ssize_t needed) except *:
        cdef Py_ssize_t new_cap
        cdef int32_t* p
        if needed <= self.cap_del:
            return
        new_cap = self.cap_del * 2
        while new_cap < needed:
            new_cap *= 2
        p = <int32_t*>realloc(self.del_wids, new_cap * sizeof(int32_t))
        if p == NULL:
            raise MemoryError()
        self.del_wids = p
        self.cap_del = new_cap

    cpdef tuple check(self, int prog_size, object pos_covered, object neg_covered, int tp, int fp):
        cdef int max_seen = self.max_size_seen
        cdef Py_ssize_t n_del = 0, i, thresh
        cdef int size1, slack, slack_b, lim_s, lo_s, fp_hi, fp_lo, fp1, dfp, min_tp, max_tp
        cdef int bw, max_bw, bit
        cdef uint64_t word_bits
        cdef bint dominated = False
        cdef _DomQueryCtx q
        cdef _DomSizeGrp* grp
        cdef _DomSubBkt* sub
        cdef list local_delete

        if self.n_live_total == 0 or max_seen < 0:
            self.last_pos_obj = None
            self.last_neg_obj = None
            return (False, ())

        self._unpack_pair(pos_covered, neg_covered, self.q_pos, self.q_neg)
        if self.n_live_total > self.cap_del:
            self._ensure_del_cap(self.n_live_total)

        q.tp_bits = self.tp_bits
        q.use_pbar = (tp > self.half_pos)
        q.exact_from_sigs = (self.Wp <= 1 and self.Wn <= 1)
        q.nz_ready = False
        q.q_psig = 0; q.q_pbar = 0; q.q_nsig = 0
        q.Wp_eff = self.Wp_eff
        q.Wn_eff = self.Wn_eff
        q.pos_arena = self.pos_arena
        q.neg_arena = self.neg_arena
        q.p_nz_idx = self.p_nz_idx; q.p_nz_mask = self.p_nz_mask
        q.p_nz_pop = self.p_nz_pop; q.p_nz_rem = self.p_nz_rem
        q.n_nz_idx = self.n_nz_idx; q.n_nz_mask = self.n_nz_mask
        q.n_nz_pop = self.n_nz_pop; q.n_nz_rem = self.n_nz_rem
        q.kp = 0; q.kn = 0

        with nogil:
            q.kp = _dom_pos_sigs_and_nz(
                self.q_pos, self.pos_valid_mask, self.Wp, &q.q_psig, &q.q_pbar, q.p_nz_idx, q.p_nz_mask
            )
            if fp > 0:
                q.kn = _dom_neg_sig_and_nz(self.q_neg, self.Wn, &q.q_nsig, q.n_nz_idx, q.n_nz_mask)

            lim_s = prog_size if prog_size <= max_seen else max_seen
            # Pass 1: size1 <= prog_size, fp1 descending from fp + slack down to 0
            for size1 in range(0, lim_s + 1):
                grp = &self.groups[size1]
                if grp.max_fp_seen < 0:
                    continue
                slack = prog_size - size1
                fp_hi = fp + slack
                if fp_hi > grp.max_fp_seen:
                    fp_hi = grp.max_fp_seen
                bw = fp_hi >> 6
                while bw >= 0:
                    word_bits = grp.active_fp_bits[bw]
                    if bw == (fp_hi >> 6) and (fp_hi & 63) < 63:
                        word_bits &= ((<uint64_t>1) << ((fp_hi & 63) + 1)) - 1
                    while word_bits != 0:
                        bit = 63 - __builtin_clzll(word_bits)
                        fp1 = (bw << 6) + bit
                        word_bits ^= (<uint64_t>1) << bit
                        dfp = fp1 - fp if fp1 > fp else 0
                        min_tp = tp - (slack - dfp)
                        if grp.max_tp_by_fp[fp1] < min_tp:
                            continue
                        sub = &grp.fp_bkts[fp1]
                        if sub.n_blocks >= 4:
                            thresh = (sub.n_sorted_blocks >> 1) + 1
                            if thresh < 4:
                                thresh = 4
                            if sub.n_blocks - sub.n_sorted_blocks >= thresh:
                                _dom_sort_sub_nogil(
                                    sub, fp1, q.tp_bits, grp.max_tp_by_fp, grp.min_tp_by_fp, self.wid_loc, self.sort_buf
                                )
                                if grp.max_tp_by_fp[fp1] < min_tp:
                                    continue
                        dominated = _dom_sub_pass1(&q, sub, min_tp, slack, fp1)
                        if dominated:
                            break
                    if dominated:
                        break
                    bw -= 1
                if dominated:
                    break

            # Pass 2: size1 >= prog_size, fp1 >= max(0, fp - slack_b)
            if not dominated:
                lo_s = prog_size if prog_size >= 0 else 0
                for size1 in range(lo_s, max_seen + 1):
                    grp = &self.groups[size1]
                    if grp.max_fp_seen < 0:
                        continue
                    slack_b = size1 - prog_size
                    fp_lo = fp - slack_b
                    if fp_lo < 0:
                        fp_lo = 0
                    if fp_lo > grp.max_fp_seen:
                        continue
                    max_bw = grp.max_fp_seen >> 6
                    for bw in range(fp_lo >> 6, max_bw + 1):
                        word_bits = grp.active_fp_bits[bw]
                        if bw == (fp_lo >> 6) and (fp_lo & 63) > 0:
                            word_bits &= (~(<uint64_t>0)) << (fp_lo & 63)
                        while word_bits != 0:
                            bit = __builtin_ctzll(word_bits)
                            fp1 = (bw << 6) + bit
                            word_bits &= word_bits - 1
                            dfp = fp - fp1 if fp > fp1 else 0
                            max_tp = tp + (slack_b - dfp)
                            if max_tp < 0 or grp.min_tp_by_fp[fp1] > max_tp:
                                continue
                            sub = &grp.fp_bkts[fp1]
                            if sub.n_blocks >= 4:
                                thresh = (sub.n_sorted_blocks >> 1) + 1
                                if thresh < 4:
                                    thresh = 4
                                if sub.n_blocks - sub.n_sorted_blocks >= thresh:
                                    _dom_sort_sub_nogil(
                                        sub, fp1, q.tp_bits, grp.max_tp_by_fp, grp.min_tp_by_fp, self.wid_loc, self.sort_buf
                                    )
                                    if grp.min_tp_by_fp[fp1] > max_tp:
                                        continue
                            _dom_sub_pass2(&q, sub, max_tp, slack_b, self.del_wids, &n_del)

        if dominated:
            self.last_pos_obj = None
            self.last_neg_obj = None
            return (True, ())
        if isinstance(pos_covered, frozenbitarray) and isinstance(neg_covered, frozenbitarray):
            self.last_pos_obj = pos_covered
            self.last_neg_obj = neg_covered
            self.last_psig = q.q_psig
            self.last_pbar = q.q_pbar
            self.last_nsig = q.q_nsig
        else:
            self.last_pos_obj = None
            self.last_neg_obj = None
        if n_del == 0:
            return (False, ())
        local_delete = []
        for i in range(n_del):
            local_delete.append(self.wid_to_hash[self.del_wids[i]])
        return (False, local_delete)

    cpdef void add_prog(self, object prog_hash, int prog_size, object pos_covered, object neg_covered, int tp, int fp):
        cdef int32_t wid
        cdef Py_ssize_t bi, new_bcap
        cdef int slot, b, k
        cdef bint need_new_block, have_sigs
        cdef uint64_t bit_j, bits, psig = 0, pbar = 0, nsig = 0
        cdef uint64_t* dst_pos
        cdef uint64_t* dst_neg
        cdef _DomSizeGrp* grp
        cdef _DomSubBkt* sub
        cdef _DomHotBlock64* blk
        cdef _DomColdMeta64* mt
        cdef _DomHotBlock64* nblks
        cdef _DomColdMeta64* nmeta

        if prog_size < 0 or fp < 0:
            return

        if prog_hash in self.hash_to_info:
            self.remove_prog(prog_hash)

        if prog_size >= self.max_size_cap:
            self._ensure_size_cap(prog_size)
        grp = &self.groups[prog_size]
        if fp >= grp.fp_cap:
            _dom_grp_ensure_fp(grp, fp)

        sub = &grp.fp_bkts[fp]
        need_new_block = (sub.n_blocks == sub.n_sorted_blocks or sub.blocks[sub.n_blocks - 1].n_slots == 64)
        if need_new_block and sub.n_blocks == sub.cap_blocks:
            new_bcap = 2 if sub.cap_blocks == 0 else sub.cap_blocks * 2
            nblks = <_DomHotBlock64*>realloc(sub.blocks, new_bcap * sizeof(_DomHotBlock64))
            if nblks == NULL:
                raise MemoryError()
            sub.blocks = nblks
            nmeta = <_DomColdMeta64*>realloc(sub.meta, new_bcap * sizeof(_DomColdMeta64))
            if nmeta == NULL:
                raise MemoryError()
            sub.meta = nmeta
            sub.cap_blocks = new_bcap

        if self.n_free_wids > 0:
            wid = self.free_wids[self.n_free_wids - 1]
        else:
            self._ensure_wid_cap()
            wid = <int32_t>self.n_wids
        dst_pos = self.pos_arena + (<Py_ssize_t>wid) * self.Wp_eff
        dst_neg = self.neg_arena + (<Py_ssize_t>wid) * self.Wn_eff
        if pos_covered is self.last_pos_obj and neg_covered is self.last_neg_obj:
            memcpy(dst_pos, self.q_pos, self.Wp_eff * sizeof(uint64_t))
            memcpy(dst_neg, self.q_neg, self.Wn_eff * sizeof(uint64_t))
            psig = self.last_psig
            pbar = self.last_pbar
            nsig = self.last_nsig
            have_sigs = True
        else:
            self._unpack_pair(pos_covered, neg_covered, dst_pos, dst_neg)
            have_sigs = False
        self.last_pos_obj = None
        self.last_neg_obj = None

        if self.n_free_wids > 0:
            self.n_free_wids -= 1
            self.wid_to_hash[wid] = prog_hash
        else:
            self.wid_to_hash.append(prog_hash)
            self.n_wids = wid + 1
        self.hash_to_info[prog_hash] = (wid, prog_size, fp)
        self.n_live_total += 1
        if prog_size > self.max_size_seen:
            self.max_size_seen = prog_size
        if fp > grp.max_fp_seen:
            grp.max_fp_seen = fp

        if need_new_block:
            bi = sub.n_blocks
            blk = &sub.blocks[bi]; mt = &sub.meta[bi]
            memset(blk, 0, sizeof(_DomHotBlock64))
            blk.max_tp = -1
            blk.min_tp = 0x7FFFFFFF
            sub.n_blocks = bi + 1
        else:
            bi = sub.n_blocks - 1
            blk = &sub.blocks[bi]; mt = &sub.meta[bi]

        slot = blk.n_slots
        self.wid_loc[wid] = ((<int32_t>bi) << 6) | slot

        with nogil:
            if not have_sigs:
                _dom_pos_sigs_and_nz(
                    dst_pos, self.pos_valid_mask, self.Wp, &psig, &pbar, self.p_nz_idx, self.p_nz_mask
                )
                if fp > 0:
                    _dom_neg_sig_and_nz(dst_neg, self.Wn, &nsig, self.n_nz_idx, self.n_nz_mask)

            bit_j = (<uint64_t>1) << slot
            blk.n_slots = slot + 1
            blk.live_mask |= bit_j
            if tp > blk.max_tp:
                blk.max_tp = tp
            if tp < blk.min_tp:
                blk.min_tp = tp
            mt.tp[slot] = tp; mt.wid[slot] = wid
            mt.psig[slot] = psig; mt.pbar[slot] = pbar; mt.nsig[slot] = nsig

            k = 0
            while (tp >> k) != 0 and k < self.tp_bits:
                if (tp >> k) & 1:
                    blk.tp_slice[k] |= bit_j
                k += 1

            bits = psig
            while bits != 0:
                b = __builtin_ctzll(bits); bits &= bits - 1
                blk.psig_slice[b] |= bit_j

            bits = pbar
            while bits != 0:
                b = __builtin_ctzll(bits); bits &= bits - 1
                blk.pbar_slice[b] |= bit_j

            bits = nsig
            while bits != 0:
                b = __builtin_ctzll(bits); bits &= bits - 1
                blk.nsig_slice[b] |= bit_j

            if tp > grp.max_tp_by_fp[fp]:
                grp.max_tp_by_fp[fp] = tp
            if tp < grp.min_tp_by_fp[fp]:
                grp.min_tp_by_fp[fp] = tp
            sub.n_live += 1
            grp.active_fp_bits[fp >> 6] |= (<uint64_t>1) << (fp & 63)

    cpdef void remove_prog(self, object prog_hash):
        cdef tuple info = self.hash_to_info.pop(prog_hash, None)
        cdef int32_t wid, loc
        cdef int size1, fp1, slot, s, w
        cdef Py_ssize_t bi, last_bi, penult, j
        cdef uint64_t m
        cdef _DomSizeGrp* grp
        cdef _DomSubBkt* sub
        cdef _DomHotBlock64* blk
        if info is None:
            return
        wid = <int32_t>info[0]
        loc = self.wid_loc[wid]
        if loc < 0:
            return
        self.wid_loc[wid] = -1
        self.wid_to_hash[wid] = None
        self.free_wids[self.n_free_wids] = wid
        self.n_free_wids += 1
        self.n_live_total -= 1
        size1 = <int>info[1]; fp1 = <int>info[2]
        bi = loc >> 6; slot = loc & 63

        grp = &self.groups[size1]
        sub = &grp.fp_bkts[fp1]
        blk = &sub.blocks[bi]
        blk.live_mask &= ~((<uint64_t>1) << slot)
        sub.n_live -= 1

        if sub.n_live == 0:
            sub.n_blocks = 0
            sub.n_sorted_blocks = 0
            grp.max_tp_by_fp[fp1] = -1
            grp.min_tp_by_fp[fp1] = 0x7FFFFFFF
            grp.active_fp_bits[fp1 >> 6] &= ~((<uint64_t>1) << (fp1 & 63))
            if fp1 == grp.max_fp_seen:
                w = fp1 >> 6
                while w >= 0 and grp.active_fp_bits[w] == 0:
                    w -= 1
                grp.max_fp_seen = -1 if w < 0 else ((w << 6) + (63 - __builtin_clzll(grp.active_fp_bits[w])))
            return

        if blk.live_mask == 0:
            if bi < sub.n_sorted_blocks:
                for j in range(bi, sub.n_blocks - 1):
                    sub.blocks[j] = sub.blocks[j + 1]
                    sub.meta[j] = sub.meta[j + 1]
                    m = sub.blocks[j].live_mask
                    while m != 0:
                        s = __builtin_ctzll(m); m &= m - 1
                        self.wid_loc[sub.meta[j].wid[s]] = ((<int32_t>j) << 6) | s
                sub.n_sorted_blocks -= 1
                sub.n_blocks -= 1
            else:
                last_bi = sub.n_blocks - 1
                if bi < last_bi:
                    penult = last_bi - 1
                    if bi < penult:
                        sub.blocks[bi] = sub.blocks[penult]
                        sub.meta[bi] = sub.meta[penult]
                        m = sub.blocks[bi].live_mask
                        while m != 0:
                            s = __builtin_ctzll(m); m &= m - 1
                            self.wid_loc[sub.meta[bi].wid[s]] = ((<int32_t>bi) << 6) | s
                    sub.blocks[penult] = sub.blocks[last_bi]
                    sub.meta[penult] = sub.meta[last_bi]
                    m = sub.blocks[penult].live_mask
                    while m != 0:
                        s = __builtin_ctzll(m); m &= m - 1
                        self.wid_loc[sub.meta[penult].wid[s]] = ((<int32_t>penult) << 6) | s
                sub.n_blocks = last_bi
