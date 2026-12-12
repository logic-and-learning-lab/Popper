# cython: language_level=3, boundscheck=False, wraparound=False, cdivision=True
from libc.stdint cimport uint64_t, int32_t, uint8_t
from libc.stdlib cimport malloc, calloc, free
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
