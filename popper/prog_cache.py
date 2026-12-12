from bitarray import frozenbitarray
from bitarray.util import ones, zeros
from cykhash import Int64toInt64Map

from .util import canonicalise_prog_hash

# 63-bit packed value layout (0 = missing):
#   Bits 0..1  (2 bits) : inc_state (0 = unknown, 1 = False, 2 = True)
#   Bits 2..31 (30 bits): tp + 1    (0 = pos coverage unknown)
#   Bit  32    (1 bit)  : is_pooled (1 = bits 33..62 hold pool_idx; 0 = cov_hash30)
#   Bits 33..62(30 bits): pool_idx or (hash(pos_covered) & 0x3FFFFFFF)
_INC_MASK = 0x3
_INC_FALSE = 1
_INC_TRUE = 2
_TP_SHIFT = 2
_TP_MASK30 = 0x3FFFFFFF
_IS_POOLED_BIT = 1 << 32
_PAYLOAD_SHIFT = 33
_PAYLOAD_MASK30 = 0x3FFFFFFF

_POOL_BUDGET_BYTES = 64 * 1024 * 1024


class ProgCache:
    """Encapsulates program positive-coverage and inconsistency caches."""

    __slots__ = (
        "settings",
        "state",
        "max_vars",
        "num_pos",
        "empty_pos",
        "all_pos",
        "store_bitarrays",
        "_max_pool",
        "_map",
        "_pool_map",
        "_pool_list",
    )

    def __init__(
        self,
        settings,
        state,
        num_pos: int,
        empty_pos: frozenbitarray | None = None,
        store_bitarrays: bool = True,
    ):
        self.settings = settings
        self.state = state
        self.max_vars = settings.max_vars
        self.num_pos = num_pos
        self.empty_pos = empty_pos if empty_pos is not None else frozenbitarray(zeros(num_pos))
        self.all_pos = frozenbitarray(ones(num_pos))
        self.store_bitarrays = store_bitarrays

        if store_bitarrays:
            bytes_per_ba = (num_pos // 8) + 280
            self._max_pool = min(_PAYLOAD_MASK30 + 1, _POOL_BUDGET_BYTES // bytes_per_ba)
        else:
            self._max_pool = 0

        self._map = Int64toInt64Map()
        self._pool_map: dict[frozenbitarray, int] = {}
        self._pool_list: list[frozenbitarray] = []

    def get_pos(self, prog) -> frozenbitarray | None:
        val = self._map.get(canonicalise_prog_hash(prog, self.max_vars), 0)
        tp_plus_1 = (val >> _TP_SHIFT) & _TP_MASK30
        if tp_plus_1 == 0:
            return None
        tp = tp_plus_1 - 1
        if tp == 0:
            return self.empty_pos
        if tp == self.num_pos:
            return self.all_pos
        if not (val & _IS_POOLED_BIT):
            return None
        return self._pool_list[(val >> _PAYLOAD_SHIFT) & _PAYLOAD_MASK30]

    def set_pos(self, prog, pos_covered: frozenbitarray) -> frozenbitarray:
        h = canonicalise_prog_hash(prog, self.max_vars)
        prev = self._map.get(h, 0)
        tp = pos_covered.count(1)
        if tp == 0:
            self._map[h] = (prev & _INC_MASK) | (1 << _TP_SHIFT)
            return self.empty_pos
        if tp == self.num_pos:
            self._map[h] = (prev & _INC_MASK) | ((tp + 1) << _TP_SHIFT)
            return self.all_pos

        if not self.store_bitarrays:
            hi_bits = (hash(pos_covered) & _PAYLOAD_MASK30) << _PAYLOAD_SHIFT
            self._map[h] = (prev & _INC_MASK) | ((tp + 1) << _TP_SHIFT) | hi_bits
            return pos_covered

        idx = self._pool_map.get(pos_covered)
        if idx is not None:
            canon_pos = self._pool_list[idx]
            hi_bits = _IS_POOLED_BIT | (idx << _PAYLOAD_SHIFT)
        elif len(self._pool_list) < self._max_pool:
            idx = len(self._pool_list)
            self._pool_map[pos_covered] = idx
            self._pool_list.append(pos_covered)
            canon_pos = pos_covered
            hi_bits = _IS_POOLED_BIT | (idx << _PAYLOAD_SHIFT)
        else:
            canon_pos = pos_covered
            hi_bits = (hash(pos_covered) & _PAYLOAD_MASK30) << _PAYLOAD_SHIFT

        self._map[h] = (prev & _INC_MASK) | ((tp + 1) << _TP_SHIFT) | hi_bits
        return canon_pos

    def get_tp(self, prog) -> int:
        val = self._map.get(canonicalise_prog_hash(prog, self.max_vars), 0)
        return ((val >> _TP_SHIFT) & _TP_MASK30) - 1

    def get_inc(self, prog) -> bool | None:
        inc = self._map.get(canonicalise_prog_hash(prog, self.max_vars), 0) & _INC_MASK
        if inc == 0:
            return None
        return inc == _INC_TRUE

    def set_inc(self, prog, inconsistent: bool) -> None:
        h = canonicalise_prog_hash(prog, self.max_vars)
        prev = self._map.get(h, 0)
        inc_bits = _INC_TRUE if inconsistent else _INC_FALSE
        self._map[h] = (prev & ~_INC_MASK) | inc_bits

    def same_pos_as(self, subprog, full_pos: frozenbitarray, full_tp: int) -> bool:
        val = self._map.get(canonicalise_prog_hash(subprog, self.max_vars), 0)
        tp_plus_1 = (val >> _TP_SHIFT) & _TP_MASK30
        if tp_plus_1 == 0:
            return True
        sub_tp = tp_plus_1 - 1
        if full_tp >= 0:
            if sub_tp != full_tp:
                return False
        elif sub_tp != full_pos.count(1):
            return False
        if sub_tp == 0 or sub_tp == self.num_pos:
            return True
        payload = (val >> _PAYLOAD_SHIFT) & _PAYLOAD_MASK30
        if val & _IS_POOLED_BIT:
            sub_pos = self._pool_list[payload]
            return sub_pos is full_pos or sub_pos == full_pos
        return (hash(full_pos) & _PAYLOAD_MASK30) == payload
