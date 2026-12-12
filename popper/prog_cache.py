from bitarray import frozenbitarray
from bitarray.util import ones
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


class ProgCache:
    """Encapsulates program positive-coverage and inconsistency caches."""

    __slots__ = (
        "max_vars",
        "num_pos",
        "empty_pos",
        "all_pos",
        "store_bitarrays",
        "_map",
        "_pool_map",
        "_pool_list",
        "_last_prog",
        "_last_prog_hash",
        "_last_pos",
        "_last_hash30",
    )

    def __init__(
        self,
        max_vars: int,
        num_pos: int,
        empty_pos: frozenbitarray,
        store_bitarrays: bool = True,
    ):
        assert 0 <= num_pos < _TP_MASK30, f"num_pos={num_pos} exceeds 30-bit ProgCache limit"
        self.max_vars = max_vars
        self.num_pos = num_pos
        self.empty_pos = empty_pos
        self.all_pos = frozenbitarray(ones(num_pos))
        self.store_bitarrays = store_bitarrays

        self._map = Int64toInt64Map()
        self._pool_map: dict[frozenbitarray, int] = {}
        self._pool_list: list[frozenbitarray] = []
        self._last_prog = None
        self._last_prog_hash: int = 0
        self._last_pos: frozenbitarray | None = None
        self._last_hash30: int = 0

    def _hash(self, prog) -> int:
        if prog is self._last_prog:
            return self._last_prog_hash
        h = canonicalise_prog_hash(prog, self.max_vars)
        if type(prog) is frozenset or type(prog) is tuple:
            self._last_prog = prog
            self._last_prog_hash = h
        return h

    def _decode_pos(self, val: int) -> frozenbitarray | None:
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

    def get_pos(self, prog) -> frozenbitarray | None:
        return self._decode_pos(self._map.get(self._hash(prog), 0))

    def get_pos_and_inc(self, prog) -> tuple[frozenbitarray | None, bool | None]:
        val = self._map.get(self._hash(prog), 0)
        inc = val & _INC_MASK
        return self._decode_pos(val), (None if inc == 0 else inc == _INC_TRUE)

    def set_pos(self, prog, pos_covered: frozenbitarray) -> frozenbitarray:
        h = self._hash(prog)
        prev = self._map.get(h, 0)
        tp = pos_covered.count(1)
        if tp == 0:
            self._map[h] = (prev & _INC_MASK) | (1 << _TP_SHIFT)
            return self.empty_pos
        if tp == self.num_pos:
            self._map[h] = (prev & _INC_MASK) | ((tp + 1) << _TP_SHIFT)
            return self.all_pos

        if not self.store_bitarrays:
            h30 = hash(pos_covered) & _PAYLOAD_MASK30
            self._last_pos = pos_covered
            self._last_hash30 = h30
            self._map[h] = (prev & _INC_MASK) | ((tp + 1) << _TP_SHIFT) | (h30 << _PAYLOAD_SHIFT)
            return pos_covered

        idx = self._pool_map.get(pos_covered)
        if idx is not None:
            canon_pos = self._pool_list[idx]
        else:
            idx = len(self._pool_list)
            self._pool_map[pos_covered] = idx
            self._pool_list.append(pos_covered)
            canon_pos = pos_covered

        self._map[h] = (prev & _INC_MASK) | ((tp + 1) << _TP_SHIFT) | _IS_POOLED_BIT | (idx << _PAYLOAD_SHIFT)
        return canon_pos

    def get_tp(self, prog) -> int:
        val = self._map.get(self._hash(prog), 0)
        return ((val >> _TP_SHIFT) & _TP_MASK30) - 1

    def get_inc(self, prog) -> bool | None:
        inc = self._map.get(self._hash(prog), 0) & _INC_MASK
        if inc == 0:
            return None
        return inc == _INC_TRUE

    def set_inc(self, prog, inconsistent: bool) -> None:
        h = self._hash(prog)
        prev = self._map.get(h, 0)
        inc_bits = _INC_TRUE if inconsistent else _INC_FALSE
        self._map[h] = (prev & ~_INC_MASK) | inc_bits

    def may_share_pos(self, subprog, full_pos: frozenbitarray, full_tp: int) -> bool:
        """Return False only when subprog is cached with coverage different from full_pos.

        In pooled mode, full_pos must be the canonical mask returned by get_pos/set_pos.
        """
        val = self._map.get(self._hash(subprog), 0)
        tp_plus_1 = (val >> _TP_SHIFT) & _TP_MASK30
        if tp_plus_1 == 0:
            return True
        sub_tp = tp_plus_1 - 1
        if sub_tp != full_tp:
            return False
        if sub_tp == 0 or sub_tp == self.num_pos:
            return True
        payload = (val >> _PAYLOAD_SHIFT) & _PAYLOAD_MASK30
        if val & _IS_POOLED_BIT:
            return self._pool_list[payload] is full_pos
        full_h30 = self._last_hash30 if full_pos is self._last_pos else (hash(full_pos) & _PAYLOAD_MASK30)
        return full_h30 == payload
