# code written by Andreas Niskanen (andreas.niskanen@helsinki.fi)
from pysat.formula import WCNF
from pysat.examples.rc2 import RC2Stratified
from pysat.card import *

def exact_maxsat_solve(hard_clauses, soft_clauses, weights):
    wcnf = WCNF()
    for clause in hard_clauses:
        wcnf.append(clause)
    for clause, w in zip(soft_clauses, weights):
        if w == 0:
            continue
        wcnf.append(clause, weight=w)

    rc2 = RC2Stratified(wcnf, solver='g3', adapt=True, exhaust=True, blo='div', incr=False, minz=True, trim=0)
    model = rc2.compute()
    if model is not None:
        return rc2.cost, model
    return float("inf"), None