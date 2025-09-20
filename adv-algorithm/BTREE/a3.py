
'''
A3
33809054
Lap Chu
 '''
from __future__ import annotations
import sys
import math
from typing import List, Optional, Tuple

_PRIME_WITNESSES = (2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37)

def is_prime(n: int) -> bool:
    if n < 2:
        return False
    for p in (2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37):
        if n % p == 0:
            return n == p
    d, s = n - 1, 0
    while (d & 1) == 0:
        d >>= 1
        s += 1
    for a in _PRIME_WITNESSES:
        if a >= n:
            continue
        x = pow(a, d, n)
        if x == 1 or x == n - 1:
            continue
        for _ in range(s - 1):
            x = (x * x) % n
            if x == n - 1:
                break
        else:
            return False
    return True


# ---------- B-Tree Node ---------- #
class BTreeNode:
    __slots__ = ("keys", "children", "leaf", "subtree_size", "_t")

    def __init__(self, leaf: bool, t: int) -> None:
        self.keys: List[int] = []
        self.children: List["BTreeNode"] = []
        self.leaf: bool = leaf
        self.subtree_size: int = 0      
        self._t = t

    def _recompute_size(self) -> None:
        if self.leaf:
            self.subtree_size = len(self.keys)
        else:
            self.subtree_size = len(self.keys) + sum(c.subtree_size for c in self.children)

    def _find_index(self, key: int) -> int:
        def recurse(lo: int, hi: int) -> int:
            if lo >= hi:
                return lo
            mid = lo + ((hi - lo) >> 1)
            if self.keys[mid] < key:
                return recurse(mid + 1, hi)
            else:
                return recurse(lo, mid)
        return recurse(0, len(self.keys))

    # def _find_index(self, key: int) -> int:
    #     left, right = 0, len(self.keys)
    #     while left < right:
    #         mid = (left + right) // 2
    #         if self.keys[mid] < key:
    #             left = mid + 1
    #         else:
    #             right = mid
    #     return left

    
    def split_child(self, i: int) -> None:
        """
        SPLIT THE FULL CHILDREN LIST INTO 2
        AND MOVE THE MIDDLE NUMBER TO THE TOP
        CREATE A NEW_RIGHT NODE AT CHILDREN I+1
        """
        t = self._t
        y = self.children[i]             
        z = BTreeNode(y.leaf, t)
        mid = y.keys[t-1]  
        z.keys = y.keys[t:]              
        y.keys = y.keys[:t-1]
        if not y.leaf:
            z.children = y.children[t:]
            y.children = y.children[:t]
        self.keys.insert(i, mid)
        self.children.insert(i + 1, z)
        y._recompute_size()
        z._recompute_size()
        self._recompute_size()

    def insert_non_full(self, key: int) -> None:
        idx = self._find_index(key)
        if self.leaf:
            if idx < len(self.keys) and self.keys[idx] == key:
                return                    
            self.keys.insert(idx, key)
            self.subtree_size += 1
        else:
            if idx < len(self.keys) and self.keys[idx] == key:
                return
            child = self.children[idx]
            if len(child.keys) == (self._t << 1) - 1:
                self.split_child(idx)
                if key > self.keys[idx]:
                    idx += 1
            self.children[idx].insert_non_full(key)
            self._recompute_size()

    def delete(self, key: int) -> None:
        t = self._t
        idx = self._find_index(key)

        # 1) current 
        if idx < len(self.keys) and self.keys[idx] == key:
            if self.leaf:
                # --- Case 1：AT LEAVE，and > t-1 element ---
                self.keys.pop(idx)
            else:
                # --- Case 2 ---
                left = self.children[idx]
                right = self.children[idx + 1]
                if len(left.keys) >= t:
                    # 2a：swap with left
                    pred = left._max()
                    self.keys[idx] = pred
                    left.delete(pred)
                elif len(right.keys) >= t:
                    # 2b：swap with right
                    succ = right._min()
                    self.keys[idx] = succ
                    right.delete(succ)
                else:
                    # 2c：merge together + key
                    self._merge_children(idx)
                    left.delete(key)      # key at left
        else:
            # key not on current node； no leaf
            if self.leaf:
                return
            # --- make sure children  ≥ t elements ( Case 3) ---
            child = self.children[idx]
            if len(child.keys) == t - 1:
                # borrow element 
                if idx > 0 and len(self.children[idx - 1].keys) >= t:
                    self._borrow_from_prev(idx)
                elif idx < len(self.children) - 1 and len(self.children[idx + 1].keys) >= t:
                    self._borrow_from_next(idx)
                else:
                    # merge together
                    if idx < len(self.children) - 1:  # right
                        self._merge_children(idx)
                    else:  # left
                        self._merge_children(idx - 1)
                        child = self.children[idx - 1]
            # delete children
            self.children[self._find_index_child(key)].delete(key)

        self._recompute_size()

    # ----- get node keys[0] ----- #
    def _min(self) -> int:
        node = self
        while not node.leaf:
            node = node.children[0]
        return node.keys[0]

    def _max(self) -> int:
        node = self
        while not node.leaf:
            node = node.children[-1]
        return node.keys[-1]

    # ----- merge together ----- #
    def _borrow_from_prev(self, idx: int) -> None:
        child, sibling = self.children[idx], self.children[idx-1]
        child.keys.insert(0, self.keys[idx-1])
        if not sibling.leaf:
            child.children.insert(0, sibling.children.pop())
        self.keys[idx-1] = sibling.keys.pop()
        sibling._recompute_size()
        child._recompute_size()

    def _borrow_from_next(self, idx: int) -> None:
        child, sibling = self.children[idx], self.children[idx+1]
        child.keys.append(self.keys[idx])
        if not sibling.leaf:
            child.children.append(sibling.children.pop(0))
        self.keys[idx] = sibling.keys.pop(0)
        sibling._recompute_size()
        child._recompute_size()

    def _merge_children(self, idx: int) -> None:
        child = self.children[idx]
        sibling = self.children[idx + 1]
        child.keys.append(self.keys.pop(idx))
        child.keys.extend(sibling.keys)
        if not child.leaf:
            child.children.extend(sibling.children)
        self.children.pop(idx + 1)
        child._recompute_size()

    def _rank(self, key: int) -> Tuple[int, bool]:
        """return (< key number, do we find key)"""
        cnt = 0
        i = 0
        # 1、add up all < key numbers 
        for i in range(len(self.keys)):
            if key <= self.keys[i]:
                break
            if not self.leaf:
                cnt += self.children[i].subtree_size
            cnt += 1
        else:
            i = len(self.keys)
        
        # 2、if current node have key
        if i < len(self.keys) and self.keys[i] == key:
            if not self.leaf:
                cnt += self.children[i].subtree_size
            return cnt, True
        # 3、cant find
        if self.leaf:
            return cnt, False
        # 4、keep going i children to check
        less, found = self.children[i]._rank(key)
        return cnt + less, found

    def _select(self, k: int) -> Optional[int]:
        """return k smallest number start from 1"""
        if k <= 0 or k > self.subtree_size:
            return None
        if self.leaf:
            return self.keys[k-1]
        i = 0
        for i in range(len(self.children)):
            left_size = self.children[i].subtree_size
            # check i tree
            if k <= left_size:
                return self.children[i]._select(k)
            k -= left_size
            # check [i] key
            if k == 1:
                return self.keys[i]
            k = k - 1  

    def _keys_in_range(self, x: int, y: int, res: List[int], primes=False) -> None:
        i = 0
        while i < len(self.keys) and self.keys[i] < x:
            if not self.leaf:
                self.children[i]._keys_in_range(x, y, res, primes)
            i += 1
        if not self.leaf and i < len(self.children):
            self.children[i]._keys_in_range(x, y, res, primes)
        for i in range(i, len(self.keys)):
            if self.keys[i] > y:
                break
            # x <= self.keys[i] <= y
            if self.keys[i] >= x: 
                if not primes or is_prime(self.keys[i]):
                    res.append(self.keys[i])
            if not self.leaf:
                self.children[i + 1]._keys_in_range(x, y, res, primes)

    def _find_index_child(self, key: int) -> int:
        return self._find_index(key)


# ---------- B-Tree ---------- #
class BTree:
    def __init__(self, t: int):
        if t < 2:
            raise ValueError("t must ≥ 2")
        self.t = t
        self.root = BTreeNode(True, t)

    # ---- operation method ---- #
    def insert(self, key: int) -> None:
        r = self.root
        if len(r.keys) == (self.t << 1) - 1: 
            s = BTreeNode(False, self.t)
            self.root = s
            s.children.append(r)
            s.split_child(0)
            s.insert_non_full(key)
        else:
            r.insert_non_full(key)

    def select(self, k: int) -> int:
        val = self.root._select(k)
        return val if val is not None else -1

    def rank(self, key: int) -> int:
        less, found = self.root._rank(key)
        return less + 1 if found else -1

    def keys_in_range(self, x: int, y: int, primes=False) -> List[int]:
        res: List[int] = []
        if x > y:
            return res
        self.root._keys_in_range(x, y, res, primes)
        return res

    def delete(self, key: int) -> None:
        if not self.root:
            return
        self.root.delete(key)
        if len(self.root.keys) == 0 and not self.root.leaf: 
            self.root = self.root.children[0]


# -------------------- #
def main(argv: List[str]) -> None:
    if len(argv) != 5:
        print("Usage: python a3.py <t> <keystoinsert.txt> <keystodelete.txt> <commands.txt>")
        return
    t = int(argv[1])  
    tree = BTree(t)

    # --- insert --- #
    with open(argv[2], "r") as f_insert:
        for line in f_insert:
            line = line.strip()
            if line:
                for num in line.split():
                    tree.insert(int(num))

    # --- delete --- #
    with open(argv[3], "r") as f_delete:
        for line in f_delete:
            line = line.strip()
            if line:
                for num in line.split():
                    tree.delete(int(num))

    # --- cmd --- #
    out_lines: List[str] = []
    with open(argv[4], "r") as f_cmd:
        for cmd in f_cmd:
            parts = cmd.strip().split()
            if not parts:
                continue
            if parts[0] == "select":
                k = int(parts[1])
                out_lines.append(str(tree.select(k)))
            elif parts[0] == "rank":
                x = int(parts[1])
                out_lines.append(str(tree.rank(x)))
            elif parts[0] == "keysInRange":
                x, y = map(int, parts[1:3])
                ans = tree.keys_in_range(x, y)
                out_lines.append(" ".join(map(str, ans)) if ans else "-1")
            elif parts[0] == "primesInRange":
                x, y = map(int, parts[1:3])
                ans = tree.keys_in_range(x, y, primes=True)
                out_lines.append(" ".join(map(str, ans)) if ans else "-1")
            else:
                out_lines.append("-1")  

    with open("output_a3.txt", "w") as fout:
        fout.write("\n".join(out_lines))

if __name__ == "__main__":
    main(sys.argv)
