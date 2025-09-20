#!/usr/bin/env python3

import sys
#33809054 Lap CHU


# suffix tree build
#O(1) for each node which O(n) linear time to build the suffix tree 
class EdgeLabel:
    def __init__(self, start_index, end_index=None):
        self.start = start_index
        self.end = end_index


class STNode:
    def __init__(self, id=None):
        self.id = id
        self.children = {}
        self.suffix_link = None
        self.leaf_positions = []          


class ActivePoint:
    def __init__(self, node=None, edge_char=None, length=0):
        self.node = node
        self.edge_char = edge_char
        self.length = length

# suffix tree build
#O(1) for each node which O(n) linear time to build the suffix tree 
class SuffixTree:   
    """
    Ukkonen suffix ttree
    search() for dl <=1 
    """
    def __init__(self):
        self.text = ""
        self.texts_meta = []              
        self.node_count = 0
        self.root = self._new_node()
        self.active_point = ActivePoint(self.root)
        self.remainder = 0
        self.end_index = -1
        self.current_text_id = -1
        self.text_start = -1

    # ---------- build tree ----------------------------------------------------
    def _new_node(self):
        self.node_count += 1
        return STNode(self.node_count)

    def _edge_length(self, label):
        end = self.end_index if label.end is None else label.end
        return end - label.start + 1

    def build(self, content, text_id):
        """terminator use chr to become unique """
        self.current_text_id = text_id
        self.text_start = len(self.text)
        self.texts_meta.append({
            "id": text_id,
            "start": self.text_start,
            "length": len(content)
        })
        terminator = chr(127 + text_id) 
        augmented = content + terminator
        start_pos = len(self.text)
        self.text += augmented
        pos = start_pos
        while pos < len(self.text):
            self.end_index = pos
            self._extend(pos)
            pos += 1

    def _extend(self, pos):
        ch = self.text[pos]
        self.remainder += 1
        last_new_internal = None
        while self.remainder > 0:
            if self.active_point.length == 0:
                self.active_point.edge_char = ch
            node = self.active_point.node
            if self.active_point.edge_char not in node.children:
                # Rule 2： build new leaf
                leaf = self._new_node()
                leaf.leaf_positions.append((pos - (self.remainder - 1),
                                            self.current_text_id))
                node.children[self.active_point.edge_char] = (
                    EdgeLabel(pos), leaf)
                if last_new_internal:
                    last_new_internal.suffix_link = node
                    last_new_internal = None
            else:
                label, next_node = node.children[self.active_point.edge_char]
                length = self._edge_length(label)
                if self.active_point.length >= length:
                    # keep going
                    self.active_point.node = next_node
                    self.active_point.length -= length
                    self.active_point.edge_char = (
                        self.text[pos - self.active_point.length]
                        if self.active_point.length > 0 else ch
                    )
                    continue
                #  -> Rule 3
                if self.text[label.start + self.active_point.length] == ch:
                    self.active_point.length += 1
                    if last_new_internal:
                        last_new_internal.suffix_link = node
                        last_new_internal = None
                    break
                # Rule spearate + new leaf
                internal = self._new_node()
                node.children[self.active_point.edge_char] = (
                    EdgeLabel(label.start,
                              label.start + self.active_point.length - 1),
                    internal)
                leaf = self._new_node()
                leaf.leaf_positions.append((pos - (self.remainder - 1),
                                            self.current_text_id))
                internal.children[ch] = (EdgeLabel(pos), leaf)
                split_char = self.text[label.start + self.active_point.length]
                internal.children[split_char] = (
                    EdgeLabel(label.start + self.active_point.length,
                              label.end),
                    next_node)
                if last_new_internal:
                    last_new_internal.suffix_link = internal
                last_new_internal = internal
            # update remainder & active-point
            self.remainder -= 1
            if self.active_point.node == self.root and self.active_point.length:
                self.active_point.length -= 1
                self.active_point.edge_char = (
                    self.text[pos - self.remainder + 1]
                    if self.remainder > 0 else None
                )
            elif self.active_point.node != self.root:
                self.active_point.node = (
                    self.active_point.node.suffix_link or self.root
                )

    # -----------------------------------------------------------
    def _collect_leaves(self, node, result):
        for pos, tid in node.leaf_positions:
            result.append((pos, tid))
        
        stack = []
        for _, (label, child) in node.children.items():
            stack.append(child)
        
        while stack:
            current = stack.pop()
            for pos, tid in current.leaf_positions:
                result.append((pos, tid))
            for _, (label, child) in current.children.items():
                stack.append(child)

    def search(self, pattern, max_dist=1):
        """Approximate pattern search (edit distance <= max_dist)"""
        m = len(pattern)
        dp_init = list(range(m + 1))
        dist_map = {}                      # {(tid,idx):best_dist}
        id2meta = {d["id"]: d for d in self.texts_meta}

        def safe_report(tid, idx, d):
            info = id2meta[tid]
            if idx + m - 1 <= info["length"] + max_dist:
                prev = dist_map.get((tid, idx))
                if prev is None or d < prev:
                    dist_map[(tid, idx)] = d

        # -------- DFS ----------
        #O(N*M) use dp in dfs to make the search
        def dfs(node, prev_dp):
            # node-level match
            if prev_dp[m] <= max_dist:
                for pos, tid in node.leaf_positions:
                    meta = id2meta[tid]
                    if pos < meta["start"] + meta["length"]:      
                        idx = pos - meta["start"] + 1
                        safe_report(tid, idx, prev_dp[m])

            items = list(node.children.items())
            idx = 0
            while idx < len(items):
                _, (label, child) = items[idx]
                start = label.start
                end = self.end_index if label.end is None else label.end
                curr_dp = prev_dp[:]
                prune = False
                i = start
                while i <= end:
                    c = self.text[i]
                    new_dp = [curr_dp[0] + 1]                     
                    j = 1
                    while j <= m:
                        cost = 0 if pattern[j - 1] == c else 1
                        new_dp.append(min(new_dp[j - 1] + 1,      
                                          curr_dp[j] + 1,         
                                          curr_dp[j - 1] + cost)) 
                        j += 1
                    curr_dp = new_dp
                    if curr_dp[m] <= max_dist:
                        tmp = []
                        self._collect_leaves(child, tmp)
                        tmp_idx = 0
                        while tmp_idx < len(tmp):
                            p, t = tmp[tmp_idx]
                            meta2 = id2meta[t]
                            if p < meta2["start"] + meta2["length"]:
                                idx2 = p - meta2["start"] + 1
                                safe_report(t, idx2, curr_dp[m])
                            tmp_idx += 1
                    if min(curr_dp) > max_dist:  # cut
                        prune = True
                        break
                    i += 1
                if not prune:
                    dfs(child, curr_dp)
                idx += 1

        dfs(self.root, dp_init)
        return [(tid, idx, d)
                       for (tid, idx), d in dist_map.items()]

class PatternSearcher:
    def __init__(self):
        self.suffix_tree = SuffixTree()

    def add_text(self, text, text_id):
        self.suffix_tree.build(text, text_id)

    def query(self, pattern_id, pattern):
        matches = self.suffix_tree.search(pattern, max_dist=1)
        return [(pattern_id, *m) for m in matches]


def parse_config(cfg_path):
    """read run-config.txt"""
    try:
        with open(cfg_path, 'r', encoding='utf-8') as f:
            lines = [l.strip() for l in f if l.strip()]
        num_texts, num_patterns = map(int, lines[0].split())
        entries = lines[1:]
        texts = [(int(tid), path)
                 for tid, path in (line.split(maxsplit=1)
                                   for line in entries[:num_texts])]
        patterns = [(int(pid), path)
                    for pid, path in (line.split(maxsplit=1)
                                      for line in entries[num_texts:
                                                          num_texts + num_patterns])]
        return texts, patterns
    except Exception as e:
        print(f"error: {e}")
        sys.exit(1)


def load_file(path):
    try:
        with open(path, 'r', encoding='utf-8') as f:
            return f.read().strip()
    except Exception as e:
        print(f"error: {e}")
        sys.exit(1)


def save_results(results, output_file="output_a2.txt"):
    try:
        with open(output_file, 'w', encoding='utf-8') as f:
            for r in results:
                f.write(f"{r[0]} {r[1]} {r[2]} {r[3]}\n")
    except Exception as e:
        print(f"writing error: {e}")
        sys.exit(1)
        
def main():
    if len(sys.argv) < 2:
        print("python a2.py run-config.txt")
        sys.exit(1)

    cfg_path = sys.argv[1]
    out_path = sys.argv[2] if len(sys.argv) > 2 else "output_a2.txt"
    texts, patterns = parse_config(cfg_path)

    print("\nbuilding suffix tree ...")
    searcher = PatternSearcher()
    i = 0
    while i < len(texts):
        tid, path = texts[i]
        txt = load_file(path)
        if txt:
            print(f"  adding text {tid}: {path}")
            searcher.add_text(txt, tid)
        i += 1

    results = []
    print("\npat search...")
    i = 0
    while i < len(patterns):
        pid, path = patterns[i]
        pat = load_file(path)
        if pat:
            print(f"  patt {pid}: {path}")
            matches = searcher.query(pid, pat)
            print(f"    find {len(matches)} matches")
            results.extend(matches)
        i += 1

    save_results(results, out_path)
    print("DD")


if __name__ == "__main__":
    main()
