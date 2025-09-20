#33809054
#lAP CHU
import sys
import os

# O(n)
# Z alg
def find_z_array(s):
    n = len(s)
    z = [None] * n
    z[0] = 0
    
    l, r = 0, 0
    
    for i in range(1, n):
        if i > r:
            l = r = i
            while r < n and s[r-l] == s[r]:
                r += 1
            z[i] = r - l
            r -= 1
        else:
            k = i - l
            
            if z[k] < r - i + 1:
                z[i] = z[k]
            else:
                l = i
                while r < n and s[r-l] == s[r]:
                    r += 1
                z[i] = r - l
                r -= 1
    
    return z

# O(n)
def reverse_string(s):
    return s[::-1]

# O(n+m)
def compute_forward_z(pattern, text):
    concat = pattern + '$' + text
    return find_z_array(concat)

# O(n+m)
def compute_reverse_z(pattern, text):
    rev_pattern = reverse_string(pattern)
    rev_text = reverse_string(text)
    concat = rev_text + '$' + rev_pattern
    return find_z_array(concat)

# O(n)
# how many characters from the start of pattern match at each position
#    in the text, using the forward_z array.
def get_prefix_matches(forward_z, pattern_len, text_len):
    prefix_matches = [0] * (text_len + 1)
    
    for i in range(1, text_len + 1):
        z_index = pattern_len + 1 + (i - 1)
        prefix_matches[i] = forward_z[z_index]
    
    return prefix_matches

# O(n)
def get_suffix_matches(reverse_z, pattern_len, text_len):
    suffix_matches = [0] * (text_len + 1)
    
    for i in range(1, text_len + 1):
        rev_pos = text_len - (i - 1)
        z_index = rev_pos
        
        if z_index < len(reverse_z):
            suffix_matches[i] = reverse_z[z_index]
    
    return suffix_matches

#  average O(n+m) worst O(n*m)
#finds all positions in 'text' where 'pattern' occurs with DL <= 1.
def find_near_exact_matches_optimized(pattern, text):
    pattern_len = len(pattern)
    text_len = len(text)
    # hold all (position, DL_distance) pairs
    matches = []
    
    if pattern_len == 0:
        return []
    
    forward_z = compute_forward_z(pattern, text)
    reverse_z = compute_reverse_z(pattern, text)
    
    prefix_matches = get_prefix_matches(forward_z, pattern_len, text_len)
    suffix_matches = get_suffix_matches(reverse_z, pattern_len, text_len)
    
    for i in range(1, text_len + 1):
        if prefix_matches[i] == pattern_len:
            matches.append((i, 0))
            continue
        # cehck dl <=1 
        if i + pattern_len - 1 <= text_len:
            text_subseq = text[i-1:i-1+pattern_len]
            
            if len(text_subseq) == pattern_len:
                diff_pos = []
                diff_count = 0

                #Compare each character of the pattern vs. text_subseq.
                for j in range(pattern_len):
                    if j < len(text_subseq) and pattern[j] != text_subseq[j]:
                        diff_count += 1
                        diff_pos.append(j)

                # One mismatch => substitution
                if diff_count == 1:
                    matches.append((i, 1))
                    continue
                # swap?
                if diff_count == 2 and len(diff_pos) == 2:
                    j1, j2 = diff_pos
                    if j1 + 1 == j2:
                        if pattern[j1] == text_subseq[j2] and pattern[j2] == text_subseq[j1]:
                            matches.append((i, 1))
                            continue
            #Check prefix-suffix overlap for a single mismatch
            prefix_len = prefix_matches[i]
            if prefix_len > 0 and prefix_len < pattern_len:
                mismatch_pos = i + prefix_len
                if mismatch_pos <= text_len:
                    suffix_start = mismatch_pos + 1
                    if suffix_start <= text_len:
                        needed_suffix_len = pattern_len - prefix_len - 1
                        if suffix_matches[suffix_start] >= needed_suffix_len:
                            if prefix_len + suffix_matches[suffix_start] + 1 >= pattern_len:
                                matches.append((i, 1))
                                continue
             # Deletion check                   
            if i + pattern_len - 2 <= text_len:
                for j in range(pattern_len):
                    deleted_pattern = pattern[:j] + pattern[j+1:]
                    text_window = text[i-1:i-1+pattern_len-1]
                    if deleted_pattern == text_window:
                        matches.append((i, 1))
                        break
             # Insert           
            if i + pattern_len <= text_len:
                text_window = text[i-1:i-1+pattern_len+1]
                for j in range(1, len(text_window)):
                    inserted = text_window[:j] + text_window[j+1:]
                    if inserted == pattern:
                        matches.append((i, 1))
                        break
    
    unique_matches = []
    seen = set()
    exact_match_positions = set()
    
    for pos, dl in sorted(matches):
        if dl == 0 and pos not in seen:
            unique_matches.append((pos, dl))
            seen.add(pos)
            exact_match_positions.add(pos)
    
    for pos, dl in sorted(matches):
        if dl == 1 and pos not in seen:
            if not ((pos+1) in exact_match_positions or (pos-1) in exact_match_positions):
                unique_matches.append((pos, dl))
                seen.add(pos)
    
    return sorted(unique_matches)

# 
def find_near_exact_matches(pattern, text):
    return find_near_exact_matches_optimized(pattern, text)

#  O(n+m)
def main():
    if len(sys.argv) == 2 and sys.argv[1] == "--debug":
        debug_specific_case()
        return
    
    if len(sys.argv) != 3:
        print("Usage: python a1q1.py <text filename> <pattern filename>")
        print("       python a1q1.py --debug  # Run a specific test case")
        sys.exit(1)
    
    text_file = sys.argv[1]
    pattern_file = sys.argv[2]
    
    try:
        with open(text_file, 'r') as f:
            text = f.read().strip()
        
        with open(pattern_file, 'r') as f:
            pattern = f.read().strip()
    except FileNotFoundError as e:
        print(f"Error: {e}")
        sys.exit(1)
    
    matches = find_near_exact_matches(pattern, text)
    
    output_file = "output_a1q1.txt"
    with open(output_file, 'w') as f:
        for pos, dl in matches:
            f.write(f"{pos} {dl}\n")

#  O(n+m)
def debug_specific_case():
    try:
        with open("text.txt", 'r') as f:
            text = f.read().strip()
        
        with open("pat.txt", 'r') as f:
            pattern = f.read().strip()
    except FileNotFoundError as e:
        print(f"Error: {e}")
        sys.exit(1)
    
    matches = find_near_exact_matches(pattern, text)
    
    print("\nMatch results:")
    for pos, dl in sorted(matches):
        print(f"{pos} {dl}")

if __name__ == "__main__":
    main()
