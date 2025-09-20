import sys
# O（m）
def preprocess_bad_character(pat):
    """
    We record the last occurrence index of each character in the pattern.
    If a character does not appear, we set its index to -1.
    """
    m = len(pat)
    #  Initialize bad character table
    bad_char = {'0': -1, '1': -1}
    # Update for each position
    for i in range(m):
        bad_char[pat[i]] = i
    return bad_char
# O (m)
def preprocess_good_suffix(pat):
    """
    Preprocess the good suffix rule table.
    """
    m = len(pat)
    shift = [0] * (m + 1)
    bpos = [0] * (m + 1)
    
    # Initialize bpos  helper array
    i = m
    j = m + 1
    bpos[i] = j
    # Fill bpos by scanning for matching borders
    while i > 0:
        # While mismatch occurs, find a shorter suffix match
        while j <= m and pat[i - 1] != pat[j - 1 if j - 1 < m else 0]:
            if shift[j] == 0:
                shift[j] = j - i
            j = bpos[j]
        i -= 1
        j -= 1
        bpos[i] = j

    #  Use bpos to fill in unset parts of shift
    j = bpos[0]
    for i in range(m + 1):
        if shift[i] == 0:
            shift[i] = j
        if i == j:
            j = bpos[j]
    return shift
# O(n)
def boyer_moore_search(txt, pat):
    """
    Returns a tuple (match_positions, comparisons_count):
      - match_positions: all 0-based starting indices where a match is found
      - comparisons_count: total number of character comparisons
    """
    n = len(txt)
    m = len(pat)
    comparisons_count = 0  
    match_positions = [] 

    # Preprocessing: bad character rule and good suffix rule
    bad_char = preprocess_bad_character(pat)
    good_suffix = preprocess_good_suffix(pat)

    s = 0  #  shift of the pattern 

    while s <= n - m:
        j = m - 1

        while j >= 0:
            comparisons_count += 1 
            if pat[j] != txt[s + j]:
                break
            j -= 1

        if j < 0:
            match_positions.append(s)
            s += good_suffix[0]
        else:
            bc_shift = j - bad_char.get(txt[s + j], -1)
            gs_shift = good_suffix[j + 1]
            s += max(bc_shift, gs_shift)
    return match_positions, comparisons_count
# O(n x m)
def main():
    if len(sys.argv) != 3:
        sys.exit(1)
    text_filename = sys.argv[1]
    pat_filename = sys.argv[2]
    txt = open(text_filename, 'r', encoding='utf-8').read().strip()
    pat = open(pat_filename, 'r', encoding='utf-8').read().strip()
    # try:
    #     with open(text_filename, 'r', encoding='utf-8') as f:
    #         txt = f.read().strip()  
    # except UnicodeDecodeError:
    #     try:
    #         with open(text_filename, 'r', encoding='ascii') as f:
    #             txt = f.read().strip()
    #     except Exception as e:
    #         sys.stderr.write(f"Error reading text file: {e}\n")
    #         sys.exit(1)
    # except Exception as e:
    #     sys.stderr.write(f"Error reading text file: {e}\n")
    #     sys.exit(1)

    # try:
    #     with open(pat_filename, 'r', encoding='utf-8') as f:
    #         pat = f.read().strip()
    # except UnicodeDecodeError:
    #     try:
    #         with open(pat_filename, 'r', encoding='ascii') as f:
    #             pat = f.read().strip()
    #     except Exception as e:
    #         sys.stderr.write(f"Error reading pattern file: {e}\n")
    #         sys.exit(1)
    # except Exception as e:
    #     sys.stderr.write(f"Error reading pattern file: {e}\n")
    #     sys.exit(1)
    # if len(pat) == 0:
    #     sys.stderr.write("Pattern file is empty.\n")
    #     sys.exit(1)
    # if any(ch not in '01' for ch in txt) or any(ch not in '01' for ch in pat):
    #     sys.stderr.write("Text and pattern must contain only '0' and '1'.\n")
    #     sys.exit(1)
    match_positions, comparisons_count = boyer_moore_search(txt, pat)

    try:
        with open("output_a1q2.txt", "w") as f:
            for pos in match_positions:
                f.write(str(pos + 1) + "\n")
    except Exception as e:
        sys.stderr.write(f"Error writing output file: {e}\n")
        sys.exit(1)

if __name__ == "__main__":
    main()
