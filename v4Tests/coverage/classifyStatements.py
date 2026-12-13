#!/usr/bin/env python3
"""Classify the uncovered statement obligations of statementCollector.py runs.

Reads one or more exported measurement directories (each with units.jsonl and
units/<id>/work/ holding the generated sources), finds the generated function
that encloses every codec statement obligation and groups the obligations by
function kind and statement kind. The labels are source patterns only: they
say where a missed statement is, not whether a test can reach it.

The one exception is the `proven` column: a missed statement gets the ID of a
documented statement-coverage exemption (Docs/statement-coverage-exemptions.md)
when the source around it satisfies that exemption's precondition, checked
here statement by statement. The report then gives raw coverage, the proven
unreachable statements and the remaining unproven misses.
"""
import argparse
from collections import Counter, defaultdict
import csv
import json
from pathlib import Path
import re
import sys

C_FUNCTION = re.compile(r"^[A-Za-z_][\w \*]*?\b(\w+)\s*\([^;]*$")
ADA_FUNCTION = re.compile(r"^\s*(?:overriding\s+)?(?:function|procedure)\s+(\w+)", re.I)
ERROR_TEXT = re.compile(r"\bERR_\w+|Success\s*=>\s*False|\bret\s*(=|:=)\s*(FALSE|False)\b"
                        r"|\breturn\s+(FALSE|False)\b|\.Success\s*:=\s*False")


def function_kind(name):
    """Kind of a generated function, from the asn1scc naming scheme."""
    fn = name.lower()
    if "isconstraintvalid" in fn or "charsarevalid" in fn:
        return "validate"
    if fn.endswith("_equal") or "_equal_" in fn:
        return "equal"
    if "_initialize" in fn or "_constant" in fn or fn.endswith("_init") or "_init_" in fn:
        return "init"
    direction = "encode" if "_enc" in fn else ("decode" if "_dec" in fn else None)
    if direction and "_acn" in fn:
        return "acn-" + direction
    if direction and ("_xer_" in fn or fn.endswith("_xer")):
        return "xer-" + direction
    if direction and ("_ber_" in fn or fn.endswith("_ber")):
        return "ber-" + direction
    if direction:
        return "uper-" + direction
    return "other"


DEFAULT_ARM = re.compile(r"^\s*(default\s*:|when\s+others\s*=>)", re.I)


def in_default_arm(lines, first):
    """True when the statement belongs to a switch 'default:' / Ada 'when others' arm."""
    for number in range(first, max(first - 4, 0), -1):
        text = lines[number - 1]
        if DEFAULT_ARM.match(text):
            return True
        if re.match(r"^\s*(case\b|when\b|\}|break;)", text) and number != first:
            return False
    return False


def statement_kind(src, lines, first, last):
    """Kind of a statement. The source lines (not only the statement text
    GNATcoverage reports) decide COVERAGE_IGNORE, which is a trailing comment.
      error:   reports a failure (error code, FALSE result);
      default: any statement of a switch default / 'when others' arm;
      other:   everything else.
    '-ignored' is appended when the lines carry COVERAGE_IGNORE."""
    full = " ".join(lines[first - 1:last])
    kind = "default" if in_default_arm(lines, first) else (
        "error" if ERROR_TEXT.search(src) else "other")
    return kind + ("-ignored" if "COVERAGE_IGNORE" in full else "")


# The Int8 / UInt16 / ... variants (slim integer types) only cast the result of the two
# base functions (asn1crt/asn1crt_encoding.c), so the same proof holds.
RTL_DECODE = (r"BitStream_DecodeConstraint(?:Pos)?WholeNumber(?:U?Int(?:8|16|32))?\(pBitStrm,\s*\(?&\(?{var}\)?\)?,"
              r"\s*(-?\d+),\s*(-?\d+)\)")
CHAR_GUARD = re.compile(r"\bif\s*\(ret\s*&&\s*\(charIndex\s*<\s*0\s*\|\|\s*charIndex\s*>\s*(\d+)\)\)\s*\{")


def code_only(text):
    """A C line without comments and string/char literals, for brace counting."""
    text = re.sub(r"/\*.*?\*/|//.*$", "", text)
    return re.sub(r'"(\\.|[^"\\])*"|' + r"'(\\.|[^'\\])*'", '""', text)


def decoded_range(lines, before, var, window=4):
    """(min, max) when one of the `window` lines before line `before` (1-based)
    calls BitStream_DecodeConstraint[Pos]WholeNumber(pBitStrm, &var, min, max)."""
    pattern = re.compile(RTL_DECODE.format(var=re.escape(var)))
    assigned = re.compile(r"(?<![\w.>])" + re.escape(var) + r"\s*(=(?!=)|\+\+|--|[-+*/%&|^]=)")
    for number in range(before - 1, max(before - 1 - window, 0), -1):
        match = pattern.search(lines[number - 1])
        if match:
            return int(match[1]), int(match[2])
        if assigned.search(code_only(lines[number - 1])):
            return None  # the selector changes between the decode and its use
    return None


FIXED_SIZE_DECODE = (r"Acn_Dec_Int_PositiveInteger_ConstSize(?:_(8)|_(?:big|little)_endian_(16|32|64))?"
                     r"\(pBitStrm,\s*\(?&\(?{var}\)?\)?(?:,\s*(\d+))?\)")


def fixed_size_range(lines, before, var, window=4):
    """(0, 2**N - 1) when one of the `window` lines before line `before` decodes
    `var` with an N-bit unsigned fixed-size ACN decoder."""
    pattern = re.compile(FIXED_SIZE_DECODE.format(var=re.escape(var)))
    assigned = re.compile(r"(?<![\w.>])" + re.escape(var) + r"\s*(=(?!=)|\+\+|--|[-+*/%&|^]=)")
    for number in range(before - 1, max(before - 1 - window, 0), -1):
        match = pattern.search(lines[number - 1])
        if match:
            bits = match[1] or match[2] or match[3]
            return (0, 2 ** int(bits) - 1) if bits else None
        if assigned.search(code_only(lines[number - 1])):
            return None  # the selector changes between the decode and its use
    return None


def covers(labels, bounds):
    """True when the sorted labels are exactly bounds[0] .. bounds[1] (compared by
    count first: a 64-bit range must not be expanded)."""
    return len(labels) == bounds[1] - bounds[0] + 1 and labels == list(range(bounds[0], bounds[1] + 1))


def default_arm_switch(lines, first):
    """(selector, switch head line, case labels) of the switch whose `default:`
    arm holds the statement, or None. The labels are those of that switch
    only; None when one of them is not an integer literal."""
    default = None
    for number in range(first, max(first - 4, 0), -1):
        if re.match(r"^\s*default\s*:", lines[number - 1]):
            default = number
            break
        if re.match(r"^\s*(case\b|\}|break;)", lines[number - 1]) and number != first:
            return None
    if default is None:
        return None
    # The switch that owns the arm: walk up to the unmatched '{' of the block
    # holding the `default:` line; the head is that line or the one before it.
    head, depth = default - 1, 0
    while head > 0:
        text = code_only(lines[head - 1])
        depth += text.count("}") - text.count("{")
        if depth < 0:
            break
        head -= 1
    if head > 1 and code_only(lines[head - 1]).strip() == "{":
        head -= 1
    match = re.match(r"^\s*switch\s*\(\s*(\w+)\s*\)\s*\{?\s*$", lines[head - 1]) if head else None
    if not match:
        return None
    depth, labels = 0, []
    for number in range(head, default):
        text = code_only(lines[number - 1])
        if depth == 1:
            if re.search(r"\bcase\b(?!\s+-?\d+\s*:)", text):
                return None  # a non-numeric label: not the decoded-value shape
            labels += [int(v) for v in re.findall(r"\bcase\s+(-?\d+)\s*:", text)]
        depth += text.count("{") - text.count("}")
        if depth <= 0 and number > head:
            return None  # the switch closed before the default arm
    return (match[1], head, sorted(labels)) if depth == 1 else None


def cov001(lines, first):
    """ASN1SCC-COV-001: the statement is in the `default:` arm of a switch whose
    selector was just decoded by BitStream_DecodeConstraint[Pos]WholeNumber(.., min, max)
    and whose own case labels are exactly min..max."""
    arm = default_arm_switch(lines, first)
    if arm is None:
        return False
    var, head, labels = arm
    bounds = decoded_range(lines, head, var)
    return bounds is not None and covers(labels, bounds)


def cov003(lines, first):
    """ASN1SCC-COV-003: the statement is in the `default:` arm of a switch whose
    selector was just decoded by an N-bit unsigned fixed-size ACN decoder and
    whose own case labels are exactly 0 .. 2**N - 1."""
    arm = default_arm_switch(lines, first)
    if arm is None:
        return False
    var, head, labels = arm
    bounds = fixed_size_range(lines, head, var)
    return bounds is not None and covers(labels, bounds)


def cov002(lines, first, src):
    """ASN1SCC-COV-002: the body of the charIndex guard, right after
    BitStream_DecodeConstraintWholeNumber(.., &charIndex, 0, N) with the same N."""
    match = CHAR_GUARD.search(lines[first - 1])
    if not match or src.lstrip().startswith("if"):
        return False
    return decoded_range(lines, first, "charIndex") == (0, int(match[1]))


# ASN1SCC-COV-004 / -005: the generated encoders are structured C (blocks, if / else,
# switch, one statement per line), which the helpers below follow line by line.

def c_function_head(lines, line):
    """Line number of the definition of the C function that holds `line`, or None."""
    for number in range(line, 0, -1):
        text = lines[number - 1]
        if not text.strip() or text[:1].isspace() or text.startswith(("#", "/", "{")):
            continue
        if text.startswith("}"):
            return None
        match = C_FUNCTION.match(text)
        if match and match[1] not in {"if", "while", "for", "switch", "return", "sizeof"}:
            return number
        return None
    return None


def block_stacks(lines, start, end):
    """{line: enclosing blocks} for the lines start..end (1-based) of a C function,
    each block a tuple (open line, header, current case label). The header is the
    code before the block's '{' (or the line before it when the '{' stands alone),
    with the lines of a header split inside its parentheses joined (`for (j = 0;` /
    `j < 2; ++j) {`, asn1scc Issue 366); the case label is the last `case L:` met
    directly in a switch block."""
    stacks, stack, previous, carry = {}, [], "", ""
    for number in range(start, end + 1):
        text = code_only(lines[number - 1])
        stacks[number] = tuple(stack)
        label = re.match(r"^\s*(case\s+([^:]+?)\s*:|default\s*:)", text)
        if label and stack and re.match(r"^\s*switch\b", stack[-1][1]):
            stack[-1] = (stack[-1][0], stack[-1][1], label[2].strip() if label[2] else "default")
        pos = 0
        for match in re.finditer(r"[{}]", text):
            if match[0] == "{":
                header = text[pos:match.start()].strip()
                header = re.sub(r"^\}\s*", "", header)
                if pos == 0 and carry:
                    header = (carry + " " + header).strip()  # the header started on an earlier line
                elif not header and not previous.endswith(("{", "}", ";", ":")):
                    header = previous  # `switch (E)` / a function head on the line before the '{'
                stack.append((number, header, None))
            elif stack:
                stack.pop()
            pos = match.end()
        joined = (carry + " " + text.strip()).strip()
        # a line inside open parentheses continues on the next one
        carry = joined if not re.search(r"[{}]", text) and joined.count("(") > joined.count(")") else ""
        if text.strip() and text.strip() != "{":
            previous = joined
    return stacks


def norm(expr):
    expr = re.sub(r"\s+", "", expr)
    while expr.startswith("(") and expr.endswith(")") and balanced(expr[1:-1]):
        expr = expr[1:-1]
    return expr


def balanced(text):
    depth = 0
    for char in text:
        depth += {"(": 1, ")": -1}.get(char, 0)
        if depth < 0:
            return False
    return depth == 0


def guard(block):
    """The condition under which a block runs: ('ret',), ('if', C), ('elif', C) (C and the
    earlier conditions of the chain false), ('case', E, L), None for a plain block,
    ('other',) for else / loops."""
    _, header, label = block
    match = re.match(r"^if\s*\((.*)\)$", header)
    if match:
        cond = norm(match[1])
        return ("ret",) if cond == "ret" or cond.startswith("ret&&") else ("if", cond)
    match = re.match(r"^else\s+if\s*\((.*)\)$", header)
    if match:
        return ("elif", norm(match[1]))  # runs when the condition holds, but not only then
    match = re.match(r"^switch\s*\((.*)\)$", header)
    if match:
        return ("case", norm(match[1]), label)
    if re.match(r"^(for|while)\s*\(", header):
        # a loop may run zero times; the function-head pattern below would also take `for(i1=0; ...)` (asn1scc Issue 366)
        return ("other",)
    if header == "" or C_FUNCTION.match(header) or re.match(r"^[\w ]+\*?\s*\w+\s*\(.*\)$", header):
        return None
    return ("other",)


def conjuncts(g):
    """The conditions of a guard: `if (a && b)` runs only when a and b hold."""
    if g is None or g[0] != "if":
        return [g]
    parts, depth, start, cond = [], 0, 0, g[1]
    for i, char in enumerate(cond):
        depth += {"(": 1, ")": -1}.get(char, 0)
        if depth == 0 and cond.startswith("&&", i):
            parts.append(cond[start:i])
            start = i + 2
    parts.append(cond[start:])
    return [("if", norm(x)) for x in parts]


def same_guard(a, b):
    """True when guards a and b are the same condition: also `if (E == L)` against
    `case L:` of `switch (E)`."""
    if a == b:
        return True
    for x, y in ((a, b), (b, a)):
        if x[0] == "if" and y[0] == "case" and y[2] not in (None, "default"):
            if x[1] in (f"{y[1]}=={norm(y[2])}", f"{norm(y[2])}=={y[1]}"):
                return True
    return False


RET_SET = re.compile(r"(?<![\w.>])ret\s*=(?!=)\s*([^;]*);")


def sticky(stacks, after, until):
    """True when no line between `after` and `until` can turn a FALSE ret back to
    TRUE: every assignment of ret there other than `ret = FALSE` sits in a block
    `if (ret ...)` opened after `after`."""
    lines = stacks["lines"]

    def runs_with_ret_true(number):
        # asn1scc 4.9.140.0: inside a block `if (ret)` (opened anywhere) with no assignment of ret between its opening
        # and `number`, ret is TRUE at `number`: an assignment there cannot turn a FALSE ret back to TRUE
        return any(guard(b) == ("ret",) and not any(RET_SET.search(code_only(lines[m - 1])) for m in range(b[0] + 1, number))
                   for b in stacks[number])
    for number in range(after + 1, until):
        for match in RET_SET.finditer(code_only(lines[number - 1])):
            if match[1].strip() == "FALSE":
                continue
            if not any(b[0] > after and guard(b) == ("ret",) for b in stacks[number]) and not runs_with_ret_true(number):
                return False
    return True


def runs_after(stacks, first_head, first_end, later_head):
    """True when the code at `later_head` runs only after the construct first_head ..
    first_end ran to its end with ret TRUE: `later_head` is inside a block `if (ret)`
    opened after the construct, ret cannot turn TRUE again on the way, and every
    condition of the construct that `later_head` does not share is a condition of
    `later_head` as well (or an `if (ret)` that keeps ret FALSE)."""
    a, b = stacks[first_head], stacks[later_head]
    checks = [x for x in b if x[0] > first_end and guard(x) == ("ret",) and sticky(stacks, first_end, x[0])]
    if not checks:
        return False
    check = checks[0][0]
    shared = {x[0] for x in b}
    for block in a:
        if block[0] in shared:
            continue
        g = guard(block)
        if g is None:
            continue
        if g == ("ret",):
            # when the block `if (ret)` is not entered, nothing in it runs and ret is FALSE at its end
            # (coverage step 14c3: a decoder's determinant inside an inline SEQUENCE's `if (ret)`)
            block_end = max(n for n, st in stacks.items() if n != "lines" and block in st)
            if not sticky(stacks, block_end, check):
                return False
            continue
        later = [c for y in b for c in conjuncts(guard(y)) if c]
        if g[0] in ("other", "elif") or not all(any(same_guard(c, x) for x in later) for c in conjuncts(g)):
            return False
    return True


def switch_body(lines, head, limit):
    """(selector, '{' line, end line, {label: [lines]}, default lines) of the switch
    at line `head`, or None. Labels with no statement between them share one group."""
    match = re.match(r"^\s*switch\s*\((.*)\)\s*\{?\s*$", code_only(lines[head - 1]))
    if not match:
        return None
    opened = head if "{" in code_only(lines[head - 1]) else head + 1
    depth, groups, default, current = 0, {}, [], None
    for number in range(opened, limit + 1):
        text = code_only(lines[number - 1])
        if depth == 1:
            case = re.match(r"^\s*case\s+([^:]+?)\s*:(.*)$", text)
            if case:
                label = case[1].strip()
                if current is None or current == "default" or any(groups[x] for x in current):
                    current = []
                current.append(label)
                groups[label] = groups.get(label, [])
                if case[2].strip():
                    for x in current:
                        groups[x].append(number)
            elif re.match(r"^\s*default\s*:", text):
                current = "default"
                default.append(number)
            elif text.strip() and current is not None:
                target = [default] if current == "default" else [groups[x] for x in current]
                for lines_of in target:
                    lines_of.append(number)
        elif depth > 1 and current is not None:
            target = [default] if current == "default" else [groups[x] for x in current]
            for lines_of in target:
                lines_of.append(number)
        depth += text.count("{") - text.count("}")
        if depth <= 0 and number >= opened:
            return norm(match[1]), opened, number, groups, default
    return None


def owning_switch(lines, first):
    """Head line of the switch whose `default:` arm holds line `first`, or None."""
    default = None
    for number in range(first, max(first - 4, 0), -1):
        if re.match(r"^\s*default\s*:", lines[number - 1]):
            default = number
            break
        if re.match(r"^\s*(case\b|\}|break;)", lines[number - 1]) and number != first:
            return None
    if default is None:
        return None
    head, depth = default - 1, 0
    while head > 0:
        text = code_only(lines[head - 1])
        depth += text.count("}") - text.count("{")
        if depth < 0:
            break
        head -= 1
    if head > 1 and code_only(lines[head - 1]).strip() == "{":
        head -= 1
    return head if head and re.match(r"^\s*switch\s*\(", lines[head - 1]) else None


def fails(lines, numbers):
    """True when the statements of a default arm end the switch with ret FALSE."""
    code = " ".join(code_only(lines[n - 1]) for n in numbers)
    sets = [m[1].strip() for m in RET_SET.finditer(code)]
    return (sets == ["FALSE"] or "return FALSE;" in code) and all(v == "FALSE" for v in sets)


def function_region(lines, first):
    """(definition line, last line) of the C function holding `first`, or None."""
    start = c_function_head(lines, first)
    if start is None:
        return None
    for number in range(start, len(lines) + 1):
        if lines[number - 1].startswith("}"):
            return start, number
    return None


# A selector read through pVal: a member chain (`.` / `->`) whose indexes are variables (asn1scc Issue 366:
# `pVal->arr[i1].item.kind`, a CHOICE in a SEQUENCE OF element). No operator may follow (`kind--` writes).
# same_iteration checks that both switches read the same element.
POINTER_SELECTOR = re.compile(r"pVal->\w+(?:(?:\.|->)\w+|\[[A-Za-z_]\w*\])*")
LOOP_HEAD = re.compile(r"^(for|while|do)\b")


def same_iteration(lines, stacks, start, end, earlier_head, later_head, later_end, selector):
    """True when the selector names the same element at both switches. For every
    index `[i]` of it:
    - every loop around the later switch holds the earlier switch too (a loop around
      only the later switch could run it again for other elements), and one of them is
      a `for (i = ...)` loop (so both switches run in one of its iterations; the acn-v2
      PatchDet loop after the encoding loop is another loop);
    - from that loop's '{' to the end of the later switch, `i` appears only as a
      subscript `[i]` (no write, declaration or other use, in any spelling), and there is
      no `goto` and no label (no jump into or inside the iteration);
    - the function never takes the address of `i` (`&i`, `&(i)`, `&` on the line
      before `i`): no write through an alias."""
    indexes = set(re.findall(r"\[(\w+)\]", selector))
    if not indexes:
        return True
    earlier_open = {block[0] for block in stacks[earlier_head]}
    loops = [block for block in stacks[later_head] if LOOP_HEAD.match(block[1])]
    if any(block[0] not in earlier_open for block in loops):
        return False
    function_code = "\n".join(code_only(lines[number - 1]) for number in range(start, end + 1))
    for var in indexes:
        name = re.escape(var)
        own = [block for block in loops if re.match(r"^for\s*\(\s*" + name + r"\s*=(?!=)", block[1])]
        if not own:
            return False
        opened = code_only(lines[own[-1][0] - 1])
        body = [opened[opened.index("{") + 1:]] + [code_only(lines[n - 1]) for n in range(own[-1][0] + 1, later_end + 1)]
        for text in body:
            if re.search(r"\b" + name + r"\b", re.sub(r"\[\s*" + name + r"\s*\]", "", text)):
                return False
            if re.search(r"\bgoto\b", text) or re.match(r"^\s*(?!case\b|default\b)[A-Za-z_]\w*\s*:(?!:)", text):
                return False
        if re.search(r"(?<!&)&(?!&)[\s(]*" + name + r"\b", function_code):
            return False
    return True


def no_jump_skips(stacks, start, earlier_head, later_head):
    """True when no `break` / `continue` before the earlier switch leaves a block that
    holds the earlier switch (in the same case arm) but not the later one, i.e. skips
    the earlier switch and goes on to the later one. A jump that skips the later
    switch as well is harmless. (`goto` is checked for indexed selectors only, by
    same_iteration.)"""
    lines = stacks["lines"]
    earlier, later_open = set(stacks[earlier_head]), {block[0] for block in stacks[later_head]}
    for number in range(start + 1, earlier_head):
        for jump in re.findall(r"\b(break|continue)\b", code_only(lines[number - 1])):
            kinds = r"^(switch|for|while|do)\b" if jump == "break" else r"^(for|while|do)\b"
            targets = [block for block in stacks[number] if re.match(kinds, block[1])]
            if targets and targets[-1] in earlier and targets[-1][0] not in later_open:
                return False
    return True


# an assignment of the pointer itself: both switches would no longer read the same object
POINTER_WRITE = re.compile(r"(?<![\w.>])\(?\s*pVal\s*\)?\s*(=(?!=)|\+\+|--|[-+]=)|(\+\+|--)\s*\(?\s*pVal\b")


def cov004(lines, first):
    """ASN1SCC-COV-004: the statement is in the `default:` arm of a switch on a
    selector read through the encoder's `const` pointer pVal, and an earlier switch
    of the same function on the same selector, whose default arm fails and whose
    labels are all labels of this switch, ran before it with ret TRUE (for an
    indexed selector, in the same loop iteration)."""
    head = owning_switch(lines, first)
    region = function_region(lines, first)
    if head is None or region is None:
        return False
    start, end = region
    if not re.search(r"\(\s*const\s+[\w ]+\*\s*pVal\s*,", lines[start - 1]):
        return False
    later = switch_body(lines, head, end)
    if later is None or not POINTER_SELECTOR.fullmatch(later[0]):
        return False
    if any(POINTER_WRITE.search(code_only(lines[number - 1])) for number in range(start + 1, end + 1)):
        return False
    stacks = block_stacks(lines, start, end)
    stacks["lines"] = lines
    for number in range(start + 1, head):
        earlier = switch_body(lines, number, end)
        if earlier is None or earlier[0] != later[0] or earlier[2] >= head:
            continue
        if not set(earlier[3]) <= set(later[3]) or not fails(lines, earlier[4]):
            continue
        if not same_iteration(lines, stacks, start, end, number, head, later[2], later[0]):
            continue
        if not no_jump_skips(stacks, start, number, head):
            continue
        if runs_after(stacks, number, earlier[2], head):
            return True
    return False


def local_assignments(lines, start, end, name):
    """Right-hand sides of the assignments of local `name` in lines start..end."""
    pattern = re.compile(r"(?<![\w.>])" + re.escape(name) + r"\s*=(?!=)\s*([^;]*);")
    return [(n, m[1].strip()) for n in range(start, end + 1) for m in pattern.finditer(code_only(lines[n - 1]))]


def flag_follows_value(lines, stacks, start, end, name):
    """True when `name_is_initialized` starts FALSE and every `name_is_initialized = TRUE`
    follows an assignment of `name` in the same block (the update's case arm)."""
    flag = name + "_is_initialized"
    declared = any(re.search(r"\bflag\s+" + flag + r"\s*=\s*FALSE\s*;", lines[n - 1]) for n in range(start, end + 1))
    sets = [n for n, v in local_assignments(lines, start, end, flag) if v == "TRUE"]
    if not declared:
        return False
    for n in sets:
        block = stacks[n][-1][0] if stacks[n] else start
        if not any(m < n and m > block and stacks[m] == stacks[n] for m, _ in local_assignments(lines, start, end, name)):
            return False
    return True


def assigns_on_every_exit(lines, stacks, end, head, name):
    """For the construct starting at line `head`: a switch whose every case group assigns
    `name` and whose default arm fails, or an if / else if chain whose every branch
    assigns `name` but a final else that sets ret FALSE (or, asn1scc Issue 105, assigns it the
    default value too). Returns its last line or None."""
    def assigned(numbers, block):
        """An unconditional statement of the block (opened at line `block`) assigns `name`."""
        return any(re.match(r"^\s*" + re.escape(name) + r"\s*=(?!=)", code_only(lines[n - 1]))
                   and stacks[n] and stacks[n][-1][0] == block for n in numbers)
    # asn1scc 4.9.140.0: a plain assignment (the value of a multi-determinant update taken from a source whose update
    # is not under a check of the path)
    if re.match(r"^\s*" + re.escape(name) + r"\s*=(?!=)[^;]*;\s*$", code_only(lines[head - 1])):
        return head
    body = switch_body(lines, head, end)
    if body is not None:
        _, opened, last, groups, default = body
        ok = groups and all(assigned(ns, opened) for ns in groups.values()) and default and fails(lines, default)
        return last if ok else None
    if not re.match(r"^\s*if\s*\(.*\)\s*\{\s*$", code_only(lines[head - 1])):
        return None
    branches, depth = [("if", head, [])], 1
    for number in range(head + 1, end + 1):
        text = code_only(lines[number - 1])
        branch = re.match(r"^\s*\}\s*(else(?:\s+if\s*\(.*\))?)\s*\{\s*$", text)
        if depth == 1 and branch:
            branches.append((branch[1], number, []))
            continue
        depth += text.count("{") - text.count("}")
        if depth == 0:
            break
        branches[-1][2].append(number)
    else:
        return None
    if branches[-1][0] != "else" or len(branches) < 2:
        return None
    _, else_opened, else_lines = branches[-1]
    if not all(assigned(ns, opened) for _, opened, ns in branches[:-1]) \
            or not (fails(lines, else_lines) or assigned(else_lines, else_opened)):
        return None
    return number


def cov005(lines, first):
    """ASN1SCC-COV-005: the statement is in the `default:` arm of a switch on a local
    of the encoder that every assignment sets to a label of that switch (or to a local
    set only to such labels and read under its _is_initialized flag), and the switch
    reads it only after it was assigned: under its _is_initialized flag, set only with
    the value, or after a construct that assigns it on every exit with ret TRUE."""
    head = owning_switch(lines, first)
    region = function_region(lines, first)
    if head is None or region is None:
        return False
    start, end = region
    if "_Encode" not in lines[start - 1]:
        return False
    body = switch_body(lines, head, end)
    if body is None or not re.fullmatch(r"[A-Za-z_]\w*", body[0]) or body[0] == "pVal":
        return False
    name, labels = body[0], set(body[3])
    declared = lambda v: any(re.match(r"^\s*[\w]+\s+" + re.escape(v) + r"\s*;", lines[n - 1]) for n in range(start, head))
    if not declared(name):
        return False
    stacks = block_stacks(lines, start, end)
    stacks["lines"] = lines
    for n, value in local_assignments(lines, start, end, name):
        if value in labels:
            continue
        # a source of a multi-determinant update: set only to labels, read only under its flag, or (asn1scc 4.9.140.0,
        # a source whose update is not under a check of the path) read after a construct that assigns it on every
        # exit with ret TRUE
        def read_after_assignment(value, n):
            for number in range(start + 1, n):
                last = assigns_on_every_exit(lines, stacks, end, number, value)
                if last is not None and last < n and runs_after(stacks, number, last, n):
                    return True
            return False
        if not (re.fullmatch(r"\w+", value) and declared(value)
                and all(v in labels for _, v in local_assignments(lines, start, end, value))
                and ((flag_follows_value(lines, stacks, start, end, value)
                      and any(guard(b) in (("if", value + "_is_initialized"), ("elif", value + "_is_initialized"))
                              for b in stacks[n]))
                     or read_after_assignment(value, n))):
            return False
    if any(guard(b) == ("if", name + "_is_initialized") for b in stacks[head]) and flag_follows_value(lines, stacks, start, end, name):
        return True
    for number in range(start + 1, head):
        last = assigns_on_every_exit(lines, stacks, end, number, name)
        if last is not None and last < head and runs_after(stacks, number, last, head):
            return True
    return False


def cov008(lines, first):
    """ASN1SCC-COV-008: the statement is in the `default:` arm of a switch on a local
    of the decoder that every assignment sets to a label of that switch, and the switch
    reads it only after it was assigned: after an assignment in the same block or an
    enclosing one (the item of a one-item determinant), or after a construct that
    assigns it on every exit with ret TRUE (the determinant's decoding switch, whose
    default arm fails)."""
    head = owning_switch(lines, first)
    region = function_region(lines, first)
    if head is None or region is None:
        return False
    start, end = region
    if "_Decode" not in lines[start - 1]:
        return False
    body = switch_body(lines, head, end)
    if body is None or not re.fullmatch(r"[A-Za-z_]\w*", body[0]) or body[0] == "pVal":
        return False
    name, labels = body[0], set(body[3])
    if not any(re.match(r"^\s*[\w]+\s+" + re.escape(name) + r"\s*;", lines[n - 1]) for n in range(start, head)):
        return False
    assignments = local_assignments(lines, start, end, name)
    if not assignments or any(value not in labels for _, value in assignments):
        return False
    stacks = block_stacks(lines, start, end)
    stacks["lines"] = lines
    for n, _ in assignments:
        if n < head and stacks[n] == stacks[head][:len(stacks[n])]:
            return True
    for number in range(start + 1, head):
        last = assigns_on_every_exit(lines, stacks, end, number, name)
        if last is not None and last < head and runs_after(stacks, number, last, head):
            return True
    return False


# ASN1SCC-COV-009 (coverage step 14e, E4): the default arm of the switch of an --acn-v2
# specialised CHOICE decoder on the value of its AcnInsertedFieldRef parameter.

ENUM_CONSTANT = re.compile(r"^\s*([A-Za-z_]\w*)\s*=\s*(-?\d+)\s*,?\s*$")


def enum_values(sources):
    """{constant: value} of the C enum constants written `Name = N,` in the given files."""
    values = {}
    for lines in sources:
        for text in lines:
            match = ENUM_CONSTANT.match(code_only(text))
            if match:
                values[match[1]] = match[2]
    return values


def split_args(text):
    """The comma separated top-level arguments of an argument list text."""
    args, depth, current = [], 0, ""
    for char in text:
        if char == "," and depth == 0:
            args.append(current)
            current = ""
            continue
        depth += {"(": 1, ")": -1}.get(char, 0)
        current += char
    return [norm(a) for a in args + [current]]


def call_arguments(text, name):
    """The arguments of the (first) call of `name` on a line, or None."""
    match = re.search(r"(?<![\w.>])" + re.escape(name) + r"\s*\(", text)
    if not match:
        return None
    depth, start = 1, match.end()
    for index in range(start, len(text)):
        depth += {"(": 1, ")": -1}.get(text[index], 0)
        if depth == 0:
            return split_args(text[start:index])
    return None


def ref_parameters(header):
    """(function name, [parameter names]) of a C definition line, or None."""
    match = re.match(r"^\s*flag\s+(\w+)\s*\((.*)\)\s*$", code_only(header))
    if not match:
        return None
    names = [re.sub(r".*?(\w+)\s*$", r"\1", p) for p in split_args(match[2])]
    return match[1], names


def assigned_before(lines, stacks, start, end, name, head):
    """`name` was assigned before line `head` on every path that reaches it with ret TRUE: an
    assignment in the same or an enclosing block, or a construct that assigns it on every exit
    with ret TRUE (the decoding switch of an ENUMERATED field, whose default arm fails)."""
    for n, _ in local_assignments(lines, start, end, name):
        if n < head and stacks[n] == stacks[head][:len(stacks[n])]:
            return True
    for number in range(start + 1, head):
        last = assigns_on_every_exit(lines, stacks, end, number, name)
        if last is not None and last < head and runs_after(stacks, number, last, head):
            return True
    return False


def holds_only(lines, start, end, name, allowed):
    """The local `name` (declared without initializer) is assigned only values of `allowed`."""
    if not any(re.match(r"^\s*[\w]+\s+" + re.escape(name) + r"\s*;", lines[n - 1]) for n in range(start, end + 1)):
        return False
    assignments = local_assignments(lines, start, end, name)
    return bool(assignments) and all(value in allowed for _, value in assignments)


def precedes_unconditionally(lines, stacks, start, first_head, first_end, later):
    """The construct first_head .. first_end ran before line `later` on every path that reaches
    it: it ends before `later`, and each block holding it that does not hold `later` is an
    `if (ret)` that nothing can have set FALSE since ret was last known TRUE (its declaration,
    or the opening of the innermost `if (ret)` holding both), as after the one-item decoding of
    a determinant (coverage step 14c3)."""
    if first_end >= later:
        return False
    shared = {x[0] for x in stacks[later]}
    # ret is TRUE at the start of the function and inside the innermost shared `if (ret)` block
    anchors = [x[0] for x in stacks[first_head] if x[0] in shared and guard(x) == ("ret",)]
    anchor = anchors[-1] if anchors else start
    for block in stacks[first_head]:
        if block[0] in shared:
            continue
        if guard(block) != ("ret",):
            return False
        if any(RET_SET.search(code_only(lines[n - 1])) and not re.search(r"\bflag\s+ret\s*=", lines[n - 1])
               for n in range(anchor + 1, block[0])):
            return False
    return True


def ref_holds_labels(lines, enums, call, arg, labels, depth):
    """At the call on line `call`, the AcnInsertedFieldRef argument `arg` holds one of `labels`:
    `&L` with L a local ref of the caller whose every value assignment stores a label after
    the determinant's local was decoded (`L.value = (asn1SccUint)T;` with T holding only enum
    items whose values are labels, or a `switch (T)` with a case per value of T storing a label),
    the call running after it with ret TRUE; or a ref parameter of the caller, for which every
    call of the caller is checked the same way."""
    region = function_region(lines, call)
    if region is None or depth > 8:
        return False
    start, end = region
    stacks = block_stacks(lines, start, end)
    stacks["lines"] = lines
    local = re.fullmatch(r"&\(?(\w+)\)?", arg)
    if local is None:
        params = ref_parameters(lines[start - 1])
        if params is None or arg not in params[1] or not re.search(r"AcnInsertedFieldRef\s*\*\s*" + re.escape(arg) + r"\b",
                                                                     lines[start - 1]):
            return False
        return all_calls_hold_labels(lines, enums, params[0], params[1].index(arg), labels, depth + 1)
    ref = local[1]
    if not any(re.match(r"^\s*AcnInsertedFieldRef\s+" + re.escape(ref) + r"\s*=\s*\{\s*0\s*\}\s*;", lines[n - 1])
               for n in range(start, call)):
        return False
    stores = local_assignments(lines, start, end, ref + ".value")
    if not stores:
        return False
    item_constants = {c for c, v in enums.items() if v in labels}
    for n, value in stores:
        cast = re.fullmatch(r"\(asn1SccUint\)\(?(\w+)\)?", norm(value))
        if cast:
            source = cast[1]
            if not holds_only(lines, start, end, source, item_constants):
                return False
            if not assigned_before(lines, stacks, start, end, source, n):
                return False
            if not (runs_after(stacks, n, n, call) or precedes_unconditionally(lines, stacks, start, n, n, call)):
                return False
            continue
        if value not in labels:
            return False
        # a case of `switch (T)` that stores a literal: every value T can hold has a case, every case stores a label
        head = next((h for h in range(n - 1, start, -1) if re.match(r"^\s*switch\s*\(", lines[h - 1])), None)
        body = switch_body(lines, head, end) if head else None
        if body is None or not re.fullmatch(r"\w+", body[0]) or body[2] < n:
            return False
        source, cases = body[0], body[3]
        possible = {v for _, v in local_assignments(lines, start, end, source)}
        if not possible or not possible <= set(cases) or not holds_only(lines, start, end, source, set(cases)):
            return False
        stored = {v for m, v in stores if head < m <= body[2]}
        if not stored <= labels or not assigned_before(lines, stacks, start, end, source, head):
            return False
        if not (runs_after(stacks, head, body[2], call) or precedes_unconditionally(lines, stacks, start, head, body[2], call)):
            return False
    return True


def all_calls_hold_labels(lines, enums, name, index, labels, depth):
    """Every call of the function `name` in the file passes, as argument `index`, a ref that
    holds one of `labels` (ref_holds_labels); at least one call."""
    calls = [n for n, text in enumerate(lines, 1)
             if not text.startswith("flag ") and call_arguments(code_only(text), name) is not None]
    if not calls:
        return False
    for n in calls:
        args = call_arguments(code_only(lines[n - 1]), name)
        if args is None or index >= len(args) or not ref_holds_labels(lines, enums, n, args[index], labels, depth):
            return False
    return True


def cov009(lines, first, headers=()):
    """ASN1SCC-COV-009: the statement is in the `default:` arm of a switch on `P->value`, P an
    AcnInsertedFieldRef parameter of an --acn-v2 specialised decoder, and every call of the
    decoder in the file passes a ref that holds one of the switch's integer labels
    (all_calls_hold_labels): its determinant was decoded as an ENUMERATED item before the call."""
    head = owning_switch(lines, first)
    region = function_region(lines, first)
    if head is None or region is None:
        return False
    start, end = region
    header = lines[start - 1]
    if "_Decode" not in header or "AcnInsertedFieldRef" not in header:
        return False
    body = switch_body(lines, head, end)
    selector = re.fullmatch(r"(\w+)->value", body[0]) if body else None
    params = ref_parameters(header)
    if selector is None or params is None or selector[1] not in params[1]:
        return False
    labels = set(body[3])
    if not labels or not all(re.fullmatch(r"\d+", label) for label in labels):
        return False
    enums = enum_values(list(headers) + [lines])
    return all_calls_hold_labels(lines, enums, params[0], params[1].index(selector[1]), labels, 0)

# ASN1SCC-COV-009 in Ada (coverage step 14g, K3): the `when others` arm of the `case P.Value is` of an --acn-v2
# specialised CHOICE decoder. The caller stores the value of an Ada ENUMERATED local (`R.Value :=
# Asn1UInt(T'Enum_Rep(L))`, or a case expression over L with one value per item), L is assigned an item on every
# path of the field's decoding, and the call runs only after the store.
ADA_REF_TYPE = r"adaasn1rtl\.encoding\.acn\.AcnInsertedFieldRef"


def ada_params(header):
    """(name, [parameter names]) of a single-line Ada procedure header, or None."""
    match = re.match(r"^\s*procedure\s+(\w+)\s*\((.*)\)\s*$", ada_code(header), re.I)
    if not match:
        return None
    names = []
    for part in match[2].split(";"):
        names += [n.strip() for n in part.split(":")[0].split(",")]
    return match[1], names


def ada_ref_params(header):
    """Names of the AcnInsertedFieldRef `in out` parameters of a procedure header."""
    return re.findall(r"(\w+)\s*:\s*in out " + ADA_REF_TYPE, header, re.I)


def ada_procedure_regions(lines):
    """[(start, end, name)] of the procedure bodies of a source (line numbers of header and `end name;`)."""
    regions, current = [], None
    for number, line in enumerate(lines, 1):
        match = re.match(r"^procedure\s+(\w+)\s*\(.*\)\s*$", line, re.I)
        if match and number < len(lines) and lines[number].strip().lower() == "is":
            current = (number, match[1])
        elif current and re.match(r"^end\s+" + re.escape(current[1]) + r"\s*;", line, re.I):
            regions.append((current[0], number, current[1]))
            current = None
    return regions


def ada_call_arguments(text, name):
    """The arguments of the call of `name` (possibly qualified with a package) on an Ada line, or None."""
    match = re.search(r"(?<!\w)" + re.escape(name) + r"\s*\(", text, re.I)
    if not match or re.match(r"^\s*procedure\b", text, re.I):
        return None
    depth, start = 1, match.end()
    for index in range(start, len(text)):
        depth += {"(": 1, ")": -1}.get(text[index], 0)
        if depth == 0:
            return split_args(text[start:index])
    return None


def ada_indent(text):
    return len(text) - len(text.lstrip())


def ada_statements(body):
    """Statements of an Ada statement list: ("line", text), ("if", [arms], has_else) or ("case", [arms]),
    each arm a statement list (raw lines); comments and blank lines left out."""
    lines = [x for x in body if ada_code(x).strip()]
    out, i = [], 0
    while i < len(lines):
        text = ada_code(lines[i]).strip()
        compound = re.match(r"(if|case)\b", text, re.I) and (text.lower().endswith(" then") or text.lower().endswith(" is"))
        if not compound:
            out.append(("line", text))
            i += 1
            continue
        level = ada_indent(lines[i])
        is_case = text.lower().startswith("case")
        arms, current, has_else, j = [], None, False, i + 1
        if not is_case:
            current = []
        while j < len(lines):
            t = ada_code(lines[j]).strip()
            if ada_indent(lines[j]) <= level + (4 if is_case else 0) and re.match(r"(elsif|else|when|end\s+(if|case)\s*;)", t, re.I):
                if re.match(r"end\s+(if|case)\s*;", t, re.I) and ada_indent(lines[j]) == level:
                    if current is not None:
                        arms.append(current)
                    j += 1
                    break
                if is_case and re.match(r"when\b", t, re.I):
                    if current is not None:
                        arms.append(current)
                    rest = re.sub(r"^when\b.*?=>", "", t, flags=re.I).strip()
                    current = [rest] if rest else []
                    j += 1
                    continue
                if not is_case and ada_indent(lines[j]) == level and re.match(r"(elsif|else)\b", t, re.I):
                    arms.append(current)
                    current = []
                    has_else = has_else or t.lower() == "else"
                    j += 1
                    continue
            if current is not None:
                current.append(lines[j])
            j += 1
        out.append(("case", arms) if is_case else ("if", arms, has_else))
        i = j
    return out


def ada_assigns(statements, name):
    """The statement list assigns `name` on every path (an if needs an else; a case is complete in Ada)."""
    for statement in statements:
        if statement[0] == "line":
            if re.match(r"^" + re.escape(name) + r"\s*:=", statement[1], re.I):
                return True
        elif statement[0] == "case" or statement[2]:
            arms = statement[1]
            if arms and all(ada_assigns(ada_statements(arm), name) for arm in arms):
                return True
    return False


def ada_enum_values(specs, type_name):
    """The representation values of the Ada enumeration type `type_name` (its `for T use (...)` clause, else the
    positions), from the unit's sources; None when not found."""
    text = "\n".join("\n".join(lines) for lines in specs)
    name = re.escape(type_name)
    rep = re.search(r"\bfor\s+" + name + r"\s+use\s*\((.*?)\)\s*;", text, re.I | re.S)
    if rep:
        return {v.strip() for v in re.findall(r"=>\s*(-?\d+)", rep[1])}
    decl = re.search(r"\btype\s+" + name + r"\s+is\s*\((.*?)\)", text, re.I | re.S)
    if decl:
        return {str(i) for i in range(len([x for x in decl[1].split(",") if x.strip()]))}
    return None


def ada_never_writes(bodies, name, index, depth):
    """The procedure `name` does not write the Value of its parameter number `index` (nor passes it to a
    procedure that may)."""
    body = bodies.get(name)
    params = ada_params(body[0]) if body else None
    if params is None or index >= len(params[1]) or depth > 8:
        return False
    param = params[1][index]
    for text in body[1:]:
        code = ada_code(text)
        if re.search(r"(?<![\w.])" + re.escape(param) + r"\.Value\s*:=", code, re.I):
            return False
        if re.search(r"[(,]\s*" + re.escape(param) + r"\.Value\s*[,)]", code, re.I):
            return False
        for callee in re.findall(r"(\w+)\s*\(", code):
            args = ada_call_arguments(code, callee)
            if args and param in args and not ada_never_writes(bodies, callee, args.index(param), depth + 1):
                return False
    return True


def ada_ref_holds_labels(sources, specs, bodies, src, call, arg, labels, depth):
    """At the call on line `call` of source `src`, the ref argument `arg` holds one of `labels` (see above)."""
    lines = sources[src]
    region = next(((s, e, n) for s, e, n in ada_procedure_regions(lines) if s < call < e), None)
    if region is None or depth > 8:
        return False
    start, end, caller = region
    if arg in ada_ref_params(lines[start - 1]):
        params = ada_params(lines[start - 1])
        return ada_all_calls_hold_labels(sources, specs, bodies, caller, params[1].index(arg), labels, depth + 1)
    begin = next((n for n in range(start + 1, end) if lines[n - 1].strip().lower() == "begin"), None)
    if begin is None or not re.match(r"^\s*\w+\s*$", arg) or not any(
            re.match(r"^\s*" + re.escape(arg) + r"\s*:\s*" + ADA_REF_TYPE + r"\s*:=\s*\(others => <>\)\s*;", lines[n - 1], re.I)
            for n in range(start + 1, begin)):
        return False
    stores = []
    for n in range(begin + 1, end):
        code = ada_code(lines[n - 1])
        if not re.search(r"(?<![\w.])" + re.escape(arg) + r"\b", code, re.I):
            continue
        if re.match(r"^\s*" + re.escape(arg) + r"\.Value\s*:=", code, re.I):
            stores.append(n)
            continue
        # any other use: an argument of a call whose callee does not write its Value
        callees = [c for c in re.findall(r"([\w.]*\w)\s*\(", code)]
        used = False
        for callee in callees:
            short = callee.split(".")[-1]
            args = ada_call_arguments(code, short)
            if args and arg in args:
                used = True
                if not ada_never_writes(bodies, short, args.index(arg), 0):
                    return False
        if not used:
            return False
    if not stores:
        return False
    for n in stores:
        # the stored values: Enum_Rep of an enumeration local, or a case expression over one with literal values
        text, k = ada_code(lines[n - 1]).strip(), n
        while not text.endswith(";") and k < end:
            text += " " + ada_code(lines[k]).strip()
            k += 1
        rep = re.fullmatch(re.escape(arg) + r"\.Value := adaasn1rtl\.Asn1UInt\(([\w.]+)'Enum_Rep\((\w+)\)\);", text, re.I)
        case = re.fullmatch(re.escape(arg) + r"\.Value := \(case (\w+) is (.*)\);", text, re.I)
        if rep:
            local, values = rep[2], ada_enum_values(specs + [lines], rep[1].split(".")[-1])
        elif case:
            local = case[1]
            arms = [a.strip() for a in case[2].split(",")]
            values = set()
            for a in arms:
                value = re.fullmatch(r"when [\w.]+ => adaasn1rtl\.Asn1UInt\((\d+)\)", a, re.I)
                if not value:
                    return False
                values.add(value[1])
        else:
            return False
        if values is None or not values or not values <= labels:
            return False
        # L is a local of the caller, declared without initializer with a type (an enumeration: Enum_Rep, case)
        if not any(re.match(r"^\s*" + re.escape(local) + r"\s*:\s*[\w.]+\s*;", lines[m - 1], re.I) for m in range(start + 1, begin)):
            return False
        # the store's statement (alone in an `if result.Success then` block, or a plain line), the list holding it
        indent = ada_indent(lines[n - 1])
        guard_line = n - 1 if re.match(r"^\s*if result\.Success then\s*$", lines[n - 2], re.I) else None
        if guard_line is not None:
            close = next((m for m in range(n + 1, end) if ada_indent(lines[m - 1]) <= indent - 4 and ada_code(lines[m - 1]).strip()), None)
            if close is None or not re.match(r"^\s*end if;\s*$", lines[close - 1], re.I):
                return False
            first_line, last_line, level = guard_line, close, ada_indent(lines[guard_line - 1])
        else:
            first_line, last_line, level = n, k if k > n else n, indent
        # L is assigned before the statement on every path, by the statements before it in the same list
        list_start = next((m for m in range(first_line - 1, begin, -1)
                           if ada_code(lines[m - 1]).strip() and ada_indent(lines[m - 1]) < level), begin)
        if not ada_assigns(ada_statements(lines[list_start:first_line - 1]), local):
            return False
        # the call runs only after the store: R1 (guarded store) the call is inside the `if result.Success then`
        # block that follows the store's block directly; R2 (plain store) the call follows in the same list
        nxt = next((m for m in range(last_line + 1, end) if ada_code(lines[m - 1]).strip()), None)
        if nxt is None:
            return False
        if guard_line is not None:
            if not (re.match(r"^\s*if result\.Success then\s*$", lines[nxt - 1], re.I) and ada_indent(lines[nxt - 1]) == level):
                return False
            block_end = next((m for m in range(nxt + 1, end) if ada_code(lines[m - 1]).strip() and ada_indent(lines[m - 1]) <= level), None)
            if block_end is None or not (nxt < call < block_end):
                return False
        else:
            if not (last_line < call and all(ada_indent(lines[m - 1]) >= level or not ada_code(lines[m - 1]).strip()
                                              for m in range(last_line + 1, call + 1))):
                return False
            if any(re.match(r"^\s*(return|exit|goto)\b", ada_code(lines[m - 1]), re.I) for m in range(last_line + 1, call)):
                return False
    return True


def ada_all_calls_hold_labels(sources, specs, bodies, name, index, labels, depth):
    """Every call of the procedure `name` in the unit's sources passes, as argument `index`, a ref holding one
    of `labels`; at least one call."""
    found = False
    for src, lines in enumerate(sources):
        for number, text in enumerate(lines, 1):
            args = ada_call_arguments(ada_code(text), name)
            if args is None:
                continue
            found = True
            if index >= len(args):
                return False
            if not ada_ref_holds_labels(sources, specs, bodies, src, number, args[index], labels, depth):
                return False
    return found


def cov009_ada(lines, first, specs=(), sources=()):
    """ASN1SCC-COV-009 in Ada: the statement is in the `when others` arm of `case P.Value is`, P an
    AcnInsertedFieldRef parameter of an --acn-v2 specialised decoder with integer labels, and every call of the
    decoder in the unit passes a ref holding one of the labels (ada_ref_holds_labels)."""
    others = None
    for number in range(first, max(first - 3, 0), -1):
        text = ada_code(lines[number - 1])
        if re.match(r"^\s*when\s+others\s*=>", text, re.I):
            others = number
            break
        if number != first and ada_code(lines[number - 1]).strip():
            return False
    if others is None:
        return False
    head, depth, labels = others - 1, 0, set()
    while head > 0:
        text = ada_code(lines[head - 1])
        if re.match(r"^\s*end\s+case\s*;", text, re.I):
            depth += 1
        elif re.match(r"^\s*case\b.*\bis\s*$", text, re.I):
            if depth == 0:
                break
            depth -= 1
        elif depth == 0:
            arm = re.match(r"^\s*when\s+(.*?)\s*=>", text, re.I)
            if arm:
                labels |= {x.strip() for x in arm[1].split("|")}
        head -= 1
    selector = re.match(r"^\s*case\s+(\w+)\.Value\s+is\s*$", ada_code(lines[head - 1]), re.I) if head else None
    region = next(((s, e, n) for s, e, n in ada_procedure_regions(lines) if s < first < e), None)
    if selector is None or region is None or "_Decode" not in region[2]:
        return False
    if not labels or not all(re.fullmatch(r"\d+", label) for label in labels):
        return False
    refs = ada_ref_params(lines[region[0] - 1])
    params = ada_params(lines[region[0] - 1])
    if selector[1] not in refs or params is None:
        return False
    all_sources = [list(lines)] + [list(s) for s in sources]
    bodies = function_bodies(all_sources, "Ada")
    return ada_all_calls_hold_labels(all_sources, [list(s) for s in specs], bodies, region[2],
                                     params[1].index(selector[1]), labels, 0)


# RTL decoders whose postcondition bounds the value on success: the uPER
# constrained whole numbers (Result and IntVal in MinVal .. MaxVal) and the ACN
# fixed-size integers (Result.Success and IntVal in minVal .. maxVal).
ADA_RTL_DECODE = (r"\b(?:UPER_Dec_Constraint(?:Pos)?WholeNumber(?:U?Int(?:8|16|32))?|Dec_Constraint(?:Pos)?WholeNumber"
                  r"|Acn_Dec_(?:Int|UInt)_\w*ConstSize\w*)"
                  r"\s*\(\s*bs\s*,\s*{var}\s*,\s*(-?\d+)\s*,\s*(-?\d+)\s*(?:,\s*\d+\s*)?,"
                  r"\s*result(?:\.Success)?\s*\)")


# Coverage step 14c2a: the RTL _FullRange twins have no Result and cannot fail. UPER_Dec_Constraint[Pos]WholeNumber_FullRange
# reads nBits bits and returns min + that value (min .. min + 2^nBits - 1); Acn_Dec_Int_PositiveInteger_ConstSize<w>_FullRange
# reads the w bits of its width (the nBits argument of the form without width) and returns 0 .. 2^w - 1.
ADA_RTL_FULLRANGE = (r"\b(?:UPER_Dec_Constraint(?:Pos)?WholeNumber_FullRange(?:U?Int(?:8|16|32))?"
                     r"\s*\(\s*bs\s*,\s*{var}\s*,\s*(?P<min>-?\d+)\s*,\s*(?P<bits>\d+)\s*\)"
                     r"|Acn_Dec_Int_PositiveInteger_ConstSize(?:_(?P<width>8)|_(?:big|little)_endian_(?P<ewidth>16|32|64))?"
                     r"_FullRange(?:U?Int(?:8|16|32))?\s*\(\s*bs\s*,\s*{var}\s*(?:,\s*(?P<nbits>\d+)\s*)?\))")


def full_range_bounds(found):
    """min .. max returned by the _FullRange twin call `found` (ADA_RTL_FULLRANGE)."""
    if found["bits"] is not None:
        low = int(found["min"])
        return low, low + 2 ** int(found["bits"]) - 1
    bits = found["width"] or found["ewidth"] or found["nbits"]
    return (0, 2 ** int(bits) - 1) if bits is not None else None


def ada_code(text):
    """An Ada line without its comment."""
    return re.sub(r"--.*$", "", text)


def cov001_ada_absent(lines, first):
    """ASN1SCC-COV-001 in Ada, ALWAYS ABSENT alternatives (coverage step 14g, K2): the statement is in an arm
    `when N =>` of `case <index_range>(X) is`, entered only under `if result.Success AND X >= 0 AND X <= M then`
    on the line above, with N > M. Cycle 15t-a: or the line above reads X with the RTL twin
    `UPER_Dec_ConstraintWholeNumber_FullRange(bs, X, 0, k)` (no guard: its Post gives X in 0 .. 2^k - 1, the index of
    the 2^k present alternatives), with N > 2^k - 1."""
    arm = None
    for number in range(first, max(first - 3, 0), -1):
        match = re.match(r"^\s*when\s+(\d+)\s*=>", ada_code(lines[number - 1]), re.I)
        if match:
            arm = (number, int(match[1]))
            break
        if number != first and ada_code(lines[number - 1]).strip():
            return False
    if arm is None:
        return False
    head, depth = arm[0] - 1, 0
    while head > 0:
        text = ada_code(lines[head - 1])
        if re.match(r"^\s*end\s+case\s*;", text, re.I):
            depth += 1
        elif re.match(r"^\s*case\b.*\bis\s*$", text, re.I):
            if depth == 0:
                break
            depth -= 1
        head -= 1
    # the selector is the conversion to the CHOICE's index subtype (<td.index_range>, possibly package-qualified and
    # with the name-collision suffix _<n>), not any function call
    case = re.match(r"^\s*case\s+(?:\w+\.)*\w*_index_range(?:_\d+)?\((\w+)\)\s+is\s*$", ada_code(lines[head - 1]), re.I) if head > 1 else None
    if not case:
        return False
    above = ada_code(lines[head - 2])
    guard = re.match(r"^\s*if\s+result\.Success\s+AND\s+" + re.escape(case[1]) + r"\s*>=\s*0\s+AND\s+" +
                     re.escape(case[1]) + r"\s*<=\s*(\d+)\s+then\s*$", above, re.I)
    if guard:
        return arm[1] > int(guard[1])
    full = re.match(r"^\s*(?:\w+\.)*UPER_Dec_ConstraintWholeNumber_FullRange\s*\(\s*bs\s*,\s*" + re.escape(case[1]) +
                    r"\s*,\s*0\s*,\s*(\d+)\s*\)\s*;\s*$", above, re.I)
    return bool(full) and arm[1] > 2 ** int(full[1]) - 1


def cov001_ada(lines, first):
    """ASN1SCC-COV-001 in Ada: the statement is in the `when others` arm of a
    `case X is` whose selector was just decoded by an RTL procedure with the
    postcondition `Result and X in min .. max` (the case in its success branch),
    or by a _FullRange twin that cannot fail and returns min .. max (14c2a),
    and whose own choices are exactly min..max."""
    others = None
    for number in range(first, max(first - 4, 0), -1):
        text = ada_code(lines[number - 1])
        if re.match(r"^\s*when\s+others\s*=>", text, re.I):
            others = number
            break
        if re.match(r"^\s*(when\b|end\s+case\b)", text, re.I) and number != first:
            return False
    if others is None:
        return False
    head, depth = others - 1, 0
    while head > 0:
        text = ada_code(lines[head - 1])
        if re.match(r"^\s*end\s+case\s*;", text, re.I):
            depth += 1
        elif re.match(r"^\s*case\b.*\bis\s*$", text, re.I):
            if depth == 0:
                break
            depth -= 1
        head -= 1
    match = re.match(r"^\s*case\s+(\w+)\s+is\s*$", ada_code(lines[head - 1]), re.I) if head else None
    if not match:
        return False
    var = match[1]
    decode = re.compile(ADA_RTL_DECODE.format(var=re.escape(var)), re.I)
    full = re.compile(ADA_RTL_FULLRANGE.format(var=re.escape(var)), re.I)
    assigned = re.compile(r"(?<![\w.])" + re.escape(var) + r"\s*:=", re.I)
    bounds, full_range = None, False
    for number in range(head - 1, max(head - 5, 0), -1):
        text = ada_code(lines[number - 1])
        found = decode.search(text)
        if found:
            bounds = int(found[1]), int(found[2])
            break
        found = full.search(text)
        if found:
            bounds, full_range = full_range_bounds(found), True
            break
        if assigned.search(text):
            return False
    if bounds is None:
        return False
    # The case must sit in the success branch of that decode (a _FullRange twin cannot fail).
    if not full_range and not any(re.match(r"^\s*if\s+result\.Success\s+then\s*$", ada_code(lines[n - 1]), re.I)
               for n in range(number + 1, head)):
        return False
    depth, labels = 0, []
    for number in range(head + 1, others):
        text = ada_code(lines[number - 1])
        if depth == 0:
            choice = re.match(r"^\s*when\s+(.*?)\s*=>", text, re.I)
            if choice:
                values = [v.strip() for v in choice[1].split("|")]
                if not all(re.fullmatch(r"-?\d+", v) for v in values):
                    return False  # a non-numeric choice: not the decoded-value shape
                labels += [int(v) for v in values]
        if re.match(r"^\s*case\b.*\bis\s*$", text, re.I):
            depth += 1
        elif re.match(r"^\s*end\s+case\s*;", text, re.I):
            depth -= 1
    return depth == 0 and covers(sorted(labels), bounds)


# ASN1SCC-COV-010 (coverage step 14e, E5 B): the "contents read past the region" check of an --acn-v2
# OCTET STRING CONTAINING region decoder whose contents end with a 'size deduced' part. The region sets
# the deduced end of the stream (C unusedTailBits, Ada End_Bit_Pos) around the contents; the contents
# (inline, or decoders they call, in any source of the unit) contain a deduced decoding that reads it,
# not inside a nested region. That the deduced part is on every path is the front end's rules R1-R3.
COV010 = {
    "c": {
        "check": re.compile(r"^\s*if \(ret && pBitStrm->currentByte \* 8L \+ pBitStrm->currentBit > "
                            r"acn_expected_end \* 8L \+ acn_end_bit\) \{"),
        "set": re.compile(r"^\s*pBitStrm->unusedTailBits = \(8 - acn_end_bit\) % 8;"),
        "restore": re.compile(r"^\s*pBitStrm->unusedTailBits = acn_saved_tail_bits;"),
        "deduced": re.compile(r"\bded_(?:avail_bits|budget_end) = \(?pBitStrm->count \* 8L - pBitStrm->unusedTailBits"),
        # a nested region (OCTET or BIT STRING CONTAINING) limits count and restores it
        "nest_open": re.compile(r"^\s*pBitStrm->count = acn_(?:expected_end|end_byte) \+"),
        "nest_close": re.compile(r"^\s*pBitStrm->count = acn_saved_count;"),
        "call": re.compile(r"\b(\w+_ACN_Decode)\s*\("),
        "inside": re.compile(r"^\s*(/\*.*\*/|ret = FALSE;.*|\*pErrCode = \w+;.*)$"),
    },
    "Ada": {
        "check": re.compile(r"^\s*if result\.Success and then bs\.Current_Bit_Pos > acn_expected_end then", re.I),
        "set": re.compile(r"^\s*bs\.End_Bit_Pos := acn_expected_end;"),
        "restore": re.compile(r"^\s*bs\.End_Bit_Pos := acn_saved_end;"),
        "deduced": re.compile(r"\bDed_(?:Avail_Bits|Budget_End) : constant Integer := \(?bs\.End_Bit_Pos"),
        "nest_open": re.compile(r"^\s*bs\.End_Bit_Pos := acn_expected_end;"),
        "nest_close": re.compile(r"^\s*bs\.End_Bit_Pos := acn_saved_end;"),
        "call": re.compile(r"\b(\w+_ACN_Decode_aux)\s*\(", re.I),
        "inside": re.compile(r"^\s*(--.*|pragma Annotate.*|result := \w+\.ASN1_RESULT'\(Success => False.*)$", re.I),
    },
}


def function_bodies(sources, language):
    """{name: lines of its body} of the decoders defined in the unit's sources."""
    bodies = {}
    for lines in sources:
        name, start = None, 0
        for number, line in enumerate(lines):
            if language == "c":
                match = re.match(r"^flag (\w+)\(.*\)\s*$", line)
                if match:
                    name, start = match[1], number
                elif name and line.startswith("}"):
                    bodies[name] = lines[start:number + 1]
                    name = None
            else:
                match = re.match(r"^\s*procedure (\w+)\s*\(.*\)\s*$", line, re.I) or \
                        re.match(r"^\s*procedure (\w+)\s*\(", line, re.I)
                if match and not line.rstrip().endswith(";"):
                    name, start = match[1], number
                elif name and re.match(r"^\s*end\s+" + re.escape(name) + r"\s*;", line, re.I):
                    bodies[name] = lines[start:number + 1]
                    name = None
    return bodies


FAILS = re.compile(r"\bret = FALSE;|Success => [Ff]alse|^\s*\*pErrCode = ERR_\w+;")


def c_top_statements(body):
    """Top-level statements of a C block: ("line", [line]) or ("select", [arm lines, ...]) for an
    if / else if / else chain with an else part or a switch (the arms' code, labels and braces left out)."""
    out, i, n = [], 0, len(body)

    def block(start):
        # lines of the brace block opened on body[start] (or on the next line), and the index after it
        depth, j, lines = 0, start, []
        opened = False
        while j < n:
            text = body[j]
            depth += text.count("{") - text.count("}")
            if text.count("{"):
                opened = True
            if j != start:
                lines.append(text)
            j += 1
            if opened and depth <= 0:
                return lines[:-1] if lines and lines[-1].strip().startswith("}") else lines, j
        return lines, j

    while i < n:
        text = body[i].strip()
        if re.match(r"if\s*\(", text):
            arms = []
            lines, i = block(i)
            arms.append(lines)
            while i < n and re.match(r"(\}\s*)?else\b", body[i].strip()):
                lines, i = block(i)
                arms.append(lines)
            if len(arms) == 1:
                out += [("line", [x]) for x in arms[0]]
            else:
                out.append(("select", arms))
        elif re.match(r"switch\s*\(", text):
            lines, i = block(i)
            arms, current = [], None
            for x in lines:
                if re.match(r"^\s*case\b.*:", x):
                    current = []
                    arms.append(current)
                elif re.match(r"^\s*default\s*:", x):
                    current = []
                    arms.append(current)
                elif current is not None:
                    current.append(x)
            out.append(("select", arms))
        else:
            out.append(("line", [body[i]]))
            i += 1
    return out


def ada_top_statements(body):
    """As c_top_statements for Ada: if / elsif / else chains with an else part and case statements."""
    out, i, n = [], 0, len(body)
    opener = re.compile(r"^\s*(if\b|case\b.*\bis\s*$|declare\b|(for|while)\b.*\bloop\s*$|loop\s*$)", re.I)
    closer = re.compile(r"^\s*end(\s+(if|case|loop))?\s*;", re.I)

    def code(x):
        return ada_code(x).strip()

    while i < n:
        text = code(body[i])
        if re.match(r"(if|case)\b", text, re.I):
            is_case = text.lower().startswith("case")
            arms, current, depth, j = [], [], 0, i
            while j < n:
                t = code(body[j])
                if depth == 1 and not is_case and re.match(r"(elsif\b|else\b)", t, re.I):
                    arms.append(current)
                    current = []
                elif depth == 1 and is_case and re.match(r"when\b", t, re.I):
                    if j != i + 1 or current:
                        arms.append(current)
                    current = []
                elif closer.match(t) and depth == 1:
                    arms.append(current)
                    j += 1
                    break
                else:
                    if j != i:
                        current.append(body[j])
                    if opener.match(t) and not re.search(r"\bend\b", t, re.I):
                        depth += 1
                    elif closer.match(t):
                        depth -= 1
                if j == i:
                    depth = 1
                j += 1
            i = j
            arms = [a for a in arms if a or not is_case]
            if is_case:
                out.append(("select", arms[1:] if arms and not arms[0] else arms))
            elif len(arms) == 1:
                out += [("line", [x]) for x in arms[0]]
            else:
                out.append(("select", arms))
        else:
            out.append(("line", [body[i]]))
            i += 1
    return out


def reads_deduced_end(body, pattern, bodies, depth, seen, language):
    """A deduced decoding on every path of body that does not fail: in a top-level statement (or a
    decoder it calls), or in every arm of a selection (CHOICE) that does not fail; code inside the
    nested regions of body (another CONTAINING) does not count."""
    nested = 0
    statements = c_top_statements(body) if language == "c" else ada_top_statements(body)
    for kind, parts in statements:
        if kind == "select":
            if nested == 0:
                live = [arm for arm in parts if not (arm and all(FAILS.search(x) or not x.strip() or
                                                                  x.strip().startswith(("/*", "--")) for x in arm))]
                if live and all(reads_deduced_end(arm, pattern, bodies, depth, set(seen), language) for arm in live):
                    return True
            continue
        line = parts[0]
        if pattern["nest_open"].match(line):
            nested += 1
            continue
        if pattern["nest_close"].match(line):
            nested = max(nested - 1, 0)
            continue
        if nested:
            continue
        if pattern["deduced"].search(line):
            return True
        if depth > 0:
            for callee in pattern["call"].findall(line):
                if callee in bodies and callee not in seen:
                    seen.add(callee)
                    if reads_deduced_end(bodies[callee], pattern, bodies, depth - 1, seen, language):
                        return True
    return False


def cov010(lines, first, language, sources=()):
    """ASN1SCC-COV-010: the statement is in the block of the "contents read past the region"
    check of an --acn-v2 OCTET STRING CONTAINING region decoder that sets the deduced end of the
    stream around contents which read it (a 'size deduced' decoding, outside nested regions)."""
    pattern = COV010["c" if language == "c" else "Ada"]
    head = None
    for number in range(first - 1, max(first - 5, 0), -1):
        if pattern["check"].match(lines[number - 1]):
            head = number
            break
        if not pattern["inside"].match(lines[number - 1]):
            return False
    if head is None:
        return False
    restore = next((n for n in range(head - 1, max(head - 4, 0), -1) if pattern["restore"].match(lines[n - 1])), None)
    if restore is None:
        return False
    start = None
    for number in range(restore - 1, 0, -1):
        text = lines[number - 1]
        if pattern["set"].match(text):
            start = number
            break
        if pattern["restore"].match(text) or (language == "c" and C_FUNCTION.match(text) and not text[:1].isspace()):
            return False
    if start is None:
        return False
    bodies = function_bodies([list(lines)] + [list(s) for s in sources], "c" if language == "c" else "Ada")
    # the contents between the set and the restore; a nested region inside them is skipped. Ada: OCTET and BIT
    # STRING regions alike (both set End_Bit_Pos to the exact end bit of the region, coverage step 14e E5 D)
    return reads_deduced_end(lines[start:restore - 1], pattern, bodies, 6, set(), "c" if language == "c" else "Ada")


# ASN1SCC-COV-011 (coverage step 14e, E5 D, Ada): the "region does not fit the stream" arm of an --acn-v2 OCTET
# STRING CONTAINING region with an embedded length. The length is decoded right before the check within the SIZE
# range of the region (UPER_Dec_ConstraintWholeNumberInt fails outside min .. max); that the stream holds the region
# is the decoder precondition of the type assignment (stream of at least its maximum size, every part before the
# region read at most its maximum), not checked again on the generated text.
COV011_READ = re.compile(r"^\s*adaasn1rtl\.encoding\.uper\.UPER_Dec_ConstraintWholeNumberInt\(bs, acn_nCount, "
                         r"(\d+), (\d+), \d+, result\.Success\);", re.I)
COV011_FITS = (re.compile(r"^\s*if bs\.Current_Bit_Pos <= bs\.Size_In_Bytes \* 8 and then\s*$", re.I),
               re.compile(r"^\s*acn_nCount >= 0 and then acn_nCount <= \(bs\.Size_In_Bytes \* 8 - "
                          r"bs\.Current_Bit_Pos\) / 8\s*$", re.I))


def cov011(lines, first):
    """ASN1SCC-COV-011: the statement is in the else arm of the fits check that directly follows the decoding of
    an embedded region length (acn_nCount) within min .. max, with nothing else assigning acn_nCount."""
    indent = lambda text: len(text) - len(text.lstrip())
    els = None
    for number in range(first - 1, max(first - 4, 0), -1):
        text = lines[number - 1]
        if re.match(r"^\s*else\s*$", text, re.I):
            els = number
            break
        if not re.match(r"^\s*(--.*|pragma Annotate.*)$", text, re.I):
            return False
    if els is None:
        return False
    level = indent(lines[els - 1])
    head = None
    for number in range(els - 1, 0, -1):
        text = lines[number - 1]
        if not text.strip():
            continue
        if indent(text) < level:
            return False
        if indent(text) == level and COV011_FITS[0].match(text):
            head = number
            break
        if indent(text) == level and not re.match(r"^\s*(then|end;.*|declare.*|begin)\s*(--.*)?$", text, re.I):
            return False
    if head is None or head + 1 > len(lines) or not COV011_FITS[1].match(lines[head]):
        return False
    # `if result.Success then` right above, the read of acn_nCount right above that
    if head < 3 or not re.match(r"^\s*if result\.Success then\s*$", lines[head - 2], re.I):
        return False
    read = COV011_READ.match(lines[head - 3])
    return bool(read) and int(read[1]) >= 0 and int(read[1]) <= int(read[2])


# ASN1SCC-COV-012 (cycle g101-a): an Ada encoder arm for a value that the validation at the entry of the encoder rejects.
# Checked on the generated text only, never on a contract (`Pre`): the arm's `case` selector is a component path of the
# encoder's `in` parameter `val`; every way into the arm passes an entry `result := V(E); if result.Success then` (in the
# procedure itself, or, for a procedure the package specs do not declare, in every caller, recursively, with the argument
# path substituted); and a three-valued evaluation of V's body (and of the validators it calls on components of its
# value) with the selector fixed to the arm's label and the conditions on `val` of the enclosing `if` / `case` arms gives
# Success = False on every path to its `return ret;`.

ADA_VAL_PATH = re.compile(r"^val(?:\.\w+)*$")
ADA_ARG_PATH = re.compile(r"^val(?:\.\w+|\.data\(\*\))*$")   # with the symbolic SEQUENCE OF element of AdaValFacts.bounds
ADA_ARM_ITEM = re.compile(r"intVal\w*\s*:=\s*-?\d+\s*;", re.I)
ADA_ARM_ABSENT = re.compile(r"result\s*:=\s*(?:[\w.]+')?\(\s*Success\s*=>\s*false\s*,\s*ErrorCode\s*=>\s*\w+\s*\)\s*;", re.I)
ADA_PRAGMA = re.compile(r"\bpragma\s+\w+\s*(\([^;]*\))?\s*;", re.I)
ADA_COMPOUND = re.compile(r"^(if\b.*\bthen$|case\b.*\bis$|(for|while)\b.*\bloop$|loop$|declare\b)", re.I)
ADA_END = re.compile(r"^end(\s+(if|case|loop))?\s*;", re.I)


def _tv_and(a, b):
    return False if (a is False or b is False) else (True if (a is True and b is True) else None)


def _tv_or(a, b):
    return True if (a is True or b is True) else (False if (a is False and b is False) else None)


def _tv_not(a):
    return None if a is None else (not a)


def _tv_join(values):
    values = list(values)
    return values[0] if values and all(v is values[0] for v in values) else None


def _ada_literal(text):
    """An integer or enumeration literal (package prefix dropped), lower case; None for anything else."""
    text = text.strip().lower()
    if re.fullmatch(r"-?\d+", text):
        return text
    if re.fullmatch(r"[a-z]\w*(?:\.[a-z]\w*)*", text) and text.split(".")[0] not in ("val", "ret", "result") \
            and text not in ("true", "false"):
        return text.split(".")[-1]
    return None


class AdaValFacts:
    """Known values of component paths of the parameter `val` (lower case): eq[path] = literal, neq[path] = {literals}."""

    def __init__(self, literals, eq=None, neq=None, bounds=None):
        # literals: the enumeration literals the unit's specs declare; only they (and integers) are known to differ
        # from another literal of their kind (a named constant may equal another one)
        self.literals = literals
        self.eq, self.neq = dict(eq or {}), {k: set(v) for k, v in (neq or {}).items()}
        # bounds[<list>.data(*)] = the bound B with 1 <= index <= B of the symbolic element (`<list>.length` or an
        # integer; ada_element_loop_bound)
        self.bounds = dict(bounds or {})

    def copy(self):
        return AdaValFacts(self.literals, self.eq, self.neq, self.bounds)

    def add(self, path, value, equal):
        """Add `path = value` (equal) or `path /= value`; False when that contradicts the known facts."""
        if equal:
            if path in self.eq:
                return self.eq[path] == value
            if value in self.neq.get(path, ()):
                return False
            self.eq[path] = value
        elif self.eq.get(path) == value:
            return False
        else:
            self.neq.setdefault(path, set()).add(value)
        return True

    def relation(self, path, value):
        """`path = value`: True, False or None (unknown). Two different literals of the same kind differ."""
        known = self.eq.get(path)
        if known is not None:
            if known == value:
                return True
            same_kind = re.fullmatch(r"-?\d+", known) is not None and re.fullmatch(r"-?\d+", value) is not None or \
                known in self.literals and value in self.literals
            return False if same_kind else None
        return False if value in self.neq.get(path, ()) else None

    def assume(self, cond, truth):
        """The facts when the condition text `cond` has the value `truth` (a conjunction of comparisons of val paths
        with literals when true, one comparison when false; other conditions add nothing); None when impossible."""
        out = self.copy()
        atoms = ada_conjuncts(cond) if truth else [cond]
        for atom in atoms:
            atom = atom.strip()
            while atom.startswith("(") and atom.endswith(")") and balanced(atom[1:-1]):
                atom = atom[1:-1].strip()
            m = re.fullmatch(r"(val(?:\.\w+)*)\s*(=|/=)\s*(.+)", atom, re.I)
            value = _ada_literal(m[3]) if m else None
            if value is None:
                continue
            if not out.add(m[1].lower(), value, (m[2] == "=") == truth):
                return None
        return out

    def rebase(self, old, new):
        """The facts on the paths under `old`, renamed under `new` (`old` passed as the parameter `new`)."""
        def move(path):
            if path == old:
                return new
            return new + path[len(old):] if path.startswith(old + ".") else None
        bounds = {}
        for k, b in self.bounds.items():
            if move(k):
                bounds[move(k)] = b if re.fullmatch(r"\d+", b) else move(b)
        return AdaValFacts(self.literals, {move(p): v for p, v in self.eq.items() if move(p)},
                           {move(p): v for p, v in self.neq.items() if move(p)},
                           {k: b for k, b in bounds.items() if b})


def ada_conjuncts(cond):
    """The operands of a top-level `and` / `and then` chain (parentheses respected); [cond] when the top level also has
    `or` / `xor` (Ada does not mix them without parentheses: then the text is not an and-chain)."""
    cond = cond.strip()
    while cond.startswith("(") and cond.endswith(")") and balanced(cond[1:-1]):
        cond = cond[1:-1].strip()
    parts, depth, current, words = [], 0, "", re.split(r"(\(|\)|\s+)", cond)
    tokens = [w for w in words if w and not w.isspace()]
    k = 0
    while k < len(tokens):
        tok = tokens[k]
        depth += {"(": 1, ")": -1}.get(tok, 0)
        if depth == 0 and tok.lower() in ("or", "xor"):
            return [cond]
        if depth == 0 and tok.lower() == "and":
            parts.append(current)
            current = ""
            if k + 1 < len(tokens) and tokens[k + 1].lower() == "then":
                k += 1
        else:
            current += (" " if current and tok != ")" and not current.endswith("(") else "") + tok
        k += 1
    parts.append(current)
    return [p.strip() for p in parts]


ADA_TOKEN = re.compile(r"\s*(\.\.|<=|>=|/=|=>|[()=<>,;&+*/-]|'[^']*'|\"[^\"]*\"|\.?[A-Za-z_][\w.]*|\d[\w.]*|\S)")


def ada_tokens(text):
    out, pos, text = [], 0, text.strip()
    while pos < len(text):
        match = ADA_TOKEN.match(text, pos)
        if not match or not match[1]:
            return None
        out.append(match[1].lower())
        pos = match.end()
    return out


class AdaBoolExpr:
    """Three-valued evaluation of a boolean expression of a validator. Atoms: ret.Success, True / False, `P = L` /
    `P /= L` with P a component path of val and L a literal, `V(P).Success` for a validator V; anything else is unknown."""

    def __init__(self, tokens, facts, ret, validators, package):
        self.t, self.i, self.facts, self.ret = tokens, 0, facts, ret
        self.validators, self.package = validators, package

    def peek(self):
        return self.t[self.i] if self.i < len(self.t) else None

    def take(self):
        self.i += 1
        return self.t[self.i - 1] if self.i <= len(self.t) else None

    def value(self):
        v = self.expression()
        return v if self.i == len(self.t) else None

    def expression(self):
        v = self.relation()
        while self.peek() in ("and", "or", "xor"):
            op = self.take()
            if (op, self.peek()) in (("and", "then"), ("or", "else")):
                self.take()
            w = self.relation()
            v = _tv_and(v, w) if op == "and" else (_tv_or(v, w) if op == "or" else
                                                    (None if None in (v, w) else v != w))
        return v

    def relation(self):
        start = self.i
        v = self.factor()
        op = self.peek()
        if op in ("=", "/="):
            left = "".join(self.t[start:self.i])
            self.take()
            right_start = self.i
            self.factor()
            right = "".join(self.t[right_start:self.i])
            value = None
            for a, b in ((left, right), (right, left)):
                literal = _ada_literal(b)
                if ADA_VAL_PATH.match(a) and literal is not None:
                    value = self.facts.relation(a, literal)
                    break
            return value if op == "=" else _tv_not(value)
        if op in ("<", "<=", ">", ">=", "in", "not"):
            self.take()
            if self.peek() == "in":
                self.take()
            self.factor()
            while self.peek() in ("..", "+", "-", "*", "/", "&"):
                self.take()
                self.factor()
            return None
        while self.peek() in ("+", "-", "*", "/", "&"):
            self.take()
            self.factor()
            v = None
        return v

    def factor(self):
        tok = self.take()
        if tok is None:
            return None
        if tok == "not":
            return _tv_not(self.factor())
        if tok == "(":
            v = self.expression()
            if self.take() != ")":
                self.i = len(self.t) + 1
                return None
            return v
        if tok in ("true", "false"):
            return tok == "true"
        if tok == "ret.success":
            return self.ret
        if self.peek() == "(":
            self.take()
            start, depth = self.i, 1
            while self.peek() is not None and depth:
                t = self.take()
                depth += {"(": 1, ")": -1}.get(t, 0)
            arg = "".join(self.t[start:self.i - 1])
            if self.peek() == ".success":
                self.take()
                return self.validators.call(tok, arg, self.facts, self.package)
            while self.peek() is not None and self.peek().startswith("."):
                self.take()
        return None


class AdaValidators:
    """The validator bodies of a unit's Ada sources, {(package, name): body lines} (lower case keys)."""

    def __init__(self, sources):
        self.bodies, self.depth = {}, 0
        for lines in sources:
            package, name, start = None, None, 0
            for number, line in enumerate(lines):
                code = ada_code(line).strip()
                m = re.match(r"^package\s+body\s+([\w.]+)\b.*\bis$", code, re.I)
                if m:
                    package = m[1].lower()
                m = re.match(r"^function\s+(\w+)\s*\(\s*val\s*:\s*[\w.]+\s*\)\s*return\s+[\w.]+\s*(is)?$", code, re.I)
                if m and name is None:
                    following = ada_code(lines[number + 1]).strip().lower() if number + 1 < len(lines) else ""
                    if m[2] or following == "is":
                        name, start = m[1].lower(), number
                    continue
                if name and re.match(r"^end\s+" + re.escape(name) + r"\s*;", code, re.I):
                    key = (package, name)
                    # a second body with the same key is ambiguous: never evaluated
                    self.bodies[key] = None if key in self.bodies else lines[start:number + 1]
                    name = None

    def lookup(self, name, package):
        parts = name.lower().split(".")
        if len(parts) > 1:
            return (".".join(parts[:-1]), parts[-1]), self.bodies.get((".".join(parts[:-1]), parts[-1]))
        if (package, parts[0]) in self.bodies:
            return (package, parts[0]), self.bodies[(package, parts[0])]
        found = [k for k in self.bodies if k[1] == parts[0]]
        return (found[0], self.bodies[found[0]]) if len(found) == 1 else (None, None)

    def call(self, name, arg, facts, package):
        """Success of `name(arg)` for a validator `name` and a component path `arg` of val, with the facts on it."""
        key, body = self.lookup(name, package)
        if body is None or not key[1].endswith("_isconstraintvalid") or not ADA_ARG_PATH.match(arg) or self.depth > 30:
            return None
        self.depth += 1
        try:
            return self.evaluate(body, facts.rebase(arg, "val"), key[0])
        finally:
            self.depth -= 1

    def evaluate(self, body, facts, package):
        """ret.Success at every `return ret;` of a validator body: True / False when the same on every path."""
        begin = next((k for k, l in enumerate(body) if ada_code(l).strip().lower() == "begin"), None)
        if begin is None:
            return None
        outcome = self.run([l for l in body[begin + 1:-1] if ada_code(l).strip()], facts, True, package, {})
        if outcome is None or outcome[0]:
            return None          # not modelled, or a path falls off the end
        return _tv_join(outcome[2]) if outcome[2] else None

    def run(self, lines, facts, ret, package, env=None):
        """Execute a statement list from ret.Success = ret: (falls through, ret.Success after it, [returned values]),
        None when a statement cannot be modelled. env: the last value assigned to each local at this level."""
        returned, i, env = [], 0, dict(env or {})
        while i < len(lines):
            code = ada_code(lines[i]).strip()
            low = code.lower()
            if ADA_COMPOUND.match(low):
                end = self.block_end(lines, i)
                if end is None:
                    return None
                if low.startswith("if "):
                    arms = self.if_arms(lines[i:end])
                    if arms is None:
                        return None
                    live, current = [], facts
                    for cond, body in arms:
                        if current is None:
                            break
                        if cond is None:
                            out = self.run(body, current, ret, package)
                            if out is None:
                                return None
                            live.append(out)
                            current = None
                            break
                        tokens = ada_tokens(cond)
                        value = AdaBoolExpr(tokens, current, ret, self, package).value() if tokens else None
                        norm = " ".join(tokens or [])
                        if value is not False:
                            branch_ret = True if norm == "ret.success" else (False if norm == "not ret.success" else ret)
                            branch = current.assume(cond, True)
                            if branch is not None:
                                out = self.run(body, branch, branch_ret, package)
                                if out is None:
                                    return None
                                live.append(out)
                        if value is True:
                            current = None
                            break
                        if norm == "ret.success":
                            ret = False
                        elif norm == "not ret.success":
                            ret = True
                        current = current.assume(cond, False)
                    if current is not None:
                        live.append((True, ret, []))
                elif low.startswith("case "):
                    arms = self.case_arms(lines[i:end])
                    if arms is None:
                        return None
                    selector = "".join(ada_tokens(arms[0]) or [])
                    known = facts.eq.get(selector) if ADA_VAL_PATH.match(selector) else None
                    live, seen = [], set()
                    for labels, body in arms[1]:
                        branch = facts.copy()
                        if labels == ["others"]:
                            if ADA_VAL_PATH.match(selector) and \
                                    (known in seen or not all(branch.add(selector, x, False) for x in seen)):
                                continue
                        else:
                            seen |= set(labels)
                            if known is not None and known not in labels:
                                continue
                            if len(labels) == 1 and ADA_VAL_PATH.match(selector) and not branch.add(selector, labels[0], True):
                                continue
                        out = self.run(body, branch, ret, package)
                        if out is None:
                            return None
                        live.append(out)
                elif low.startswith("declare"):
                    inner = lines[i + 1:end - 1]
                    begin = next((k for k, l in enumerate(inner) if ada_code(l).strip().lower() == "begin"), None)
                    if begin is None:
                        return None
                    out = self.run(inner[begin + 1:], facts, ret, package, env)
                    if out is None:
                        return None
                    live = [out]
                else:
                    # a loop: its body may run any number of times; it must not leave the function
                    text = " ".join(ada_code(l) for l in lines[i:end]).lower()
                    if re.search(r"\b(return|goto|raise)\b", text):
                        return None
                    after = self.element_loop(lines[i:end], facts, ret, package, env)
                    live = [(True, after if after is not None else (None if re.search(r"\bret\b", text) else ret), [])]
                env = {}
                for out in live:
                    returned += out[2]
                falling = [out[1] for out in live if out[0]]
                if not falling:
                    return False, None, returned
                ret = _tv_join(falling)
                i = end
                continue
            if re.match(r"^(if|elsif|else|case|when|for|while|loop|declare|begin|end|exception|select|accept)\b", low):
                return None      # a compound statement in a form this evaluation does not parse
            stmt, i = self.statement(lines, i)
            low = stmt.lower()
            if low.startswith("pragma ") or low == "null;":
                continue
            if re.fullmatch(r"return\s+ret\s*;", low):
                return False, None, returned + [ret]
            if re.match(r"^(return|goto|raise|exit)\b", low):
                return None
            m = re.fullmatch(r"ret\.success\s*:=\s*(.*);", stmt, re.I | re.S)
            if m:
                tokens = ada_tokens(m[1])
                ret = AdaBoolExpr(tokens, facts, ret, self, package).value() if tokens else None
                continue
            if re.match(r"^ret\.errorcode\s*:=", low):
                continue
            m = re.fullmatch(r"ret\s*:=\s*(.*);", stmt, re.I | re.S)
            if m:
                rhs = m[1].strip()
                literal = re.match(r"^[\w.]*'?\(\s*success\s*=>\s*(true|false)\s*,", rhs, re.I)
                call = re.fullmatch(r"([\w.]+)\s*\(([\w.\s]*)\)", rhs)
                ret = (literal[1].lower() == "true") if literal else \
                    (self.call(call[1], call[2].replace(" ", "").lower(), facts, package) if call else None)
                continue
            m = re.fullmatch(r"(\w+)\s*:=\s*(.*);", stmt.strip(), re.S)
            if m:
                env[m[1].lower()] = re.sub(r"\s+", "", m[2]).lower()
            if re.search(r"\bret\b", low):
                ret = None       # any other statement that mentions ret may write it
        return True, ret, returned

    def element_loop(self, block, facts, ret, package, env):
        """Codex r1 #2: the loop `K := <F>.Data'First; while ret.Success and K <= B loop ret := W(<F>.Data(K));
        K := K+1; end loop;` over the elements of the list F (arrays start at 1: ada_arrays_one_based, checked with the
        caller's bound). When the facts hold a symbolic element `<F>.data(*)` with 1 <= index <= B' and B covers B'
        (the same `<F>.length`, or integers B >= B'), and W rejects that element, ret.Success is False after the loop
        (it stops only when ret.Success is False, and it reaches the element otherwise). None when not this shape or
        not decided."""
        head = re.fullmatch(r"while\s+ret\.success\s+and\s+(\w+)\s*<=\s*(val(?:\.\w+)*\.length|\d+)\s+loop",
                            ada_code(block[0]).strip(), re.I)
        if not head:
            return None
        k, bound = head[1].lower(), head[2].lower()
        inner, body, j = [l for l in block[1:-1] if ada_code(l).strip()], [], 0
        while j < len(inner):
            stmt, j = self.statement(inner, j)
            if not re.match(r"^pragma\b", stmt, re.I):
                body.append(stmt)
        if len(body) != 2:
            return None
        call = re.fullmatch(r"ret\s*:=\s*([\w.]+)\s*\(\s*(val(?:\.\w+)*)\.data\(\s*" + re.escape(k) + r"\s*\)\s*\)\s*;",
                            body[0], re.I)
        if not call or not re.fullmatch(re.escape(k) + r"\s*:=\s*" + re.escape(k) + r"\s*\+\s*1\s*;", body[1], re.I):
            return None
        lst = call[2].lower()
        if env.get(k) not in (lst + ".data'first", "1"):
            return None
        element = lst + ".data(*)"
        caller_bound = facts.bounds.get(element)
        if caller_bound is None:
            return None
        covered = caller_bound == bound or (re.fullmatch(r"\d+", bound) is not None and
                                            re.fullmatch(r"\d+", caller_bound) is not None and int(bound) >= int(caller_bound))
        if not covered or bound != lst + ".length" and not re.fullmatch(r"\d+", bound):
            return None
        if self.call(call[1], element, facts, package) is False:
            return False
        return None

    @staticmethod
    def statement(lines, i):
        text = ""
        while i < len(lines):
            text += " " + ada_code(lines[i]).strip()
            i += 1
            if text.rstrip().endswith(";"):
                break
        return text.strip(), i

    @staticmethod
    def block_end(lines, i):
        depth, is_declare = 0, ada_code(lines[i]).strip().lower().startswith("declare")
        for j in range(i, len(lines)):
            low = ada_code(lines[j]).strip().lower()
            if ADA_COMPOUND.match(low):
                depth += 1
            elif ADA_END.match(low):
                depth -= 1
                if depth == 0:
                    return j + 1
            if low.startswith("end;") and is_declare and depth == 1:
                return j + 1
        return None

    @staticmethod
    def if_arms(block):
        """[(condition or None for else, body)] of an if statement (its lines, `end if;` included)."""
        arms, depth = [], 0
        m = re.match(r"^if\s+(.*)\s+then$", ada_code(block[0]).strip(), re.I)
        if not m:
            return None
        cond, body = m[1], []
        for line in block[1:-1]:
            low = ada_code(line).strip().lower()
            if depth == 0 and (low.startswith("elsif ") or low == "else"):
                arms.append((cond, body))
                mm = re.match(r"^elsif\s+(.*)\s+then$", ada_code(line).strip(), re.I)
                if low != "else" and not mm:
                    return None
                cond, body = (mm[1] if mm else None), []
                continue
            if ADA_COMPOUND.match(low):
                depth += 1
            elif ADA_END.match(low) or (low == "end;" and depth):
                depth -= 1
            body.append(line)
        arms.append((cond, body))
        return arms

    @staticmethod
    def case_arms(block):
        """(selector, [([labels], body)]) of a case statement."""
        m = re.match(r"^case\s+(.*)\s+is$", ada_code(block[0]).strip(), re.I)
        if not m:
            return None
        arms, labels, body, depth = [], None, [], 0
        for line in block[1:-1]:
            code = ada_code(line).strip()
            low = code.lower()
            if depth == 0 and low.startswith("when "):
                if labels is not None:
                    arms.append((labels, body))
                mm = re.match(r"^when\s+(.*?)\s*=>\s*(.*)$", code, re.I)
                if not mm:
                    return None
                labels = [x.strip().lower().split(".")[-1] for x in mm[1].split("|")]
                body = [mm[2]] if mm[2].strip() else []
                continue
            if ADA_COMPOUND.match(low):
                depth += 1
            elif ADA_END.match(low) or (low == "end;" and depth):
                depth -= 1
            body.append(line)
        if labels is not None:
            arms.append((labels, body))
        return m[1], arms


def ada_enclosing(lines, header, target):
    """The compound statements of the procedure (header at line `header`) that enclose line `target`, outermost first,
    found by a forward scan of the statement keywords (not by indentation): ("case", selector, labels of the enclosing
    arm), ("if", [(condition, truth)]) (the enclosing arm's condition true, the earlier ones of the same if false;
    condition None for else), ("entry", validator, argument) for an enclosing then-arm of `if result.Success then` whose
    previous statement is `result := V(E);`, ("other", head). None when the text is not understood."""
    begin = next((n for n in range(header + 1, target) if ada_code(lines[n - 1]).strip().lower() == "begin"), None)
    if begin is None:
        return None
    stack, last, n = [], None, begin + 1
    while n <= target:
        code = ada_code(lines[n - 1]).strip()
        low = code.lower()
        if n == target and not low.startswith("when "):
            break
        if not code:
            n += 1
            continue
        top = stack[-1] if stack else None
        if re.match(r"^(if|elsif)\b", low):
            if ";" in code:
                return None      # a one-line if statement: not parsed
            head, m = code, None
            while not re.search(r"\bthen$", head, re.I) and n < target:
                n += 1
                head += " " + ada_code(lines[n - 1]).strip()
            m = re.match(r"^(if|elsif)\s+(.*)\s+then$", head, re.I | re.S)
            if not m:
                return None
            if m[1].lower() == "if":
                item = {"kind": "if", "conds": [m[2]], "entry": None}
                if re.fullmatch(r"result\.success", m[2].strip(), re.I) and last:
                    e = re.fullmatch(r"result\s*:=\s*([\w.]+)\s*\(\s*(val(?:\.\w+)*)\s*\)\s*;", last, re.I)
                    if e:
                        item["entry"] = (e[1].lower(), e[2].lower())
                stack.append(item)
            elif top and top["kind"] == "if":
                top["conds"].append(m[2])
            else:
                return None
            last = None
        elif low == "else":
            if not (top and top["kind"] == "if"):
                return None
            top["conds"].append(None)
            last = None
        elif re.match(r"^case\b.*\bis$", low):
            stack.append({"kind": "case", "selector": re.match(r"^case\s+(.*?)\s+is$", low)[1].replace(" ", ""),
                          "labels": None})
            last = None
        elif low.startswith("when "):
            m = re.match(r"^when\s+(.*?)\s*=>\s*(.*)$", code, re.I)
            if not (m and top and top["kind"] == "case"):
                return None
            top["labels"] = [x.strip().lower().split(".")[-1] for x in m[1].split("|")]
            last = m[2].strip() or None
            if n == target:
                break
        elif re.match(r"^((for|while)\b.*\bloop|loop|declare)$", low) or (low == "begin" and top and top["kind"] == "declare"):
            if low == "begin":
                top["kind"] = "block"
            else:
                stack.append({"kind": "declare" if low == "declare" else "loop", "head": low, "line": n})
            last = None
        elif ADA_END.match(low) or low == "end;":
            want = {"if": "if", "case": "case", "loop": "loop"}.get((low.split() + [""])[1].rstrip(";"), "block")
            if not stack or stack[-1]["kind"] != want:
                return None
            stack.pop()
            last = None
        elif re.match(r"^(begin|exception|select|accept|record|else|elsif|when|case|for|while|loop|declare|end)\b", low):
            return None          # a compound statement in a form this scan does not parse
        else:
            stmt = code
            while not stmt.rstrip().endswith(";") and n < target:
                n += 1
                stmt += " " + ada_code(lines[n - 1]).strip()
            last = stmt
        n += 1
    out = []
    for item in stack:
        if item["kind"] == "case":
            if item["labels"] is None:
                return None
            out.append(("case", item["selector"], item["labels"]))
        elif item["kind"] == "if":
            conds = item["conds"]
            out.append(("if", [(c, k == len(conds) - 1) for k, c in enumerate(conds)]))
            if item["entry"] and len(conds) == 1:
                out.append(("entry",) + item["entry"])
        elif item["kind"] == "loop":
            out.append(("loop", item["head"], item["line"]))
        else:
            out.append(("other", item["kind"]))
    return out


def ada_proc_params(header_line):
    """[(name, mode)] of a single-line procedure header (lower case), or None."""
    m = re.match(r"^\s*procedure\s+\w+\s*\((.*)\)\s*$", ada_code(header_line), re.I)
    if not m:
        return None
    out = []
    for part in m[1].split(";"):
        names, _, rest = part.partition(":")
        r = rest.strip().lower()
        mode = "in out" if r.startswith("in out") else ("out" if re.match(r"^(out|access)\b", r) else "in")
        out += [(n.strip().lower(), mode) for n in names.split(",")]
    return out


def ada_rejected_at(lines, specs, validators, package, proc, target, facts, depth):
    """True when line `target` of the procedure `proc` = (header, end, name) cannot run with `facts` on its parameter
    `val` (mode in): the enclosing conditions contradict them, an enclosing entry validation rejects every such value,
    or the package specs do not declare the procedure and every call of it is such a line in its caller with the facts
    moved to the argument (a component path of the caller's val)."""
    header, end, name = proc
    params = ada_proc_params(lines[header - 1])
    if not params or ("val", "in") not in params or depth > 10:
        return False
    chain = ada_enclosing(lines, header, target)
    if chain is None:
        return False
    for item in chain:
        if item[0] == "case" and ADA_VAL_PATH.match(item[1]) and len(item[2]) == 1 and item[2][0] != "others":
            if not facts.add(item[1], item[2][0], True):
                return True
        elif item[0] == "if":
            for cond, truth in item[1]:
                if cond is not None:
                    facts = facts.assume(cond, truth)
                    if facts is None:
                        return True
    for item in chain:
        if item[0] == "entry" and validators.call(item[1], item[2], facts, package) is False:
            return True
    declared = re.compile(r"^\s*procedure\s+" + re.escape(name) + r"\b", re.I)
    if any(declared.match(l) for spec in specs for l in spec):
        return False
    index = [n for n, _ in params].index("val")
    regions = ada_procedure_regions(lines)
    # every use of the name, also package-qualified (`Pkg.X(`, `Standard.Pkg.X(`), case-insensitive (Codex r1 #1):
    # only the procedure's own declaration / body lines are not calls; anything else must be a plain call
    use = re.compile(r"(?<!\w)" + re.escape(name) + r"\b", re.I)
    own = re.compile(r"^\s*(procedure\s+" + re.escape(name) + r"\s*(\(|$)|end\s+" + re.escape(name) + r"\s*;)", re.I)
    calls = 0
    for number, text in enumerate(lines, 1):
        code = ada_code(text)
        if not use.search(code) or number == header:
            continue
        if own.match(code) and not re.search(r"\brenames\b", code, re.I):
            continue
        args = ada_call_arguments(code, name)
        caller = next((r for r in regions if r[0] < number < r[1]), None)
        if args is None or caller is None or caller[0] == header or index >= len(args):
            return False          # not a plain call from another procedure body (renaming, access, recursion)
        arg = args[index].replace(" ", "").lower()
        element = re.fullmatch(r"(val(?:\.\w+)*)\.data\((\w+)\)", arg)
        if element:
            # Codex r1 #2: an element of a SEQUENCE OF, inside the caller's loop over the elements; the facts move to
            # the symbolic element `<list>.data(*)` with the loop's bound (ada_element_loop_bound)
            bound = ada_element_loop_bound(lines, caller, number, element[1], element[2], specs)
            if bound is None:
                return False
            moved = facts.rebase("val", element[1] + ".data(*)")
            moved.bounds[element[1] + ".data(*)"] = bound
        elif ADA_VAL_PATH.match(arg):
            moved = facts.rebase("val", arg)
        else:
            return False
        calls += 1
        if not ada_rejected_at(lines, specs, validators, package, caller, number, moved, depth + 1):
            return False
    return calls > 0


def ada_arrays_one_based(specs):
    """The SEQUENCE OF arrays of the unit's specs start at 1: every `type X is array (S) of ...` whose index S is a
    subtype the specs declare has `subtype S is Integer range 1..N`, and no such array has a literal lower bound other
    than 1 (the RTL's own arrays are declared with literal ranges in its specs, not with a subtype of the unit)."""
    text = "\n".join("\n".join(ada_code(l) for l in _ada_src_lines(spec)) for spec in specs)
    subtypes = {m[1].lower(): m[2] for m in re.finditer(r"\bsubtype\s+(\w+)\s+is\s+\w+\s+range\s+(-?\w+)\s*\.\.", text, re.I)}
    for m in re.finditer(r"\btype\s+\w+_array\s+is\s+array\s*\(\s*([^)]*?)\s*\)\s+of\b", text, re.I):
        index = m[1].strip().lower()
        if re.fullmatch(r"\w+", index):
            if subtypes.get(index, "1") != "1":
                return False
        elif not re.fullmatch(r"1\s*\.\.\s*\w+", index):
            return False
    return True


def ada_element_loop_bound(lines, caller, call_line, lst, index, specs):
    """The bound B of the caller's loop `I := 1; while I <= B [and result.Success] loop ... X(<lst>.Data(I) ...) ...
    I := I + 1; end loop;` when the call is a direct statement of that loop and the last assignment of I in its body is
    the final `I := I + 1;` after the call (so 1 <= I <= B at the call): `<lst>.length` or an integer; else None."""
    if not ada_arrays_one_based(specs):
        return None
    chain = ada_enclosing(lines, caller[0], call_line)
    if not chain or chain[-1][0] != "loop":
        return None
    head = chain[-1][1]
    i = re.escape(index)
    m = re.fullmatch(r"while\s+" + i + r"\s*<=\s*(" + re.escape(lst) + r"\.length|\d+)(\s+and\s+result\.success)?\s+loop",
                     head, re.I)
    if not m:
        return None
    head_line = chain[-1][2]
    # the last mention of I before the loop, in the same statement list (only simple statements in between), is I := 1;
    prev = head_line - 1
    while prev > caller[0]:
        code = ada_code(lines[prev - 1]).strip()
        if re.search(r"\b" + i + r"\b", code, re.I):
            break
        if re.match(r"^(if|elsif|else|case|when|for|while|loop|declare|begin|end|exception|is)\b", code, re.I) or \
                (code and not code.endswith(";")):
            return None
        prev -= 1
    if prev <= caller[0] or not re.fullmatch(r"\s*" + i + r"\s*:=\s*1\s*;\s*", ada_code(lines[prev - 1]), re.I):
        return None
    end = AdaValidators.block_end(lines[head_line - 1:caller[1]], 0)
    if end is None:
        return None
    body = [(n, ada_code(lines[n - 1]).strip()) for n in range(head_line + 1, head_line + end - 1) if ada_code(lines[n - 1]).strip()]
    assigns = [(n, t) for n, t in body if re.match(r"^" + i + r"\s*:=", t, re.I)]
    if len(assigns) != 1 or assigns[0][0] != body[-1][0] or assigns[0][0] < call_line or \
            not re.fullmatch(i + r"\s*:=\s*" + i + r"\s*\+\s*1\s*;", assigns[0][1], re.I):
        return None
    if any(re.search(r"\b" + i + r"\b", t, re.I) and not re.match(r"^pragma\b", t, re.I) and n not in (call_line, assigns[0][0])
           for n, t in body):
        return None          # I used elsewhere in the body (e.g. passed out): not modelled
    return m[1].lower()


def cov012_ada(lines, first, specs=(), sources=()):
    """ASN1SCC-COV-012 in Ada: the statement is the only statement of an arm `when L =>` (one label, not others) of
    `case S is` in an encoder procedure, S a component path of its `in` parameter `val`, and the validation at the
    entry of the encoder rejects every value with S = L (ada_rejected_at)."""
    arm = None
    for number in (first, first - 1):
        m = re.match(r"^\s*when\s+([\w.]+)\s*=>\s*(.*)$", ada_code(lines[number - 1]), re.I) if number >= 1 else None
        if m:
            if number != first and ADA_PRAGMA.sub("", m[2]).strip():
                return False
            arm = (number, m[1].lower().split(".")[-1])
            break
    if arm is None or arm[1] == "others":
        return False
    # the statement of one of the two arm templates: an item's integer value into the enumeration's intVal local
    # (Enumerated_item_encode) or the failure of an ALWAYS ABSENT alternative (ChoiceChildAlwaysAbsent_encode)
    text = ADA_PRAGMA.sub("", ada_code(lines[first - 1]))
    if arm[0] == first:
        text = re.sub(r"^\s*when\s+[\w.]+\s*=>", "", text, flags=re.I)
    if not (ADA_ARM_ITEM.fullmatch(text.strip()) or ADA_ARM_ABSENT.fullmatch(text.strip())):
        return False
    after = next((n for n in range(first + 1, len(lines) + 1) if ada_code(lines[n - 1]).strip()), None)
    if after is None or not re.match(r"^\s*(when\b|end\s+case\s*;)", ada_code(lines[after - 1]), re.I):
        return False
    proc = next((r for r in ada_procedure_regions(lines) if r[0] < first < r[1]), None)
    if proc is None or "_encode" not in proc[2].lower():
        return False
    # only the encoders of type assignments: a public encoder (declared in a spec) or the encoding without validation
    # `<T>_[ACN_]Encode_Body_aux`. Any other encoder procedure is an --acn-v2 specialised function (with or without
    # AcnInsertedFieldRef parameters, e.g. `<Path>_Containing_ACN_Encode_aux`; Fable review F2, Codex r1 #4): it has no
    # validation of its own and the backend does not mark its arms
    declared = re.compile(r"^\s*procedure\s+" + re.escape(proc[2]) + r"\b", re.I)
    if not (proc[2].lower().endswith("_encode_body_aux") or any(declared.match(l) for spec in specs for l in _ada_src_lines(spec))):
        return False
    if ada_ref_params(lines[proc[0] - 1]):
        return False
    chain = ada_enclosing(lines, proc[0], first)
    if not chain or chain[-1][0] != "case" or chain[-1][2] != [arm[1]] or not ADA_VAL_PATH.match(chain[-1][1]):
        return False
    package = next((m[1].lower() for m in (re.match(r"^\s*package\s+body\s+([\w.]+)\b.*\bis\s*$", ada_code(l), re.I) for l in lines) if m), None)
    validators = _ada_validators(lines, sources)
    return ada_rejected_at(list(lines), [_ada_src_lines(s) for s in specs], validators, package, proc, first,
                           AdaValFacts(ada_enum_literals(specs)), 0)


def ada_enum_literals(specs):
    """The enumeration literals declared in the unit's specs (`type T is (a, b, c)`), lower case."""
    out = set()
    for spec in specs:
        text = "\n".join(ada_code(l) for l in _ada_src_lines(spec))
        for m in re.finditer(r"\btype\s+\w+\s+is\s*\(([^()]*)\)", text, re.I):
            out |= {x.strip().lower() for x in m[1].split(",") if re.fullmatch(r"\s*[A-Za-z]\w*\s*", x)}
    return frozenset(out)


_ADA_VALIDATORS_CACHE = []


def _ada_validators(lines, sources):
    """AdaValidators of a unit, kept for the last (lines, sources) objects (the classifier asks once per statement)."""
    key = (lines, sources)
    if _ADA_VALIDATORS_CACHE and all(a is b for a, b in zip(_ADA_VALIDATORS_CACHE[0][0], key)):
        return _ADA_VALIDATORS_CACHE[0][1]
    value = AdaValidators([list(lines)] + [_ada_src_lines(s) for s in sources])
    _ADA_VALIDATORS_CACHE[:] = [(key, value)]
    return value


def _ada_src_lines(src):
    return src.splitlines() if isinstance(src, str) else list(src)


def proven_unreachable(language, lines, first, src, headers=(), sources=()):
    """ID of the documented exemption that proves the statement unreachable, or ''.
    sources: the lines of the unit's other source files (ASN1SCC-COV-010 follows calls into them)."""
    if language != "c":
        if cov001_ada(lines, first) or cov001_ada_absent(lines, first):
            return "ASN1SCC-COV-001"
        if cov011(lines, first):
            return "ASN1SCC-COV-011"
        if cov009_ada(lines, first, headers, sources):
            return "ASN1SCC-COV-009"
        if cov012_ada(lines, first, headers, sources):
            return "ASN1SCC-COV-012"
        return "ASN1SCC-COV-010" if cov010(lines, first, "Ada", sources) else ""
    if cov001(lines, first):
        return "ASN1SCC-COV-001"
    if cov002(lines, first, src):
        return "ASN1SCC-COV-002"
    if cov003(lines, first):
        return "ASN1SCC-COV-003"
    if cov004(lines, first):
        return "ASN1SCC-COV-004"
    if cov005(lines, first):
        return "ASN1SCC-COV-005"
    if cov008(lines, first):
        return "ASN1SCC-COV-008"
    if cov009(lines, first, headers):
        return "ASN1SCC-COV-009"
    if cov010(lines, first, "c", sources):
        return "ASN1SCC-COV-010"
    return ""


def function_starts(lines, language):
    """Sorted (line_number, name) of the function bodies in a source file."""
    starts = []
    for number, line in enumerate(lines, 1):
        if language == "c":
            if line[:1].isspace() or line.startswith(("#", "/", "}", "{")):
                continue
            match = C_FUNCTION.match(line)
            if match and match[1] not in {"if", "while", "for", "switch", "return", "sizeof"}:
                starts.append((number, match[1]))
        else:
            # Obligations are only reported for .adb bodies, where a nested
            # declaration is rare; the nearest preceding header is used.
            match = ADA_FUNCTION.match(line)
            if match:
                starts.append((number, match[1]))
    return starts


def enclosing(starts, line):
    name = "<file-level>"
    for number, candidate in starts:
        if number > line:
            break
        name = candidate
    return name


def configuration(run):
    config = json.loads((run / "manifest.json").read_text())["configuration"]
    parts = [config["language"], "acn-v2" if config["acn_v2"] else "legacy"]
    if config.get("slim"):
        parts.append("slim")
    if config.get("encodings", "both") != "both":
        parts.append(config["encodings"])
    return "/".join(parts), config["language"]


def classify(run):
    name, language = configuration(run)
    rows, units = [], []
    for record in map(json.loads, (run / "units.jsonl").read_text().splitlines()):
        work = run / record["directory"] / "work"
        exempt = bool(record.get("legacy_line_gate_exempt"))
        entry = {"config": name, "unit": record["unit"], "status": record["status"],
                 "exempt": exempt, "total": 0, "covered": 0}
        for file_name, data in record.get("files", {}).items():
            if data["component"] != "codec":
                continue
            entry["total"] += data["statements_total"]
            entry["covered"] += data["statements_covered"]
            source = work / file_name
            if not source.is_file():
                raise SystemExit(f"{run}: missing generated source {source}")
            lines = source.read_text(errors="replace").splitlines()
            # ASN1SCC-COV-009 reads the values of the enum constants in the unit's C headers
            # (Ada: the representation clauses of the enumeration types in the unit's specs)
            headers = [h.read_text(errors="replace").splitlines() for h in sorted(work.glob("*.h" if language == "c" else "*.ads"))]
            # ASN1SCC-COV-010 follows the contents' decoders into the unit's other sources
            others = [p.read_text(errors="replace").splitlines()
                      for p in sorted(work.glob("*.c" if language == "c" else "*.adb")) if p.name != file_name]
            starts = function_starts(lines, "c" if language == "c" else "Ada")
            for obligation in data["obligations"]:
                if obligation["status"] != "-":
                    continue
                spans = obligation["spans"]
                first, last = int(spans[0]["num"]), int(spans[-1]["num"])
                src = " ".join(s.get("src", "").strip() for s in spans)
                function = enclosing(starts, first)
                rows.append({"config": name, "unit": record["unit"], "exempt": exempt, "file": file_name,
                             "line": first, "function": function,
                             "function_kind": function_kind(function),
                             "statement_kind": statement_kind(src, lines, first, last),
                             "proven": proven_unreachable(language, lines, first, src, headers, others),
                             "exempted": obligation.get("exempted"), "src": src[:200]})
        units.append(entry)
    return name, rows, units


def exemption_mismatches(rows):
    """Rows where the exemption region of the generated code (GNATcoverage) and the
    classifier's own check of the documented precondition disagree. Runs measured before
    the templates carried exemption regions have no `exempted` field and are not checked."""
    return [r for r in rows if r["exempted"] is not None and bool(r["exempted"]) != bool(r["proven"])]


def report_mismatches(outdir, rows):
    mismatches = exemption_mismatches(rows)
    if mismatches:
        with (outdir / "exemption-mismatches.csv").open("w", newline="") as stream:
            writer = csv.DictWriter(stream, fieldnames=list(mismatches[0]))
            writer.writeheader()
            writer.writerows(mismatches)
        print(f"{len(mismatches)} obligations where exemption region and classifier disagree: "
              f"{outdir / 'exemption-mismatches.csv'}", file=sys.stderr)
    return mismatches


def table(counter, keys_a, keys_b, title_a, title_b):
    out = [f"| {title_a} | " + " | ".join(keys_b) + " | total |",
           "|---|" + "---:|" * (len(keys_b) + 1)]
    for a in keys_a:
        values = [counter[a, b] for b in keys_b]
        out.append(f"| {a} | " + " | ".join(map(str, values)) + f" | {sum(values)} |")
    values = [sum(counter[a, b] for a in keys_a) for b in keys_b]
    out.append("| **total** | " + " | ".join(map(str, values)) + f" | {sum(values)} |")
    return "\n".join(out)


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("runs", nargs="+", type=Path, help="measurement directories (with units.jsonl)")
    ap.add_argument("--outdir", type=Path, required=True)
    ap.add_argument("--top", type=int, default=25)
    args = ap.parse_args(argv)
    args.outdir.mkdir(parents=True, exist_ok=False)
    rows, units, configs = [], [], []
    for run in args.runs:
        name, r, u = classify(run)
        configs.append(name)
        rows += r
        units += u
    with (args.outdir / "uncovered.csv").open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]) if rows else ["config"])
        writer.writeheader()
        writer.writerows(rows)
    with (args.outdir / "units.csv").open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=["config", "unit", "status", "exempt", "total", "covered"])
        writer.writeheader()
        writer.writerows(units)

    fkinds = sorted({r["function_kind"] for r in rows})
    skinds = [k + i for i in ("", "-ignored") for k in ("error", "default", "other")]
    report = ["# Uncovered generated-code statements by kind", "",
              "Source-pattern labels only; no reachability claim, except the `proven`",
              "column: statements that satisfy the precondition of a documented exemption",
              "(Docs/statement-coverage-exemptions.md), checked per statement.", "",
              "`exempt` = units with a NOCOVERAGE directive (exempt from the legacy line gate).",
              "`covered or proven` = (covered + proven unreachable) / total.", "",
              "| configuration | units | units ok / measured | statements covered / total | uncovered "
              "| proven unreachable | unproven | covered or proven |",
              "|---|---|---:|---:|---:|---:|---:|---:|"]
    summary = {}
    for name in configs:
        for scope, keep in (("all", lambda u: True), ("non-exempt", lambda u: not u["exempt"]),
                            ("exempt", lambda u: u["exempt"])):
            mine = [u for u in units if u["config"] == name and keep(u)]
            ok = [u for u in mine if u["status"] == "ok"]
            total, covered = sum(u["total"] for u in ok), sum(u["covered"] for u in ok)
            ok_units = {u["unit"] for u in ok}
            proven = sum(1 for r in rows if r["config"] == name and r["proven"]
                         and r["unit"] in ok_units and keep(r))
            summary[f"{name}|{scope}"] = {"units": len(mine), "units_ok": len(ok),
                                          "total": total, "covered": covered, "proven": proven}
            percent = lambda n: f"{100 * n / total if total else 0:.1f}%"
            report.append(f"| {name} | {scope} | {len(ok)} / {len(mine)} | {covered} / {total} "
                          f"({percent(covered)}) | {total - covered} | {proven} "
                          f"| {total - covered - proven} | {percent(covered + proven)} |")
    ids = sorted({r["proven"] for r in rows if r["proven"]})
    if ids:
        by_id = Counter((r["proven"], r["config"], r["function_kind"]) for r in rows if r["proven"])
        report += ["", "## Proven unreachable statements by exemption", "",
                   "| exemption | configuration | function kind | statements |", "|---|---|---|---:|"]
        report += [f"| {i} | {c} | {f} | {n} |" for (i, c, f), n in sorted(by_id.items())]
    for name in configs:
        for scope, keep in (("non-exempt units", False), ("exempt units", True)):
            mine = [r for r in rows if r["config"] == name and r["exempt"] == keep]
            counter = Counter((r["function_kind"], r["statement_kind"]) for r in mine)
            report += ["", f"## {name}, {scope}: function kind x statement kind", "",
                       table(counter, fkinds, skinds, "function kind", "statement kind")]
    everything = Counter((r["function_kind"], r["config"]) for r in rows)
    report += ["", "## All configurations: function kind x configuration", "",
               table(everything, fkinds, configs, "function kind", "configuration")]
    per_unit = Counter((r["config"], r["unit"], r["exempt"]) for r in rows)
    report += ["", f"## Top {args.top} units by uncovered statements", "",
               "| configuration | unit | exempt | uncovered |", "|---|---|---|---:|"]
    report += [f"| {c} | {u} | {'yes' if e else ''} | {n} |"
               for (c, u, e), n in per_unit.most_common(args.top)]
    patterns = Counter((r["function_kind"], r["statement_kind"],
                        re.sub(r"\b[A-Z][A-Za-z0-9_]*_([A-Za-z0-9_]+)\b", "<ID>", r["src"])[:90])
                       for r in rows if not r["exempt"])
    report += ["", f"## Top {args.top} statement patterns in non-exempt units (identifiers masked)", "",
               "| function kind | statement kind | pattern | count |", "|---|---|---|---:|"]
    report += [f"| {f} | {s} | `{p.replace('|', '/')}` | {n} |"
               for (f, s, p), n in patterns.most_common(args.top)]
    unknown = Counter(r["function"] for r in rows if r["function_kind"] == "other")
    if unknown:
        report += ["", "## Functions classified as `other`", ""]
        report += [f"- `{f}`: {n}" for f, n in unknown.most_common(args.top)]
    (args.outdir / "report.md").write_text("\n".join(report) + "\n")
    (args.outdir / "summary.json").write_text(json.dumps(
        {"configurations": summary,
         "by_kind": {f"{c}|{'exempt' if e else 'non-exempt'}|{f}|{s}": n for (c, e, f, s), n in
                     Counter((r["config"], r["exempt"], r["function_kind"], r["statement_kind"])
                             for r in rows).items()}},
        indent=2, sort_keys=True) + "\n")
    print(args.outdir / "report.md")
    return 1 if report_mismatches(args.outdir, rows) else 0


if __name__ == "__main__":
    sys.exit(main())
