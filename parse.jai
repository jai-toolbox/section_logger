#import "Basic";
#import "File";
#import "String";

// we create these things by parsing the logs

Log_Entry :: struct {

    kind: enum u8 {
        MESSAGE;
        SECTION;
    };

    timestamp_us: s64;
    message: string;
    section_name: string;
    children: [..] *Log_Entry;
    start_us: s64;
    end_us: s64;
    duration_us: s64;
}

Parse_Result :: struct {
    roots: [..] *Log_Entry;
    success: bool;
    error_message: string;
}

Avg_Tree_Node :: struct {
    name: string;
    total_duration_us: s64;
    sample_count: int;
    children: [..] *Avg_Tree_Node;
}


format_duration :: (us: s64) -> string {
    if us < 1000 return tprint("% µs", us);
    if us < 1_000_000 {
        ms := us / 1000;
        frac := (us % 1000) / 10;
        return tprint("%.% ms", ms, frac);
    }
    s := us / 1_000_000;
    frac := (us % 1_000_000) / 10_000;
    return tprint("%.% s", s, frac);
}

log_entry_to_string :: (entry: *Log_Entry) -> string {
    builder: String_Builder;
    log_entries_to_string_rec(.[entry], *builder, 0);
    return builder_to_string(*builder);
}

log_entries_to_string :: (entries: [..] *Log_Entry) -> string {
    builder: String_Builder;
    log_entries_to_string_rec(entries, *builder, 0);
    return builder_to_string(*builder);
}

log_entries_to_string_rec :: (entries: [] *Log_Entry, builder: *String_Builder, depth: int) {
    for entries {
        for 0..depth-1 print_to_builder(builder, "| ");

        if it.kind == .MESSAGE {
            print_to_builder(builder, "%\n", it.message);
        } else {
            print_to_builder(builder, "% [%]\n", it.section_name, format_duration(it.duration_us));
            log_entries_to_string_rec(it.children, builder, depth + 1);
        }
    }
}

#scope_file

Parsed_Timestamp :: struct {
    hour: int;
    minute: int;
    second: int;
    microseconds: int;
    total_us: s64;
}

parse_timestamp_string :: (ts_str: string) -> Parsed_Timestamp, bool {
    result: Parsed_Timestamp;
    if ts_str.count < 15  return result, false;

    hour_str   := slice(ts_str, 0, 2);
    if ts_str[2] != #char ":"  return result, false;
    minute_str := slice(ts_str, 3, 2);
    if ts_str[5] != #char ":"  return result, false;
    second_str := slice(ts_str, 6, 2);
    if ts_str[8] != #char "."  return result, false;
    micro_str  := slice(ts_str, 9, 6);

    h, h_ok := string_to_int(hour_str);
    m, m_ok := string_to_int(minute_str);
    s, s_ok := string_to_int(second_str);
    us, us_ok := string_to_int(micro_str);

    if !h_ok || !m_ok || !s_ok || !us_ok  return result, false;

    result.hour = h;
    result.minute = m;
    result.second = s;
    result.microseconds = us;
    result.total_us = cast(s64) h * 3_600_000_000 +
                      cast(s64) m *    60_000_000 +
                      cast(s64) s *     1_000_000 +
                      cast(s64) us;

    return result, true;
}

Parsed_Line :: struct {
    timestamp: Parsed_Timestamp;
    depth: int;
    kind: enum u8 {
        SECTION_START;
        SECTION_END;
        MESSAGE;
    };
    section_name: string;
    message: string;
}

parse_line :: (line: string) -> Parsed_Line, bool {
    result: Parsed_Line;
    s := line;
    s = trim_left(s);

    if s.count == 0  return result, false;
    if s[0] != #char "["  return result, false;
    advance(*s, 1);

    bracket_end := -1;
    for i: 0..s.count-1 {
        if s[i] == #char "]" {
            bracket_end = i;
            break;
        }
    }
    if bracket_end < 0  return result, false;

    ts_str := slice(s, 0, bracket_end);
    ts, ts_ok := parse_timestamp_string(ts_str);
    if !ts_ok  return result, false;
    result.timestamp = ts;

    advance(*s, bracket_end + 1);

    if s.count < 1 || s[0] != #char " "  return result, false;
    advance(*s, 1);

    depth := 0;
    while s.count >= 2 && s[0] == #char "|" && s[1] == #char " " {
        depth += 1;
        advance(*s, 2);
    }
    result.depth = depth;

    if begins_with(s, "=== ") {
        advance(*s, 4);
        if ends_with(s, " === {") {
            result.kind = .SECTION_START;
            result.section_name = slice(s, 0, s.count - 6);
        } else if ends_with(s, " === }") {
            result.kind = .SECTION_END;
            result.section_name = slice(s, 0, s.count - 6);
        } else {
            result.kind = .MESSAGE;
            result.message = s;
        }
    } else {
        result.kind = .MESSAGE;
        result.message = s;
    }

    return result, true;
}

split_into_lines :: (s: string) -> [..] string {
    result: [..] string;
    remainder := s;
    while remainder.count > 0 {
        line_end := -1;
        for i: 0..remainder.count-1 {
            if remainder[i] == #char "\n" {
                line_end = i;
                break;
            }
        }
        if line_end < 0 {
            line := remainder;
            if line.count > 0 && line[line.count - 1] == #char "\r" {
                line.count -= 1;
            }
            array_add(*result, line);
            break;
        } else {
            line: string;
            line.data = remainder.data;
            line.count = line_end;
            if line.count > 0 && line[line.count - 1] == #char "\r" {
                line.count -= 1;
            }
            array_add(*result, line);
            advance(*remainder, line_end + 1);
        }
    }
    return result;
}

merge_entries_into_avg :: (entries: [] *Log_Entry, avg_children: *[..] *Avg_Tree_Node) {
    for entries {
        entry := it;
        if entry.kind != .SECTION continue;

        existing: *Avg_Tree_Node = null;
        for avg_children.* {
            if it.name == entry.section_name {
                existing = it;
                break;
            }
        }

        if !existing {
            existing = New(Avg_Tree_Node);
            existing.name = copy_string(entry.section_name);
            array_add(avg_children, existing);
        }

        existing.total_duration_us += entry.duration_us;
        existing.sample_count += 1;

        merge_entries_into_avg(entry.children, *existing.children);
    }
}

_find_sections_recursive :: (entries: [] *Log_Entry, name: string, result: *[..] *Log_Entry) {
    for entries {
        entry := it;
        if entry.kind == .SECTION {
            if entry.section_name == name {
                array_add(result, entry);
            }
            _find_sections_recursive(entry.children, name, result);
        }
    }
}

#scope_export

parse_section_log_from_file :: (path: string) -> Parse_Result {
    result: Parse_Result;

    content, ok := read_entire_file(path);
    if !ok {
        result.success = false;
        result.error_message = sprint("Failed to read file: '%'", path);
        return result;
    }
    defer free(content);

    return parse_section_log(content);
}

parse_section_log :: (input: string) -> Parse_Result {
    result: Parse_Result;

    Section_Frame :: struct {
        entry: *Log_Entry;
    };

    stack: [..] Section_Frame;
    defer array_free(stack);

    lines := split_into_lines(input);
    defer array_free(lines);

    for lines {
        line := it;
        if line.count == 0  continue;

        parsed, ok := parse_line(line);
        if !ok  continue;

        if parsed.kind == {
            case .SECTION_START;
                // then create a new log entry section and add to stack.

                entry := New(Log_Entry);
                entry.kind = .SECTION;
                entry.section_name = copy_string(parsed.section_name);
                entry.start_us = parsed.timestamp.total_us;
                entry.timestamp_us = parsed.timestamp.total_us;

                if stack.count > 0 {
                    parent := stack[stack.count - 1].entry;
                    array_add(*parent.children, entry);
                } else {
                    array_add(*result.roots, entry);
                }

                frame: Section_Frame;
                frame.entry = entry;
                array_add(*stack, frame);

            case .SECTION_END;
                if stack.count == 0 {
                    result.error_message = sprint("Unexpected section end '%' with empty stack", parsed.section_name);
                    result.success = false;
                    return result;
                }

                top := stack[stack.count - 1].entry;
                if top.section_name != parsed.section_name {
                    result.error_message = sprint("Section name mismatch: opened '%' but closing '%'",
                        top.section_name, parsed.section_name);
                    result.success = false;
                    return result;
                }

                top.end_us = parsed.timestamp.total_us;
                top.duration_us = top.end_us - top.start_us;
                stack.count -= 1;

            case .MESSAGE;
                entry := New(Log_Entry);
                entry.kind = .MESSAGE;
                entry.message = copy_string(parsed.message);
                entry.timestamp_us = parsed.timestamp.total_us;

                if stack.count > 0 {
                    parent := stack[stack.count - 1].entry;
                    array_add(*parent.children, entry);
                } else {
                    array_add(*result.roots, entry);
                }
        }
    }

    if stack.count > 0 {
        result.error_message = sprint("% section(s) still open at end of log", stack.count);
        result.success = false;
        return result;
    }

    result.success = true;
    return result;
}

print_log_tree :: (roots: [] *Log_Entry, indent: int = 0) {
    for roots {
        entry := it;
        for 0..indent-1  print("  ");

        if entry.kind == .SECTION {
            print("[SECTION] \"%\"  (duration: % µs)\n", entry.section_name, entry.duration_us);
            print_log_tree(entry.children, indent + 1);
        } else {
            print("[MSG] \"%\"\n", entry.message);
        }
    }
}

print_log_tree_with_percent :: (roots: [] *Log_Entry, parent_duration_us: s64 = -1, indent: int = 0) {
    for roots {
        entry := it;
        for 0..indent-1  print("  ");

        if entry.kind == .SECTION {
            if parent_duration_us > 0 {
                pct := cast(float64) entry.duration_us / cast(float64) parent_duration_us * 100.0;
                print("[SECTION] \"%\"  % µs  (%\%)\n",
                    entry.section_name,
                    entry.duration_us,
                    formatFloat(pct, trailing_width=1, zero_removal=.NO));
            } else {
                print("[SECTION] \"%\"  % µs\n", entry.section_name, entry.duration_us);
            }
            print_log_tree_with_percent(entry.children, entry.duration_us, indent + 1);
        } else {
            print("[MSG] \"%\"\n", entry.message);
        }
    }
}

print_avg_tree :: (nodes: [] *Avg_Tree_Node, parent_avg_us: s64 = -1, indent: int = 0) {
    for nodes {
        node := it;
        avg_us: s64 = 0;
        if node.sample_count > 0 {
            avg_us = node.total_duration_us / cast(s64) node.sample_count;
        }

        for 0..indent-1  print("  ");

        if parent_avg_us > 0 {
            pct := cast(float64) avg_us / cast(float64) parent_avg_us * 100.0;
            print("\"%\"  avg % µs  (%\% of parent)  [% samples]\n",
                node.name,
                avg_us,
                formatFloat(pct, trailing_width=1, zero_removal=.NO),
                node.sample_count);
        } else {
            print("\"%\"  avg % µs  [% samples]\n",
                node.name, avg_us, node.sample_count);
        }

        print_avg_tree(node.children, avg_us, indent + 1);
    }
}

free_log_tree :: (roots: *[..] *Log_Entry) {
    for roots.* {
        free_log_entry(it);
    }
    array_free(roots.*);
}

free_log_entry :: (entry: *Log_Entry) {
    if entry.kind == .SECTION {
        free(entry.section_name);
        for entry.children {
            free_log_entry(it);
        }
        array_free(entry.children);
    } else {
        free(entry.message);
    }
    free(entry);
}

free_avg_tree :: (nodes: *[..] *Avg_Tree_Node) {
    for nodes.* {
        free_avg_node(it);
    }
    array_free(nodes.*);
}

free_avg_node :: (node: *Avg_Tree_Node) {
    free(node.name);
    for node.children {
        free_avg_node(it);
    }
    array_free(node.children);
    free(node);
}

find_sections_by_name :: (roots: [] *Log_Entry, name: string) -> [..] *Log_Entry {
    result: [..] *Log_Entry;
    _find_sections_recursive(roots, name, *result);
    return result;
}

get_messages :: (section: *Log_Entry) -> [..] string {
    result: [..] string;
    if section.kind != .SECTION  return result;
    for section.children {
        if it.kind == .MESSAGE {
            array_add(*result, it.message);
        }
    }
    return result;
}

get_child_sections :: (section: *Log_Entry) -> [..] *Log_Entry {
    result: [..] *Log_Entry;
    if section.kind != .SECTION  return result;
    for section.children {
        if it.kind == .SECTION {
            array_add(*result, it);
        }
    }
    return result;
}

build_average_tree :: (roots_per_iteration: [..] [..] *Log_Entry) -> [..] *Avg_Tree_Node {
    result: [..] *Avg_Tree_Node;

    for roots_per_iteration {
        iteration_roots := it;
        merge_entries_into_avg(iteration_roots, *result);
    }

    return result;
}
