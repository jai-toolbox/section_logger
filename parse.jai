#import "Basic";
#import "File";
#import "String";

Log_Message :: struct {
    timestamp_us: s64;
    message:      string;
}

Log_Section :: struct {
    name:        string;
    start_us:    s64;
    end_us:      s64;
    duration_us: s64;

    messages:  [..] *Log_Message;
    children:  [..] *Log_Section;
}

Parse_Result :: struct {
    roots:          [..] *Log_Section;
    loose_messages: [..] *Log_Message;
    success:        bool;
    error_message:  string;
}

Avg_Tree_Node :: struct {
    name:              string;
    total_duration_us: s64;
    sample_count:      int;
    children:          [..] *Avg_Tree_Node;
}

// us = microsecond, 1000us = 1ms
format_duration :: (us: s64) -> string {
    if us < 1000 return tprint("% us", us);
    if us < 1_000_000 {
        ms   := us / 1000;
        frac := (us % 1000) / 10;
        return tprint("%.% ms", ms, frac);
    }
    s    := us / 1_000_000;
    frac := (us % 1_000_000) / 10_000;
    return tprint("%.% s", s, frac);
}

log_section_to_string :: (section: *Log_Section) -> string {
    builder: String_Builder;
    log_sections_to_string_rec(.[section], *builder, 0);
    return builder_to_string(*builder);
}

log_sections_to_string :: (sections: [..] *Log_Section) -> string {
    builder: String_Builder;
    log_sections_to_string_rec(sections, *builder, 0);
    return builder_to_string(*builder);
}

log_sections_to_string_rec :: (sections: [] *Log_Section, builder: *String_Builder, depth: int) {
    for sections {
        for 0..depth-1  print_to_builder(builder, "| ");
        print_to_builder(builder, "% [%]\n", it.name, format_duration(it.duration_us));

        for it.messages {
            for 0..depth  print_to_builder(builder, "| ");
            print_to_builder(builder, "%\n", it.message);
        }

        log_sections_to_string_rec(it.children, builder, depth + 1);
    }
}

#scope_file

Parsed_Timestamp :: struct {
    hour:         int;
    minute:       int;
    second:       int;
    microseconds: int;
    total_us:     s64;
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

    h,  h_ok  := string_to_int(hour_str);
    m,  m_ok  := string_to_int(minute_str);
    s,  s_ok  := string_to_int(second_str);
    us, us_ok := string_to_int(micro_str);

    if !h_ok || !m_ok || !s_ok || !us_ok  return result, false;

    result.hour         = h;
    result.minute       = m;
    result.second       = s;
    result.microseconds = us;
    result.total_us     = cast(s64) h * 3_600_000_000 +
                          cast(s64) m *    60_000_000 +
                          cast(s64) s *     1_000_000 +
                          cast(s64) us;

    return result, true;
}

Parsed_Line :: struct {
    timestamp: Parsed_Timestamp;
    depth:     int;
    kind: enum u8 {
        SECTION_START;
        SECTION_END;
        MESSAGE;
    };
    section_name: string;
    message:      string;
}

parse_line :: (line: string) -> Parsed_Line, bool {
    result: Parsed_Line;
    s := line;
    s = trim_left(s);

    if s.count == 0       return result, false;
    if s[0] != #char "["  return result, false;
    advance(*s, 1);

    bracket_end := -1;
    for i: 0..s.count-1 {
        if s[i] == #char "]" { bracket_end = i; break; }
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
            result.kind         = .SECTION_START;
            result.section_name = slice(s, 0, s.count - 6);
        } else if ends_with(s, " === }") {
            result.kind         = .SECTION_END;
            result.section_name = slice(s, 0, s.count - 6);
        } else {
            result.kind    = .MESSAGE;
            result.message = s;
        }
    } else {
        result.kind    = .MESSAGE;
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
            if remainder[i] == #char "\n" { line_end = i; break; }
        }
        if line_end < 0 {
            line := remainder;
            if line.count > 0 && line[line.count - 1] == #char "\r"  line.count -= 1;
            array_add(*result, line);
            break;
        } else {
            line: string;
            line.data  = remainder.data;
            line.count = line_end;
            if line.count > 0 && line[line.count - 1] == #char "\r"  line.count -= 1;
            array_add(*result, line);
            advance(*remainder, line_end + 1);
        }
    }
    return result;
}

merge_sections_into_avg :: (sections: [] *Log_Section, avg_children: *[..] *Avg_Tree_Node) {
    for sections {
        section := it;

        existing: *Avg_Tree_Node = null;
        for avg_children.* {
            if it.name == section.name { existing = it; break; }
        }

        if !existing {
            existing              = New(Avg_Tree_Node);
            existing.name         = copy_string(section.name);
            array_add(avg_children, existing);
        }

        existing.total_duration_us += section.duration_us;
        existing.sample_count      += 1;

        merge_sections_into_avg(section.children, *existing.children);
    }
}

_find_sections_recursive :: (sections: [] *Log_Section, name: string, result: *[..] *Log_Section) {
    for sections {
        if it.name == name  array_add(result, it);
        _find_sections_recursive(it.children, name, result);
    }
}

#scope_export

parse_section_log_from_file :: (path: string) -> Parse_Result {
    result: Parse_Result;

    content, ok := read_entire_file(path);
    if !ok {
        result.success       = false;
        result.error_message = sprint("Failed to read file: '%'", path);
        return result;
    }
    defer free(content);

    return parse_section_log(content);
}

parse_section_log :: (input: string) -> Parse_Result {
    result: Parse_Result;

    stack: [..] *Log_Section;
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
                section          := New(Log_Section);
                section.name      = copy_string(parsed.section_name);
                section.start_us  = parsed.timestamp.total_us;

                if stack.count > 0 {
                    array_add(*stack[stack.count - 1].children, section);
                } else {
                    array_add(*result.roots, section);
                }
                array_add(*stack, section);

            case .SECTION_END;
                if stack.count == 0 {
                    result.error_message = sprint("Unexpected section end '%' with empty stack", parsed.section_name);
                    result.success       = false;
                    return result;
                }

                top := stack[stack.count - 1];
                if top.name != parsed.section_name {
                    result.error_message = sprint("Section name mismatch: opened '%' but closing '%'",
                        top.name, parsed.section_name);
                    result.success = false;
                    return result;
                }

                top.end_us      = parsed.timestamp.total_us;
                top.duration_us = top.end_us - top.start_us;
                stack.count    -= 1;

            case .MESSAGE;
                msg              := New(Log_Message);
                msg.message       = copy_string(parsed.message);
                msg.timestamp_us  = parsed.timestamp.total_us;

                if stack.count > 0 {
                    array_add(*stack[stack.count - 1].messages, msg);
                } else {
                    array_add(*result.loose_messages, msg);
                }
        }
    }

    if stack.count > 0 {
        result.error_message = sprint("% section(s) still open at end of log", stack.count);
        result.success       = false;
        return result;
    }

    result.success = true;
    return result;
}

print_log_tree :: (roots: [] *Log_Section, indent: int = 0) {
    for roots {
        for 0..indent-1  print("  ");
        print("[SECTION] \"%\"  (duration: % µs)\n", it.name, it.duration_us);

        for it.messages {
            for 0..indent  print("  ");
            print("[MSG] \"%\"\n", it.message);
        }

        print_log_tree(it.children, indent + 1);
    }
}

print_log_tree_with_percent :: (roots: [] *Log_Section, parent_duration_us: s64 = -1, indent: int = 0) {
    for roots {
        for 0..indent-1  print("  ");

        if parent_duration_us > 0 {
            pct := cast(float64) it.duration_us / cast(float64) parent_duration_us * 100.0;
            print("[SECTION] \"%\"  % µs  (%\%)\n",
                it.name,
                it.duration_us,
                formatFloat(pct, trailing_width=1, zero_removal=.NO));
        } else {
            print("[SECTION] \"%\"  % µs\n", it.name, it.duration_us);
        }

        for it.messages {
            for 0..indent  print("  ");
            print("[MSG] \"%\"\n", it.message);
        }

        print_log_tree_with_percent(it.children, it.duration_us, indent + 1);
    }
}

print_avg_tree :: (nodes: [] *Avg_Tree_Node, parent_avg_us: s64 = -1, indent: int = 0) {
    for nodes {
        avg_us: s64 = 0;
        if it.sample_count > 0  avg_us = it.total_duration_us / cast(s64) it.sample_count;

        for 0..indent-1  print("  ");

        if parent_avg_us > 0 {
            pct := cast(float64) avg_us / cast(float64) parent_avg_us * 100.0;
            print("\"%\"  avg % µs  (%\% of parent)  [% samples]\n",
                it.name, avg_us,
                formatFloat(pct, trailing_width=1, zero_removal=.NO),
                it.sample_count);
        } else {
            print("\"%\"  avg % µs  [% samples]\n", it.name, avg_us, it.sample_count);
        }

        print_avg_tree(it.children, avg_us, indent + 1);
    }
}

free_parse_result :: (result: *Parse_Result) {
    for result.roots          free_log_section(it);
    for result.loose_messages free_log_message(it);
    array_free(result.roots);
    array_free(result.loose_messages);
}

free_log_section :: (section: *Log_Section) {
    free(section.name);
    for section.messages  free_log_message(it);
    for section.children  free_log_section(it);
    array_free(section.messages);
    array_free(section.children);
    free(section);
}

free_log_message :: (msg: *Log_Message) {
    free(msg.message);
    free(msg);
}

free_avg_tree :: (nodes: *[..] *Avg_Tree_Node) {
    for nodes.*  free_avg_node(it);
    array_free(nodes.*);
}

free_avg_node :: (node: *Avg_Tree_Node) {
    free(node.name);
    for node.children  free_avg_node(it);
    array_free(node.children);
    free(node);
}

find_sections_by_name :: (roots: [] *Log_Section, name: string) -> [..] *Log_Section {
    result: [..] *Log_Section;
    _find_sections_recursive(roots, name, *result);
    return result;
}

get_child_sections :: (section: *Log_Section) -> [] *Log_Section {
    return section.children;
}

get_messages :: (section: *Log_Section) -> [] *Log_Message {
    return section.messages;
}

build_average_tree :: (roots_per_iteration: [..] [..] *Log_Section) -> [..] *Avg_Tree_Node {
    result: [..] *Avg_Tree_Node;
    for roots_per_iteration  merge_sections_into_avg(it, *result);
    return result;
}
