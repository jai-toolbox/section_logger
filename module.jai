/*

Bugs are when your program enters a state that you had not yet thought was possible, but was.

Good loggers help solve these bugs. Many times using a debugger and slowing your program down to a crawl
cannot expose all the bugs in your program. A good logger can keep up pace with the program and shine light on these problems.

Additionally logs should be readily parsable, if they're not you end up wasting time building 
ad-hoc scripts to try and match the language you use in your logging, and the moment you change this
it breaks again.

By adhering to section logging, parsing becomes easy and you can also asses the performance of a system through the parsed logs.

*/


#import "Basic";
#import "File";

#load "parse.jai";

Section_Logger :: struct (ENABLED: bool = true) { // compile time 
    depth: int;
    file: *File;          // null means stdout
    buffer: String_Builder;
}

create_section_logger :: ($enabled: bool = true) -> Section_Logger(enabled) #expand {
    logger: Section_Logger(enabled);
    logger.depth = 0;
    logger.file = null;
    return logger;
}

create_section_logger_to_file :: ($enabled: bool = true, filename: string) -> Section_Logger(enabled), bool #expand {
    logger: Section_Logger(enabled);
    logger.depth = 0;

    #if enabled {
        file, success := file_open(filename, for_writing=true, keep_existing_content=false);
        if !success {
            return logger, false;
        }
        logger.file = New(File);
        logger.file.* = file;
        return logger, true;
    } else {
        return logger, true;
    }
}

destroy_section_logger :: (logger: *Section_Logger($E)) #expand {
    #if E {
        if logger.file {
            file_close(logger.file);
            free(logger.file);
            logger.file = null;
        }
        free_buffers(*logger.buffer);
    }
}

#scope_file

get_timestamp :: () -> string {
    now := current_time_consensus();
    cal := to_calendar(now, .LOCAL);

    total_us, success := to_microseconds(now);
    microseconds := total_us % 1_000_000;
    if microseconds < 0  microseconds += 1_000_000;

    return tprint("[%:%:%.%]",
        formatInt(cal.hour,   minimum_digits=2),
        formatInt(cal.minute, minimum_digits=2),
        formatInt(cal.second, minimum_digits=2),
        formatInt(microseconds, minimum_digits=6)
    );
}

write_indent :: (builder: *String_Builder, depth: int) {
    for 0..depth-1 {
        append(builder, "| ");
    }
}

emit_line :: (logger: *Section_Logger($E), line: string) {
    #if E {
        if logger.file {
            file_write(logger.file, line);
            file_write(logger.file, "\n");
        } else {
            print("%\n", line);
        }
    }
}

#scope_export

log :: (logger: *Section_Logger($E), fmt: string, args: ..Any) #expand {
    #if E {
        timestamp := get_timestamp();
        message := tprint(fmt, ..args);

        remainder := message;
        while remainder.count > 0 {
            line_end := -1;
            for i: 0..remainder.count-1 {
                if remainder[i] == #char "\n" {
                    line_end = i;
                    break;
                }
            }

            current_line: string;
            if line_end < 0 {
                current_line = remainder;
                remainder.count = 0;
            } else {
                current_line.data  = remainder.data;
                current_line.count = line_end;
                remainder.data  += line_end + 1;
                remainder.count -= line_end + 1;
            }

            builder: String_Builder;
            builder.allocator = temp;
            append(*builder, timestamp);
            append(*builder, " ");
            write_indent(*builder, logger.depth);
            append(*builder, current_line);
            emit_line(logger, builder_to_string(*builder));
        }
    }
}

start_section :: (logger: *Section_Logger($E), fmt: string, args: ..Any) #expand {
    #if E {
        section_name := tprint(fmt, ..args);
        timestamp := get_timestamp();

        builder: String_Builder;
        builder.allocator = temp;
        append(*builder, timestamp);
        append(*builder, " ");
        write_indent(*builder, logger.depth);
        append(*builder, "=== ");
        append(*builder, section_name);
        append(*builder, " === {");
        emit_line(logger, builder_to_string(*builder));

        logger.depth += 1;
    }
}

end_section :: (logger: *Section_Logger($E), fmt: string, args: ..Any) #expand {
    #if E {
        section_name := tprint(fmt, ..args);

        if logger.depth > 0  logger.depth -= 1;

        timestamp := get_timestamp();

        builder: String_Builder;
        builder.allocator = temp;
        append(*builder, timestamp);
        append(*builder, " ");
        write_indent(*builder, logger.depth);
        append(*builder, "=== ");
        append(*builder, section_name);
        append(*builder, " === }");
        emit_line(logger, builder_to_string(*builder));
    }
}

scoped_section :: (logger: *Section_Logger($E), fmt: string, args: ..Any) #expand {
    #if E {
        section_name_captured := tprint(fmt, ..args);
        start_section(logger, "%", section_name_captured);
        `defer end_section(logger, "%", section_name_captured);
    }
}
