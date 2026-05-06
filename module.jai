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


/*

global:

so I made this a global instead of something in the context because the usual idea is that you just use this 
for logging everything, the benefit is that you get to see the nested calls throughout the entire program.

The context is for replacing values for sub-hierarchies of the program. This might actually be good so that
a subsystem could replace it with their particular slogger, and then it can go to their own file or what not. 

But for now since the only way that I see this currently being used as a global thing, we make it a global thing.

Also globals are not bad. There is a cost analysis per situation, to determine if they are bad. Also things like 
loggers whose state is almost completely managed by themselves (and nothing you do ever relies on their state)
are very fine to be global.

Globals can be bad when everything touches the globals state and everything depends on the global state and then
you have to go and figure why this value is like this. But since that's not happening here, we do not care.

naming:

we could have called this section_logger, but let's make it shorter, and more memorable
also your a programmer and you work hard (you slog) so here's your friend the slogger to help you.

also if we called this a section_logger, it might interfere if for some reason you made a variable called
section_logger, which would probably the most likely name to give a variable of this type, so let's make it unique.

it could have been called global_section_logger, and then we might call it a glogger, but then is this a regular logger or a section logger?

*/


/*

program parameter: controls whether logging is enabled or disabled across
the entire program. Set once in your main file's #import, and all other
imports of this module will use that value.

It's important to read the howto page about module parameters to understand the subtleties.

To disable logging:  #import "tbx/section_logger"()(LOGGING=false);
To enable (default):  #import "tbx/section_logger";

only has to occur in the first jai file (most of the time you call this main.jai probably)

*/
#module_parameters()(LOGGING := true);

slogger: Section_Logger(LOGGING);

// slog faster than ever before

// shouldn't macros be capitalized so that we know it's doing more than just what you see?
// probably yes, but by the time you're reading this you understand that any logging based thing
// being a macro is worthwhile so we can cull it away completely if we want to.
// so now you know all slogs are macros and so they may do macro things. 

slog :: (fmt: string, args: ..Any) #expand {
    log(*slogger, fmt, ..args);
}


/*

the moment you see slog, you already know we're in the context of 
doing slogger things, so it's fine to not say start_section 
plus we want these to be shorter and faster so you can move on to more important things.

*/

slog_start :: (fmt: string, args: ..Any) #expand {
    start_section(*slogger, fmt, ..args);
}

slog_end :: (fmt: string, args: ..Any) #expand {
    end_section(*slogger, fmt, ..args);
}

slog_scoped :: (fmt: string, args: ..Any) #expand {
    #if LOGGING {
        section_name_captured := tprint(fmt, ..args);
        start_section(*slogger, "%", section_name_captured);
        `defer end_section(*slogger, "%", section_name_captured);
    }
}

Section_Logger :: struct (ENABLED: bool = true) { // compile time 
    depth: int = 0;
    file: *File = null;          // null means stdout
    buffer: String_Builder;
}

// this is probably no longer necessary because of the compile time enalbed that would happen if you 
// declare a the varaible that you're setting to before you call the function.
create_section_logger :: ($enabled: bool = true) -> Section_Logger(enabled) #expand {
    logger: Section_Logger(enabled);
    logger.depth = 0;
    logger.file = null;
    return logger;
}

// not sure about this because the filname has to become a constant thing...
// in my mind this should be a function called init_file_logging or something and takes in an existing logger.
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
            push_allocator(temp);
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
        push_allocator(temp);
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
        push_allocator(temp);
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
