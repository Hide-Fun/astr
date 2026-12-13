# Only recognize an actual --file extraction, never comments or the
# arguments of the process running astr. Keep this out of plan settings.
infer_entry <- function(ast, root, script, shadows, limit) {
  if (is.null(root) || !"commandArgs" %in% all.names(ast)) return(NULL)
  profile <- list(automatic = TRUE, bindings = list(),
                  constants = list(script = file.path(root, script), cwd = root, root = root))
  env <- list()
  seen_file <- FALSE
  for (x in ast) {
    if (is_call_named(x, "source")) break
    if (!is_call_named(x, "<-") || length(x) != 3L || !is.symbol(x[[2L]])) next
    name <- as.character(x[[2L]])
    if (!nzchar(name)) next
    budget <- new.env(parent = emptyenv())
    budget$launch <- profile
    budget$remaining <- limit
    val <- evaluate_value(x[[3L]], env, shadows, limit, budget = budget)
    env[[name]] <- val
    seen_file <- seen_file || ("commandArgs" %in% all.names(x[[3L]]) && "grep" %in% all.names(x[[3L]]))
    if (seen_file && identical(val$value, profile$constants$script) && "sub" %in% all.names(x[[3L]])) {
      profile$bindings[[name]] <- val
    } else if (length(profile$bindings) && is_call_named(x[[3L]], "dirname") &&
               any(vapply(as.list(ast), function(z) is_call_named(z, "source") &&
                 name %in% all.names(z), logical(1))) &&
               is.character(val$value) && length(val$value) == 1L) {
      profile$bindings[[name]] <- val
    }
  }
  if (length(profile$bindings)) profile
}

is_call_named <- function(x, name) is.call(x) && identical(x[[1L]], as.name(name))

infer_ast <- function(summary) {
  if (is.null(summary$inference_text)) return(expression())
  parse(text = summary$inference_text, keep.source = TRUE, encoding = "UTF-8")
}

# A finite string domain. NULL means unknown, including missing arguments.
# No dispatch through a function or pattern supplied by the target.
infer_primitive <- function(op, a, limit) {
  n <- length(a)
  if (n > limit || any(vapply(a, is.null, logical(1)))) return(NULL)
  x <- if (n) a[[1L]]
  y <- if (n >= 2L) a[[2L]]
  if (op == "grep" && n == 3L && identical(x, "^--file=") && isTRUE(a$value) &&
      is.character(y)) return(y[startsWith(y, "--file=")])
  if (any(vapply(a, function(v) isTRUE(attr(v, "argv")), logical(1)))) return(NULL)
  if (op == "sub" && n == 3L && identical(x, "^--file=") && identical(y, "") &&
      is.character(a[[3L]])) return(sub("^--file=", "", a[[3L]]))
  if (op == "names" && n == 1L) return(names(x))
  if (op == "length" && n == 1L) return(length(x))
  if (op == "[[" && n == 2L && length(y) == 1L && is.numeric(y) &&
      is.finite(y) && y >= 1 && y <= length(x) && y == floor(y)) return(x[[y]])
  if (op == "!" && n == 1L && (is.logical(x) || is.numeric(x))) return(!x)
  if (op == "identical" && n == 2L) return(identical(x, y))
  if (op == "==" && n == 2L) return(x == y)
  if (op == "ifelse" && n == 3L && is.logical(x) &&
      length(x) * sum(nchar(as.character(unlist(a)), type = "bytes"), na.rm = TRUE) <= 1048576) {
    return(ifelse(x, y, a[[3L]]))
  }
  if (op == "grepl" && n == 2L && length(x) == 1L && is.character(x) &&
      is.character(y) && grepl("^\\^?[a-zA-Z0-9_]+$", x)) {
    if (startsWith(x, "^")) return(startsWith(y, substring(x, 2L)))
    return(grepl(x, y, fixed = TRUE))
  }
  if (op == "sub" && n == 3L && identical(x, "^/") && identical(y, "")) {
    return(sub("^/", "", a[[3L]]))
  }
  if (op == "Sys.which" && n == 1L && is.character(x)) return(x)
  if (op == "basename" && n == 1L && is.character(x)) return(basename(x))
  if (op == "dirname" && n == 1L && is.character(x)) return(dirname(x))
  if (!n || !op %in% c("c", "file.path", "paste0", "str_c")) return(NULL)
  sizes <- lengths(a)
  if (anyNA(unlist(a)) || !all(sizes) || sum(sizes) > limit ||
      (sum(nchar(as.character(unlist(a)), type = "bytes")) + n) * max(sizes) > 1048576) return(NULL)
  if (op == "c") return(unlist(a))
  if (!is.null(names(a))) return(NULL)
  if (op == "file.path") do.call(file.path, a) else do.call(paste0, a)
}

# Match an upward search and its termination test structurally.
infer_marker <- function(body, env, root, watch, limit) {
  if (!is_call_named(body, "{") || length(body) != 3L) return(NULL)
  init <- body[[2L]]
  loop <- body[[3L]]
  if (!is_call_named(init, "<-") || !is_call_named(init[[3L]], "dirname") ||
      !is_call_named(loop, "repeat")) return(NULL)
  b <- loop[[2L]]
  if (!is_call_named(b, "{") || length(b) != 5L || !is_call_named(b[[2L]], "if") ||
      !is_call_named(b[[2L]][[2L]], "file.exists") || !is_call_named(b[[3L]], "<-") ||
      !is_call_named(b[[4L]], "if")) return(NULL)
  candidate <- init[[2L]]
  parent <- b[[3L]][[2L]]
  path <- b[[2L]][[2L]][[2L]]
  one <- function(x) if (is_call_named(x, "{") && length(x) == 2L) x[[2L]] else x
  if (!is_call_named(path, "file.path") || length(path) != 3L ||
      !identical(path[[2L]], candidate) ||
      !identical(one(b[[2L]][[3L]]), call("return", candidate)) ||
      !identical(b[[3L]][[3L]], call("dirname", candidate)) ||
      !identical(b[[4L]][[2L]], call("identical", parent, candidate)) ||
      !is_call_named(one(b[[4L]][[3L]]), "stop") ||
      !identical(b[[5L]], call("<-", candidate, parent))) return(NULL)
  lookup <- function(x) if (is.symbol(x)) env[[as.character(x)]] else x
  marker <- lookup(path[[3L]])
  script <- lookup(init[[3L]][[2L]])
  if (!is.character(marker) || length(marker) != 1L || !valid_policy_path(marker, FALSE) ||
      !is.character(script) || length(script) != 1L) return(NULL)
  dir <- dirname(script)
  for (i in seq_len(limit)) {
    if (!is_within(dir, root)) break
    probe <- file.path(dir, marker)
    watch(probe)
    if (file.exists(probe)) return(dir)
    if (dir == root) break
    dir <- dirname(dir)
  }
  NULL
}

infer_project <- function(summaries, links, io, session, entries = NULL,
                          trees = new.env(parent = emptyenv())) {
  root <- session$root
  limit <- session$parameters$max_expansions
  if (is.null(entries)) entries <- names(Filter(function(x) !is.null(x$entry), summaries))
  result <- list(entries = as.list(entries), watch = list(), routes = list(),
                 bindings = list(), specializations = list(), failures = list())
  if (!length(entries)) return(list(io = io, report = result))
  tree <- function(path) {
    if (is.null(trees[[path]])) trees[[path]] <- infer_ast(summaries[[path]])
    trees[[path]]
  }
  by_file <- split(seq_along(io), vapply(io, function(x) x$script, ""))
  lines <- vapply(io, function(x) as.integer(x$location$line), 1L)
  heads <- vapply(io, function(x) sub("^.*::", "", x$rule), "")
  effects <- list()
  failed <- character()
  watch <- function(path) result$watch[[entry]] <<- union(result$watch[[entry]], path)
  record <- function(i, value, site, condition, operand) {
    old <- io[[i]]
    if (!length(old$path$unresolved) || !old$operation %in% c("read", "write") ||
        old$resource == "code" || "quoted" %in% unlist(old$context)) return()
    key <- if (is.null(site)) as.character(i) else paste(entry, site$line, site$column, old$id, sep = ":")
    if (!is.character(value) || anyNA(value) || length(value) != 1L || !startsWith(value, "/")) {
      failed <<- union(failed, key)
      return()
    }
    item <- effects[[key]]
    if (is.null(item)) {
      path <- new_path_result(operand)
      path$expression <- old$path$expression %or% path$expression
      item <- list(i = i, path = path, entry = entry, site = site)
    }
    item$path <- add_path_value(item$path, known_value(value), list(
      cwd = root, when = as.list(c(paste0("inferred Rscript: ", entry), condition)),
      uncertainty = character(), reachability = "potential"
    ), old$resource == "plot", limit)
    effects[[key]] <<- item
  }
  analyze <- function(entry, args, profile) {
    defs <- list()
    imports <- Filter(function(l) identical(l$script, entry) && !is.null(l$target), links)
    declared <- session$spec$profiles[[entry]]
    globals <- lapply(declared$bindings, function(x) x$value)
    entry_values <- summaries[[entry]]$entry$bindings
    origin <- if (!is.null(profile)) paste0("profile = ", profile)
    if (!is.null(declared)) origin <- c(origin, paste0("declared launch: ", session$spec$hash))
    budget <- limit * 200
    iterations <- 0L
    routes <- list()
    cwd <- declared$constants$cwd %or% root
    register <- function(x, file, ref) {
      if (!is_call_named(x, "<-") || !is.symbol(x[[2L]]) || !is_call_named(x[[3L]], "function")) return()
      name <- as.character(x[[2L]])
      defs[[name]] <<- list(fn = x[[3L]], file = file, ref = ref,
                            ambiguous = !is.null(defs[[name]]))
    }
    visit <- function(x, env, file, ref, site = NULL, cond = character(), stack = character(),
                      depth = 0L, collect = TRUE) {
      budget <<- budget - 1L
      if (missing(x) || budget < 0 || depth > min(50L, limit)) return(NULL)
      if (is.symbol(x)) {
        name <- as.character(x)
        if (nzchar(name)) return(env[[name]])
        return(NULL)
      }
      if (!is.call(x)) {
        if (is.atomic(x) && !anyNA(x) && length(x) <= limit &&
            sum(nchar(as.character(x), type = "bytes")) <= 1048576) return(x)
        return(NULL)
      }
      id <- call_identity(x[[1L]])
      op <- id$name
      if (is.null(op) || !nzchar(op) || op %in% c("function", "quote", "substitute", "expression", "~", "alist")) return(NULL)
      recur <- function(z, frame = env, loc = ref, when = cond, emit = collect) {
        visit(z, frame, file, loc, site, when, stack, depth + 1L, emit)
      }
      if (op == "{") {
        value <- NULL
        refs <- attr(x, "srcref")
        for (j in seq_along(x)[-1L]) {
          z <- x[[j]]
          loc <- refs[[j]] %or% ref
          value <- recur(z, env, loc)
          if (is_call_named(z, "<-") && is.symbol(z[[2L]])) {
            env[as.character(z[[2L]])] <- list(value)
          } else if (is.call(z) && !is_call_named(z, "function")) {
            env[intersect(names(env), bound_names(as.expression(list(z))))] <- list(NULL)
          }
        }
        return(value)
      }
      if (op == "<-") return(recur(x[[3L]]))
      if (op == "for" && is.symbol(x[[2L]])) {
        # A loop-carried binding is unknown until assigned in this iteration.
        changed <- intersect(names(env), bound_names(as.expression(list(x[[4L]]))))
        seq <- recur(x[[3L]])
        env[changed] <- list(NULL)
        k <- as.character(x[[2L]])
        if (is.null(seq) || anyNA(seq) || length(seq) + iterations > limit) {
          env[k] <- list(NULL)
          recur(x[[4L]], env, when = c(cond, "unknown iteration"))
        } else {
          iterations <<- iterations + length(seq)
          for (v in seq) {
            env[[k]] <- v
            recur(x[[4L]], env, when = c(cond, paste(k, "=", v)))
          }
        }
        return(NULL)
      }
      if (op == "if") {
        test <- recur(x[[2L]])
        if (isTRUE(test)) return(recur(x[[3L]]))
        if (!isFALSE(test)) recur(x[[3L]], when = c(cond, paste0(file, ":", ref[1], " then")))
        if (length(x) == 4L) {
          if (isFALSE(test)) return(recur(x[[4L]]))
          recur(x[[4L]], when = c(cond, paste0(file, ":", ref[1], " else")))
        }
        return(NULL)
      }
      if (op %in% c("repeat", "while", "local", "eval", "bquote")) return(NULL)
      if (op == "commandArgs" && !op %in% names(env) && (is.null(id$package) || id$package == "base")) {
        if (length(x) == 2L && identical(x[[2L]], TRUE)) return(args)
        if (length(x) == 1L || (length(x) == 2L && identical(x[[2L]], FALSE))) {
          return(structure(paste0("--file=", file.path(root, entry)), argv = TRUE))
        }
      }
      a <- as.list(x)[-1L]
      if (op %in% c("assign", "rm", "remove", "evalq", "<<-")) return(NULL)
      if (op == "list" && length(a) <= limit && !is.null(names(a)) && all(nzchar(names(a)))) {
        return(stats::setNames(rep(NA_character_, length(a)), names(a)))
      }
      if (op == "vapply" && length(a) == 3L && identical(a[[2L]], quote(shQuote))) return(recur(a[[1L]]))
      if (collect && op %in% heads && length(ref)) {
        idx <- by_file[[file]]
        idx <- idx[heads[idx] == op & lines[idx] >= ref[1] & lines[idx] <= ref[3]]
        if (length(idx) == 1L) {
          old <- io[[idx]]
          # The native pipe has already been lowered by the R parser.
          # Match the real call instead of reparsing a displayed expression.
          rule <- lookup_io_rule(session$rule_index, id)
          if (!is.null(rule) && identical(old$rule, paste(rule$package, rule$name, sep = "::")) &&
              length(old$path$unresolved) && !any(unlist(old$context) %in% c("quoted", "inactive")) &&
              identical("function" %in% unlist(old$context), !is.null(site))) {
            arg <- path_argument(x, rule)
            if (is.null(arg$reason) && !isTRUE(arg$file_or_command)) {
              record(idx, recur(arg$expr, emit = FALSE), site, cond, arg$expr)
            }
          }
        }
      }
      values <- lapply(a, function(z) if (!missing(z)) recur(z))
      if (op == "system2" && collect && length(values) >= 2L &&
          length(values[[1L]]) == 1L && values[[1L]] %in% c("Rscript", "quarto")) {
        routes[[length(routes) + 1L]] <<- list(script = entry, profile = profile,
          line = site$line %or% ref[1], cwd = cwd, command = values[[1L]], args = as.list(values[[2L]]),
          when = as.list(cond), resolved = !is.null(values[[2L]]))
      }
      def <- if (is.null(id$package)) defs[[op]]
      if (!is.null(def)) {
        if ("<<-" %in% all.names(def$fn[[3L]])) {
          affected <- intersect(names(globals), infer_nonlocal(def$fn[[3L]]))
          globals[affected] <<- list(NULL)
        }
        if (def$ambiguous || op %in% stack || paste0("launch::", op) %in% names(session$spec$wrappers)) return(NULL)
        fn <- def$fn
        params <- as.list(fn[[2L]])
        tags <- match_io_tags(names(a) %or% rep("", length(a)), names(params))
        if (is.null(tags) || (any(!nzchar(tags)) && !"..." %in% names(params))) return(NULL)
        frame <- globals
        for (k in names(params)) {
          if (k == "...") {
            dots <- values[!tags %in% names(params)]
            if (any(vapply(dots, is.null, logical(1)))) return(NULL)
            frame[[k]] <- unlist(dots, use.names = FALSE)
          } else if (k %in% tags) {
            frame[k] <- values[match(k, tags)]
          } else {
            frame[k] <- list(recur(params[[k]], frame, emit = FALSE))
          }
        }
        body <- fn[[3L]]
        if ("repeat" %in% all.names(body)) return(infer_marker(body, frame, root, watch, limit))
        callsite <- site %or% list(line = ref[1], column = ref[5], end_line = ref[3],
                                  end_column = ref[6], name = op)
        return(visit(body, frame, def$file, def$ref, callsite, c(cond, op),
                     c(stack, op), depth + 1L, collect))
      }
      if (!is.null(id$package) && id$package != "base" && !(id$package == "stringr" && op == "str_c")) return(NULL)
      if (op %in% names(env)) return(NULL)
      if (op == "file.path" && "..." %in% names(env) && length(a) == 2L &&
          identical(a[[2L]], quote(...)) && !is.null(values[[2L]])) {
        values <- c(values[1L], as.list(values[[2L]]))
      }
      if (op == "normalizePath" && length(values) && is.character(values[[1L]]) &&
          length(values[[1L]]) == 1L && startsWith(values[[1L]], "/")) return(values[[1L]])
      infer_primitive(op, values, limit)
    }
    ast <- tree(entry)
    refs <- attr(ast, "srcref")
    for (j in seq_along(ast)) {
      x <- ast[[j]]
      ref <- refs[[j]]
      if (is_call_named(x, "<-") && !is.symbol(x[[2L]])) {
        targets <- intersect(names(globals), all.names(x[[2L]], functions = FALSE))
        globals[targets] <- list(NULL)
      }
      if (is_call_named(x, "source")) {
        if (length(x) != 2L || !any(vapply(imports, function(l) l$location$line == ref[1], logical(1)))) {
          globals <- list()
          defs <- list()
          next
        }
        for (link in imports) if (link$location$line == ref[1]) {
          src <- tree(link$target)
          for (k in seq_along(src)) {
            z <- src[[k]]
            if (is_call_named(z, "<-") && is.symbol(z[[2L]])) {
              name <- as.character(z[[2L]])
              globals[name] <- list(NULL)
              if (!is_call_named(z[[3L]], "function")) {
                defs[[name]] <- NULL
                if (is.atomic(z[[3L]])) globals[name] <- list(z[[3L]])
              }
            }
            register(z, link$target, attr(src, "srcref")[[k]])
          }
        }
        next
      }
      register(x, entry, ref)
      if ("<<-" %in% all.names(x)) {
        changed <- intersect(names(globals), infer_nonlocal(x))
        globals[changed] <- list(NULL)
      }
      if (is_call_named(x, "if") && is_call_named(x[[2L]], "!") &&
          is_call_named(x[[2L]][[2L]], "length") && length(x) == 3L &&
          is.symbol(x[[2L]][[2L]][[2L]]) && identical(args, character())) {
        branch <- x[[3L]]
        if (is_call_named(branch, "{") && length(branch) == 2L) branch <- branch[[2L]]
        arg <- x[[2L]][[2L]][[2L]]
        if (is_call_named(branch, "<-") && identical(branch[[2L]], arg) &&
            identical(globals[[as.character(arg)]], character())) x <- branch
      }
      if (is_call_named(x, "setwd")) {
        dir <- visit(x[[2L]], globals, entry, ref, collect = FALSE)
        cwd <- if (is.character(dir) && length(dir) == 1L && startsWith(dir, "/")) dir
      }
      value <- visit(x, globals, entry, ref, cond = origin)
      if (any(all.names(x) %in% c("assign", "rm", "remove", "eval", "evalq")) &&
          !(is_call_named(x, "<-") && is_call_named(x[[3L]], "function"))) {
        globals <- list()
        defs <- list()
        next
      }
      if (is_call_named(x, "<-") && is.symbol(x[[2L]])) {
        name <- as.character(x[[2L]])
        globals[name] <- list(entry_values[[name]]$value %or% value)
        entry_values[[name]] <- NULL
        if (!is_call_named(x[[3L]], "function")) defs[[name]] <- NULL
      } else if (is.call(x)) {
        globals[intersect(names(globals), bound_names(as.expression(list(x))))] <- list(NULL)
      }
    }
    if (budget < 0) stop("inference_budget_exhausted")
    result$bindings[[entry]] <<- lapply(Filter(function(x) is.character(x) &&
      length(x) && !anyNA(x) && all(startsWith(x, "/")), globals), as.list)
    for (route in routes) {
      if (identical(route$command, "Rscript")) {
        paths <- Filter(function(x) is.character(x) && endsWith(x, ".R"), route$args)
        if (length(paths) == 1L) {
          path <- paths[[1L]]
          if (!startsWith(path, "/") && !is.null(route$cwd)) path <- file.path(route$cwd, path)
          target <- index_relative(path, root)
          if (valid_policy_path(target, FALSE)) watch(file.path(root, target))
          if (target %in% session$inventory$scripts && startsWith(path, "/")) {
            route$target <- target
          }
        }
      }
      result$routes[[length(result$routes) + 1L]] <<- route
    }
  }
  for (entry in entries) {
    args <- session$spec$profiles[[entry]]$args
    tryCatch({
      profiles <- if (is.null(args)) infer_profiles(tree(entry), limit)
      if (length(profiles)) {
        for (profile in profiles) analyze(entry, profile, profile)
      } else analyze(entry, args, NULL)
    }, error = function(e) {
      result$failures[[entry]] <<- conditionMessage(e)
    })
  }
  for (key in names(effects)) {
    item <- effects[[key]]
    if (item$entry %in% names(result$failures)) next
    old <- io[[item$i]]
    if (is.null(item$site)) {
      if (key %in% failed || any(vapply(old$path$unresolved, function(u)
          u$reachability != "potential" || u$reason %in% c("expansion_limit", "launch_binding_conflict"),
          logical(1)))) next
      existing <- vapply(old$path$candidates, function(x) x$value, "")
      if (!all(existing %in% vapply(item$path$candidates, function(x) x$value, ""))) next
      io[[item$i]]$path <- finish_path_result(item$path)
    } else {
      rec <- old
      rec$script <- item$entry
      rec$location <- item$site[setdiff(names(item$site), "name")]
      rec$call <- item$site$name
      rec$id <- paste0("inferred:", key)
      rec$identity_group <- key_components("specialized", rec$script, rec$call, old$key)
      rec$key <- key_components(rec$identity_group, rec$location$line, rec$location$column)
      if (key %in% failed) item$path$unresolved <- old$path$unresolved
      rec$path <- finish_path_result(item$path)
      rec$context <- list("function")
      result$specializations[[rec$id]] <- list(origin = old$id, caller = rec$script,
        line = rec$location$line, function_name = rec$call)
      io[[length(io) + 1L]] <- rec
    }
  }
  list(io = io, report = result)
}

infer_profiles <- function(ast, limit) {
  if (!"system2" %in% all.names(ast)) return(NULL)
  sets <- list()
  arguments <- character()
  for (x in ast) {
    if (is_call_named(x, "<-") && is.symbol(x[[2L]])) {
      name <- as.character(x[[2L]])
      rhs <- x[[3L]]
      if (is_call_named(rhs, "commandArgs") && length(rhs) == 2L && isTRUE(rhs[[2L]])) {
        arguments <- c(arguments, name)
      }
      if (is_call_named(rhs, "c") && length(rhs) <= limit + 1L &&
          all(vapply(as.list(rhs)[-1L], is.character, logical(1)))) {
        sets[[name]] <- unlist(as.list(rhs)[-1L], use.names = FALSE)
      }
    }
    if (is_call_named(x, "if")) {
      test <- x[[2L]]
      if (is_call_named(test, "||")) test <- test[[3L]]
      if (is_call_named(test, "!")) test <- test[[2L]]
      if (is_call_named(test, "%in%") && is.symbol(test[[3L]]) &&
          is_call_named(test[[2L]], "[[") && is.symbol(test[[2L]][[2L]]) &&
          as.character(test[[2L]][[2L]]) %in% arguments && isTRUE(test[[2L]][[3L]] == 1)) {
        return(unique(sets[[as.character(test[[3L]])]]))
      }
    }
  }
  NULL
}

infer_nonlocal <- function(x) {
  if (missing(x) || !is.call(x) || is_call_named(x, "function")) return(character())
  if (is_call_named(x, "<<-")) return(all.names(x[[2L]], functions = FALSE))
  unlist(lapply(as.list(x)[-1L], infer_nonlocal), use.names = FALSE)
}
