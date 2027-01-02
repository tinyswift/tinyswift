//! Recursive-descent parser producing the AST.

mod builders;

use crate::ast::*;
use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{StrPart, Tok, Token};
use crate::observers::{self, Owner};
use crate::operators::{self, Assoc, Fix, STEP};
use crate::wrappers::{self, Inner, Start, Wrapped, Wrapper};
use crate::yields;
use std::collections::{HashMap, HashSet};

pub fn parse(tokens: Vec<Token>) -> Result<Program> {
    parse_source(tokens, None)
}

/// Parses with the source at hand, which `#expect` quotes in its messages.
pub fn parse_source(tokens: Vec<Token>, source: Option<std::rc::Rc<crate::diag::SourceFile>>) -> Result<Program> {
    let conditions = source.as_ref().map(|f| f.conditions.clone()).unwrap_or_default();
    let tokens = match &source {
        Some(f) => crate::conditional::resolve(tokens, &f.conditions, &f.modules)?,
        None => crate::conditional::resolve(tokens, &Default::default(), &[])?,
    };
    let mut tokens = tokens;
    let tests = crate::testing::expand(&mut tokens, source.as_deref())?;
    let test_uses = crate::testing::uses(&tokens, &tests);
    let tokens = crate::regex::expand(tokens)?;
    let (tokens, unavailable) = crate::unavailable::drop(tokens);
    let tokens = crate::value_generics::expand(tokens)?;
    let tokens = crate::token_rules::unmark_branches(tokens);
    let tokens = global_actors(tokens);
    let tokens = crate::packs::expand(tokens)?;
    let tokens = match &source {
        Some(f) => crate::modules::qualify(tokens, f),
        None => tokens,
    };
    crate::token_rules::check(&tokens)?;
    let (mut tokens, operators) = operators::resolve(tokens)?;
    let local_types = crate::local_types::rename(&mut tokens)?;
    crate::nested_protocols::expand(&mut tokens)?;
    crate::tuple_properties::expand(&mut tokens);
    crate::class_bounds::expand(&mut tokens);
    crate::raw_values::expand(&mut tokens)?;
    let wrappers = wrappers::find(&mut tokens)?;
    wrappers::parameters(&mut tokens, &wrappers);
    crate::any_patterns::expand(&mut tokens);
    crate::library_aliases::expand(&mut tokens);
    if source.is_some() {
        // (Not the library.)
        crate::string_views::expand(&mut tokens);
    }
    crate::ns_errors::expand(&mut tokens);
    crate::token_rules::plain_filters(&mut tokens);
    let builders = builders::find(&mut tokens)?;
    let any = find_any(&tokens);
    let codable = tokens.iter().any(|t| crate::sema::CODABLE.contains(&word_of(t)));
    let (more, more_collections, buffers) = crate::sema::more::uses(&tokens);
    let (dates, decimals, urls) = crate::sema::more::uses_formats(&tokens);
    let regex_builder = crate::regex::imports_builder(&tokens);
    let regex = regex_builder || crate::sema::more::uses_regex(&tokens);
    let mirrors = crate::sema::more::uses_mirrors(&tokens);
    let key_paths = crate::sema::more::uses_key_paths(&tokens);
    let extras = crate::sema::extras::uses(&tokens);
    let (sets, notifies, counts) = crate::sema::extras::needs(&extras);
    let codable = codable || extras.contains(&"jsonObjects");
    let dates = dates
        || ["dateFormats", "normalForms", "dateIntervals", "logs", "numberLocales", "isoDates"]
            .iter()
            .any(|s| extras.contains(s));
    let urls = urls || extras.contains(&"encodings");
    let regex = regex || extras.contains(&"nsRegex");
    let (dispatch, threads) = crate::sema::more::uses_queues(&tokens);
    let (threads, more, decimals) = (
        threads || notifies,
        more || notifies || extras.contains(&"nsStrings") || extras.contains(&"objects"),
        decimals || counts,
    );
    let (more, more_collections) = (more || mirrors, more_collections || mirrors);
    let task_locals = wrappers::uses_task_locals(&tokens);
    let async_sequences = tokens.iter().any(|t| crate::sema::ASYNC_SEQUENCES.contains(&word_of(t)));
    let collections = more_collections
        || sets
        || buffers
        || regex
        || crate::sema::more::uses_data(&tokens)
        || crate::sema::more::uses_set_indexes(&tokens)
        || tokens.iter().any(|t| {
            crate::sema::COLLECTIONS.contains(&word_of(t)) || matches!(word_of(t), "RangeExpression" | "relative")
        });
    let (mut access, bodies) = access_marks(&tokens);
    let (main_actor, main_actor_elsewhere) = main_actor_marks(&tokens);
    let sendable_names = crate::token_rules::sendable_names(&tokens);
    let tokens = drop_access_modifiers(tokens);
    let (tokens, unsafe_decls) = take_safety_attributes(tokens);
    let primaries = primary_types(&tokens);
    let type_macros = type_macros(&tokens, &primaries);
    let mut p = Parser {
        pending_extern: None,
        in_mutating: false,
        source,
        toks: tokens,
        operators: std::rc::Rc::new(operators),
        primaries: std::rc::Rc::new(primaries),
        type_macros: std::rc::Rc::new(type_macros),
        expanding: 0,
        left_group: None,
        pos: 0,
        vars_from: None,
        at_top: false,
        observed_globals: TypeBody::default(),
        wrappers: std::rc::Rc::new(wrappers),
        builders: std::rc::Rc::new(builders),
        built: 0,
        wrapped: Vec::new(),
        assigned_branch: None,
        same_access: Vec::new(),
        loop_depth: 0,
        type_depth: 0,
        switch_depth: 0,
        labels: Vec::new(),
        no_trailing: false,
        in_pattern: false,
        in_defer: false,
        yielding: None,
        saw_discard: false,
        saw_replaced_self: false,
        alias_owner: None,
        nested_aliases: Vec::new(),
        in_expr: false,
        unsafe_spans: Vec::new(),
        unchecked: false,
        unchecked_sendable: Vec::new(),
        final_classes: Vec::new(),
        nonisolated: Vec::new(),
        required_inits: Vec::new(),
        final_members: Vec::new(),
        class_members: Vec::new(),
        convenience_inits: Vec::new(),
        used_params: 0,
        async_lets: Vec::new(),
        branch_vars: Vec::new(),
        after: Vec::new(),
        block_ends: HashMap::new(),
        nest_prefix: String::new(),
        interpolated: false,
        imports: Vec::new(),
        module_imports: Vec::new(),
        mains: Vec::new(),
    };
    let mut program = p.program()?;
    crate::sema::interpolation::add_companions(&mut program.items);
    for (from, to) in std::mem::take(&mut p.same_access) {
        if let Some(&mark) = access.get(&from) {
            access.insert(to, mark);
        }
    }
    for &(name, at) in &p.wrapped {
        if let Some(&mark) = access.get(&name) {
            access.insert(at + 1, mark);
        }
        let level = AccessLevel::Private;
        access.insert(at, AccessMark { level, set: level, explicit: true });
    }
    let word = |t: &Token, w: &str| matches!(&t.tok, Tok::Ident(n) if n == w);
    program.says_as_any = p.toks.windows(2).any(|t| word(&t[0], "as") && word(&t[1], "Any"));
    program.wrapped = p.wrapped.iter().map(|w| w.1).collect();
    program.access = access;
    program.bodies = bodies;
    program.unsafe_decls = unsafe_decls;
    program.main_actor = main_actor;
    program.main_actor_elsewhere = main_actor_elsewhere;
    program.local_types = local_types;
    program.any = any;
    program.codable = codable;
    program.collections = collections;
    program.unavailable = unavailable;
    program.more = more;
    program.more_collections = more_collections;
    program.buffers = buffers;
    program.dates = dates;
    program.urls = urls;
    program.regex = regex;
    program.regex_builder = regex_builder;
    program.mirrors = mirrors;
    program.key_paths = key_paths;
    (program.dispatch, program.threads) = (dispatch, threads);
    program.extras = extras;
    program.conditions = conditions;
    program.decimals = decimals;
    program.async_sequences = async_sequences;
    program.task_locals = task_locals;
    program.sendable_names = sendable_names;
    (program.tests, program.test_uses) = (tests, test_uses);
    Ok(program)
}

/// Whether the collection literal with the tokens `inside` (and more) has
/// texts next to numbers or truth values.
fn mixes_literals(inside: &[Token]) -> bool {
    let (mut depth, mut text, mut other) = (0, false, false);
    for (k, t) in inside.iter().enumerate() {
        let starts = k == 0 || matches!(inside[k - 1].tok, Tok::Comma | Tok::Colon);
        let key = matches!(inside.get(k + 1).map(|t| &t.tok), Some(Tok::Colon));
        match &t.tok {
            Tok::LParen | Tok::LBracket | Tok::LBrace => depth += 1,
            Tok::RParen | Tok::RBracket | Tok::RBrace if depth == 0 => break,
            Tok::RParen | Tok::RBracket | Tok::RBrace => depth -= 1,
            _ if depth > 0 || !starts || key => {}
            Tok::Str(_) => text = true,
            Tok::Int(_) | Tok::Float(_) | Tok::True | Tok::False => other = true,
            _ => {}
        }
    }
    text && other
}

/// The first `Any`, `any P` or cast: what makes a value of any type one.
fn find_any(tokens: &[Token]) -> Option<Span> {
    tokens.iter().enumerate().find_map(|(i, t)| match &t.tok {
        Tok::Ident(n)
            if matches!(
                n.as_str(),
                "Any"
                    | "AnyHashable"
                    | "is"
                    | "Mirror"
                    | "dump"
                    | "FileManager"
                    | "FileHandle"
                    | "Pipe"
                    | "JSONSerialization"
                    | "NotificationCenter"
                    | "Notification"
                    | "Timer"
                    | "NSObject"
                    | "NSNull"
                    | "NSError"
                    | "CustomNSError"
                    | "CocoaError"
                    | "executableURL"
            ) =>
        {
            Some(t.span)
        }
        Tok::Ident(n) if crate::sema::more::KEY_PATH_NAMES.contains(&n.as_str()) => Some(t.span),
        Tok::Ident(n) if n == "as" => {
            let after = matches!(tokens.get(i + 1).map(|t| &t.tok), Some(Tok::Question | Tok::Bang));
            let bound = i > 1 && matches!(tokens[i - 2].tok, Tok::Let | Tok::Var);
            (after || bound).then_some(t.span)
        }
        Tok::LBracket if mixes_literals(&tokens[i + 1..]) => Some(t.span),
        Tok::Ident(n) if n == "any" => match tokens.get(i + 1).map(|t| &t.tok) {
            Some(Tok::Ident(p)) if !matches!(p.as_str(), "Error" | "AnyObject") => Some(t.span),
            _ => None,
        },
        Tok::Ident(n) if IN_ANY.contains(&n.as_str()) && is_type(tokens, i) => Some(t.span),
        Tok::Str(parts) => parts.iter().find_map(|p| match p {
            StrPart::Interp(inner) => find_any(inner),
            StrPart::Lit(_) => None,
        }),
        _ => None,
    })
}

/// The library's protocols that built-in types conform to.
/// `(<)` as the closure that it is, which parameter types say more about.
fn bare_closure(e: Expr) -> Expr {
    match e.kind {
        ExprKind::Paren(inner) if matches!(inner.kind, ExprKind::Closure(_)) => *inner,
        _ => e,
    }
}

/// What makes a `t`: for `Set<_>(...)`, whose type arguments come from the
/// value, its name alone.
fn callee_of(t: TypeRef) -> Callee {
    let open = |t: &TypeRef| matches!(&t.kind, TypeRefKind::Name(n) if n == PLACEHOLDER);
    let name = match &t.kind {
        TypeRefKind::Generic(n, args) if args.iter().all(open) => n.clone(),
        TypeRefKind::Array(a) if open(a) => "Array".to_string(),
        TypeRefKind::Dict(k, v) if open(k) && open(v) => "Dictionary".to_string(),
        _ => return Callee::Type(t),
    };
    Callee::Name(name, t.span)
}

/// The type `_`.
pub const PLACEHOLDER: &str = "$_";

const IN_ANY: [&str; 6] =
    ["Equatable", "Hashable", "Comparable", "CustomStringConvertible", "CustomDebugStringConvertible", "Sendable"];

/// Whether the name of a protocol at `i` stands for `any` of it, as in
/// `let x: P`, and not for what something conforms to.
fn is_type(tokens: &[Token], i: usize) -> bool {
    let tok = |back: usize| i.checked_sub(back).map(|k| &tokens[k].tok);
    let word = |t: Option<&Tok>, all: &[&str]| matches!(t, Some(Tok::Ident(n)) if all.contains(&n.as_str()));
    match tok(1) {
        Some(Tok::Arrow | Tok::LBracket | Tok::Lt) => true,
        Some(Tok::Colon) => match tok(3) {
            Some(Tok::Let | Tok::Var | Tok::LParen | Tok::LBracket | Tok::Underscore) => true,
            Some(Tok::Comma) => {
                // In `(a: A, b: P)`, but not in `<A, B: P>`.
                let mut open = 0;
                for t in tokens[..i - 3].iter().rev() {
                    match t.tok {
                        Tok::RParen | Tok::RBracket | Tok::Gt => open += 1,
                        Tok::LParen | Tok::LBracket | Tok::Lt if open > 0 => open -= 1,
                        Tok::LParen | Tok::LBracket => return true,
                        Tok::Lt | Tok::LBrace | Tok::RBrace => return false,
                        _ => {}
                    }
                }
                false
            }
            // `with x: P`, a parameter with a label.
            t @ Some(Tok::Ident(_)) => !word(t, &["class", "actor", "protocol", "extension", "associatedtype", "some"]),
            _ => false,
        },
        Some(Tok::Assign) => word(tok(3), &["typealias"]),
        t => word(t, &["inout", "as"]),
    }
}

/// `(a: 1, a: 2)`: the elements of a tuple have names of their own.
fn distinct_labels<T>(elems: &[(Option<String>, T)], span: Span) -> Result<()> {
    let repeated = |i: usize| elems[i].0.is_some() && elems[..i].iter().any(|(l, _)| *l == elems[i].0);
    match (1..elems.len()).any(repeated) {
        true => Err(Diagnostic::error(span, "cannot create a tuple with a duplicate element label")),
        false => Ok(()),
    }
}

/// Drops `@safe` and `@unsafe` (SE-0458), returning the name of each
/// function or initializer declared `@unsafe`: with
/// `--strict-memory-safety`, calls of those must be marked `unsafe`.
fn take_safety_attributes(tokens: Vec<Token>) -> (Vec<Token>, Vec<Span>) {
    let is = |t: &Token, a: &str| matches!(&t.tok, Tok::Ident(n) if n == a);
    if !tokens.iter().any(|t| is(t, "@unsafe") || is(t, "@safe")) {
        return (tokens, Vec::new());
    }
    let mut decls = Vec::new();
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut newline = false;
    for (i, t) in tokens.iter().enumerate() {
        if is(t, "@unsafe") || is(t, "@safe") {
            if is(t, "@unsafe") {
                // The declaration's name: after `func`, or `init` itself,
                // before its body starts.
                for (j, d) in tokens.iter().enumerate().skip(i + 1) {
                    match d.tok {
                        Tok::Func => {
                            if let Some(n) = tokens.get(j + 1) {
                                decls.push(n.span);
                            }
                            break;
                        }
                        Tok::Init => {
                            decls.push(d.span);
                            break;
                        }
                        Tok::LBrace | Tok::RBrace | Tok::Var | Tok::Let | Tok::Struct | Tok::Enum => break,
                        _ => {}
                    }
                }
            }
            newline |= t.newline_before;
            continue;
        }
        let mut t = t.clone();
        t.newline_before |= newline;
        newline = false;
        out.push(t);
    }
    (out, decls)
}

/// The access level a token stands for if it is a modifier.
fn access_word(t: &Token) -> Option<AccessLevel> {
    match &t.tok {
        Tok::Ident(n) => AccessLevel::by_word(n),
        _ => None,
    }
}

/// Whether a declaration (or another modifier of it) starts at `t`, after a
/// modifier on the same line.
fn continues_decl(t: &Token) -> bool {
    !t.newline_before
        && match &t.tok {
            Tok::Func | Tok::Var | Tok::Let | Tok::Struct | Tok::Enum | Tok::Init | Tok::Mutating => true,
            Tok::Ident(n) => {
                matches!(
                    n.as_str(),
                    "class"
                        | "actor"
                        | "protocol"
                        | "extension"
                        | "typealias"
                        | "static"
                        | "final"
                        | "override"
                        | "subscript"
                        | "convenience"
                        | "required"
                        | "deinit"
                        | "weak"
                        | "unowned"
                        | "lazy"
                        | "nonisolated"
                        | "consuming"
                        | "borrowing"
                        | "nonmutating"
                        | "indirect"
                ) || access_word(t).is_some()
            }
            _ => false,
        }
}

/// If a modifier starts at `i`: its level, whether it is for the setter
/// (`private(set)`), and where the next token is.
fn access_modifier(tokens: &[Token], i: usize) -> Option<(AccessLevel, bool, usize)> {
    let level = access_word(tokens.get(i)?)?;
    let tok = |j: usize| tokens.get(j).map(|t| &t.tok);
    let set = tok(i + 1) == Some(&Tok::LParen)
        && matches!(tok(i + 2), Some(Tok::Ident(n)) if n == "set")
        && tok(i + 3) == Some(&Tok::RParen);
    let next = if set { i + 4 } else { i + 1 };
    (!tokens[i + 1..next].iter().any(|t| t.newline_before)).then_some((level, set, next))
}

/// The access levels of the declarations in types and at the top level
/// (`Program::access`), and `Program::bodies`.
fn access_marks(tokens: &[Token]) -> (HashMap<usize, AccessMark>, Vec<(usize, Span)>) {
    use AccessLevel::{FilePrivate, Internal, Open};
    let mut out = HashMap::new();
    let mut bodies = Vec::new();
    if !tokens.iter().any(|t| access_word(t).is_some()) {
        return (out, bodies);
    }
    // For each open brace that holds declarations: the level of those
    // without a modifier, and the highest one they can have.
    let mut around: Vec<Option<(AccessLevel, AccessLevel)>> = vec![Some((Internal, Open))];
    let mut next_body = None;
    // For each open brace: the entry of `bodies` it starts, if any.
    let mut open: Vec<Option<usize>> = Vec::new();
    let mut next_name = 0;
    let (mut level, mut set) = (None, None);
    let mut i = 0;
    while i < tokens.len() {
        let t = &tokens[i];
        let next = tokens.get(i + 1);
        match &t.tok {
            Tok::LBrace => {
                open.push(next_body.is_some().then_some(bodies.len()));
                if next_body.is_some() {
                    bodies.push((next_name, Span::new(t.span.start, usize::MAX)));
                }
                around.push(next_body.take());
                (level, set) = (None, None);
            }
            Tok::RBrace => {
                if around.len() > 1 {
                    around.pop();
                }
                if let Some(Some(b)) = open.pop() {
                    bodies[b].1.end = t.span.start;
                }
                (level, set) = (None, None);
            }
            // Braces left open in one file (an error found later) say
            // nothing about the next.
            Tok::Eof => {
                around.truncate(1);
                open.clear();
                next_body = None;
                (level, set) = (None, None);
            }
            _ => {}
        }
        let (default, most) = match around.last() {
            Some(&Some(levels)) => levels,
            // A type declared inside a function, see `local_types`.
            _ if matches!(next, Some(n) if matches!(&n.tok, Tok::Ident(n) if n.contains(crate::modules::MARK)))
                && (matches!(t.tok, Tok::Struct | Tok::Enum)
                    || matches!(&t.tok, Tok::Ident(w) if ["class", "actor", "protocol"].contains(&w.as_str()))) =>
            {
                (Internal, Open)
            }
            _ => {
                i += 1;
                continue;
            }
        };
        if let Some((l, for_set, after)) = access_modifier(tokens, i)
            && tokens
                .get(after)
                .is_some_and(|t| continues_decl(t) || matches!(&t.tok, Tok::Ident(a) if a.starts_with('@')))
        {
            *(if for_set { &mut set } else { &mut level }) = Some(l);
            i = after;
            continue;
        }
        let named = matches!(next, Some(n) if matches!(n.tok, Tok::Ident(_)));
        let word = match &t.tok {
            Tok::Ident(n) => n.as_str(),
            _ => "",
        };
        let is_type = matches!(t.tok, Tok::Struct | Tok::Enum)
            || named && matches!(word, "class" | "actor" | "protocol" | "extension");
        let declares = is_type
            || matches!(t.tok, Tok::Func | Tok::Let | Tok::Var | Tok::Init)
            || word == "typealias" && named
            || word == "subscript" && matches!(next, Some(n) if matches!(n.tok, Tok::LParen | Tok::Lt));
        if declares {
            let explicit = level.is_some();
            let own = level.take().unwrap_or(default).min(most);
            let mark = AccessMark { level: own, set: set.take().unwrap_or(own).min(own), explicit };
            out.insert(t.span.start, mark);
            if t.tok != Tok::Init && word != "subscript" {
                out.extend(next.map(|n| (n.span.start, mark)));
            }
            // `let (a, b) = ...`
            if matches!(t.tok, Tok::Let | Tok::Var) && matches!(next, Some(n) if n.tok == Tok::LParen) {
                let names = tokens[i + 1..].iter().take_while(|t| t.tok != Tok::RParen);
                out.extend(names.map(|n| (n.span.start, mark)));
            }
            next_body = is_type.then_some(match word {
                // An extension's modifier is the default for its members.
                // What is in a `private` type is visible wherever the type is.
                "extension" => (if explicit { own.max(FilePrivate) } else { Internal }, Open),
                "protocol" => (own.max(FilePrivate), own.max(FilePrivate)),
                _ => (Internal, own.max(FilePrivate)),
            });
            next_name = next.map_or(0, |n| n.span.start);
        }
        i += 1;
    }
    (out, bodies)
}

pub(crate) fn word_of(t: &Token) -> &str {
    match &t.tok {
        Tok::Ident(n) => n,
        _ => "",
    }
}

/// Drops the access modifiers, once `access_marks` has read them: a
/// modifier is a name followed on the same line by a declaration keyword
/// (or another modifier, or `(set)`).
fn drop_access_modifiers(tokens: Vec<Token>) -> Vec<Token> {
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    // The names that the program declares.
    let declares = |t: &Tok| match t {
        Tok::Struct | Tok::Enum | Tok::Func | Tok::Let | Tok::Var => true,
        // (Not `associatedtype Error: Swift.Error`.)
        Tok::Ident(n) => ["class", "actor", "protocol", "typealias"].contains(&n.as_str()),
        _ => false,
    };
    let declared: HashSet<&str> = tokens.windows(2).filter(|w| declares(&w[0].tok)).map(|w| word_of(&w[1])).collect();
    // A dropped modifier's line break moves to the token after it.
    let mut newline = false;
    let mut i = 0;
    while i < tokens.len() {
        let t = &tokens[i];
        // Attributes that change nothing here: global-actor isolation
        // (see `main_actor_marks`), `@Sendable` (checked through the types), and optimization or warning hints. A closure's
        // `{ @MainActor in` loses its `in` too.
        if let Tok::Ident(a) = &t.tok
            && NO_OP_ATTRIBUTES.contains(&a.as_str())
        {
            let mut next = i + 1;
            if (a == "@inline" || a == "@_spi")
                && matches!(tokens.get(next..next + 3), Some([a, _, b]) if a.tok == Tok::LParen && b.tok == Tok::RParen)
            {
                next += 3;
            }
            if matches!(out.last().map(|t| &t.tok), Some(Tok::LBrace))
                && matches!(tokens.get(next).map(|t| &t.tok), Some(Tok::In))
            {
                next += 1;
            }
            newline |= t.newline_before;
            i = next;
            continue;
        }
        // `#warning("...")`; `#error` is for `token_rules`.
        if matches!(&t.tok, Tok::Ident(n) if n == "#warning")
            && matches!(tokens.get(i + 1..i + 4), Some([a, b, c])
                if a.tok == Tok::LParen && matches!(b.tok, Tok::Str(_)) && c.tok == Tok::RParen)
        {
            newline |= t.newline_before;
            i += 4;
            continue;
        }
        // Methods do not change the value unless they say so.
        let word = word_of(t);
        if word == "nonmutating" && matches!(tokens.get(i + 1).map(|t| &t.tok), Some(Tok::Func))
            || NO_OP_MODIFIERS.contains(&word) && tokens.get(i + 1).is_some_and(continues_decl)
        {
            newline |= t.newline_before;
            i += 1;
            continue;
        }
        // `Swift.Int` is `Int`, unless the program has a type of that name.
        if matches!(&t.tok, Tok::Ident(n) if n == "Swift")
            && matches!(tokens.get(i + 1).map(|t| &t.tok), Some(Tok::Dot))
            && !matches!(out.last().map(|t| &t.tok), Some(Tok::Dot))
            && tokens.get(i + 2).is_some_and(|t| !declared.contains(&word_of(t)))
        {
            newline |= t.newline_before;
            i += 2;
            continue;
        }
        // `String.StringInterpolation` is `DefaultStringInterpolation`.
        if word == "String"
            && matches!(tokens.get(i + 1).map(|t| &t.tok), Some(Tok::Dot))
            && tokens.get(i + 2).is_some_and(|t| word_of(t) == "StringInterpolation")
            && !matches!(out.last().map(|t| &t.tok), Some(Tok::Dot))
        {
            let mut t = t.clone();
            t.span = t.span.to(tokens[i + 2].span);
            t.tok = Tok::Ident("DefaultStringInterpolation".into());
            t.newline_before |= newline;
            newline = false;
            out.push(t);
            i += 3;
            continue;
        }
        if let Some(next) = no_op_attribute_end(&tokens, i) {
            newline |= t.newline_before;
            i = next;
            continue;
        }
        if let Some((_, _, next)) = access_modifier(&tokens, i)
            && tokens.get(next).is_some_and(continues_decl)
        {
            newline |= t.newline_before;
            i = next;
            continue;
        }
        let named = TYPE_NAMES
            .iter()
            .find(|(n, _)| *n == word)
            .filter(|(n, _)| !declared.contains(n) && !matches!(out.last().map(|t| &t.tok), Some(Tok::Dot)));
        let mut t = t.clone();
        if let Some((_, name)) = named {
            t.tok = Tok::Ident(name.to_string());
        }
        t.newline_before |= newline;
        newline = false;
        out.push(t);
        i += 1;
    }
    out
}

/// The library's, whose `Failure` is not known: a sequence throws if its
/// iterator says so.
const ASYNC_PROTOCOLS: [&str; 2] = ["AsyncSequence", "AsyncIteratorProtocol"];

/// What is marked with a type that has the mark `@globalActor` belongs to the
/// main actor instead: the main thread does that work, too, one after the
/// other.
fn global_actors(mut tokens: Vec<Token>) -> Vec<Token> {
    let mut actors = Vec::new();
    for (i, t) in tokens.iter().enumerate() {
        if word_of(t) == "@globalActor" {
            let declares =
                |t: &&Token| matches!(t.tok, Tok::Struct | Tok::Enum) || matches!(word_of(t), "class" | "actor");
            let at = tokens[i..].iter().position(|t| declares(&t)).map(|k| i + k + 1);
            actors.extend(at.and_then(|k| tokens.get(k)).map(|t| format!("@{}", word_of(t))));
        }
    }
    if actors.is_empty() {
        return tokens;
    }
    let mut newline = false;
    tokens.retain_mut(|t| {
        if word_of(t) == "@globalActor" {
            newline |= t.newline_before;
            return false;
        }
        t.newline_before |= std::mem::take(&mut newline);
        if actors.iter().any(|a| a == word_of(t)) {
            t.tok = Tok::Ident("@MainActor".into());
        }
        true
    });
    tokens
}

/// Finds what is marked `@MainActor`: the functions and types (where their
/// names start) and closures (where they start), and whether anything else
/// is.
fn main_actor_marks(tokens: &[Token]) -> (Vec<usize>, bool) {
    let word = |i: usize| match tokens.get(i).map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n.as_str(),
        _ => "",
    };
    let mut marks = Vec::new();
    let mut elsewhere = false;
    for i in 0..tokens.len() {
        // (`MainActor.run { .. }`)
        elsewhere |= word(i) == "MainActor" && tokens.get(i + 1).is_some_and(|t| t.tok == Tok::Dot);
        if word(i) != "@MainActor" {
            continue;
        }
        // Other attributes and modifiers may come before the declaration.
        let mut next = i + 1;
        while word(next).starts_with('@')
            || matches!(tokens.get(next).map(|t| &t.tok), Some(Tok::Mutating))
            || matches!(
                word(next),
                "final"
                    | "static"
                    | "override"
                    | "public"
                    | "private"
                    | "fileprivate"
                    | "internal"
                    | "open"
                    | "package"
            )
        {
            next += 1;
        }
        // Tasks that use a stored variable are found by that.
        let stored = matches!(tokens.get(next).map(|t| &t.tok), Some(Tok::Var | Tok::Let))
            && tokens[next + 1..]
                .iter()
                .take_while(|t| !t.newline_before)
                .find(|t| matches!(t.tok, Tok::Assign | Tok::LBrace))
                .is_none_or(|t| t.tok == Tok::Assign);
        let declares = matches!(tokens.get(next).map(|t| &t.tok), Some(Tok::Func | Tok::Struct | Tok::Enum))
            || word(next) == "class";
        if declares && !word(next + 1).is_empty() {
            marks.push(tokens[next + 1].span.start);
        } else if i > 0
            && tokens[i - 1].tok == Tok::LBrace
            && matches!(tokens.get(i + 1).map(|t| &t.tok), Some(Tok::In | Tok::LParen | Tok::LBracket))
        {
            marks.push(tokens[i - 1].span.start);
        } else if !stored {
            elsewhere = true;
        }
    }
    (marks, elsewhere)
}

/// Modules whose declarations are there without an import, or that have
/// none that a program sees.
const IMPLICIT_MODULES: [&str; 5] = ["Testing", "XCTest", "Swift", "_Concurrency", "_StringProcessing"];

/// The parts of Foundation tinyswift provides, Swift's memory-mapped
/// registers and `Mutex` (see sema/stdlib.rs).
pub const LIBRARY_MODULES: [&str; 5] = ["Foundation", "_Volatile", "Synchronization", "Dispatch", "RegexBuilder"];

/// Modifiers the parser drops: they are about code that can be replaced
/// while the program runs, constants, and how `self` is passed.
const NO_OP_MODIFIERS: [&str; 3] = ["dynamic", "_const", "__consuming"];

/// Other names of types, most of them those of C.
const TYPE_NAMES: [(&str, &str); 16] = [
    ("Float32", "Float"),
    ("Float64", "Double"),
    ("CBool", "Bool"),
    ("CChar", "Int8"),
    ("CDouble", "Double"),
    ("CFloat", "Float"),
    ("CInt", "Int32"),
    ("CLong", "Int"),
    ("CLongLong", "Int64"),
    ("CShort", "Int16"),
    ("CSignedChar", "Int8"),
    ("CUnsignedChar", "UInt8"),
    ("CUnsignedInt", "UInt32"),
    ("CUnsignedLong", "UInt"),
    ("CUnsignedLongLong", "UInt64"),
    ("CUnsignedShort", "UInt16"),
];

/// Attributes the parser drops.
const NO_OP_ATTRIBUTES: [&str; 26] = [
    "@concurrent",
    "@_eagerMove",
    "@_noEagerMove",
    "@_borrowed",
    "@_nonoverride",
    "@_weakLinked",
    "@dynamicCallable",
    "@dynamicMemberLookup",
    "@MainActor",
    "@Sendable",
    "@preconcurrency",
    "@discardableResult",
    "@inlinable",
    "@usableFromInline",
    "@frozen",
    "@inline",
    "@rethrows",
    "@_alwaysEmitIntoClient",
    "@_inheritActorContext",
    "@_implicitSelfCapture",
    "@_assemblyVision",
    "@_fixed_layout",
    "@_transparent",
    "@_marker",
    "@_disfavoredOverload",
    "@_spi",
];

/// The systems `@available` and `#available` may name.
const PLATFORMS: [&str; 14] = [
    "macOS",
    "OSX",
    "iOS",
    "tvOS",
    "watchOS",
    "visionOS",
    "macCatalyst",
    "macOSApplicationExtension",
    "iOSApplicationExtension",
    "tvOSApplicationExtension",
    "watchOSApplicationExtension",
    "visionOSApplicationExtension",
    "macCatalystApplicationExtension",
    "Android",
];

/// The end of a version (`13`, `10.15` or `10.15.4`) that starts at token `i`.
fn version_end(tokens: &[Token], i: usize) -> Option<usize> {
    let number = |i: usize| matches!(tokens.get(i).map(|t| &t.tok), Some(Tok::Int(..) | Tok::Float(..)));
    if !number(i) {
        return None;
    }
    Some(match tokens.get(i + 1).map(|t| &t.tok) {
        Some(Tok::Dot) if number(i + 2) => i + 3,
        _ if number(i + 1) && !tokens[i + 1].space_before => i + 2,
        _ => i + 1,
    })
}

/// The end of `macOS 10.15, iOS 13,` at token `i`, with its last comma.
fn platform_versions(tokens: &[Token], mut i: usize) -> Option<usize> {
    let from = i;
    while matches!(tokens.get(i).map(|t| &t.tok), Some(Tok::Ident(n)) if PLATFORMS.contains(&n.as_str())) {
        i = version_end(tokens, i + 1)?;
        if tokens.get(i)?.tok != Tok::Comma {
            return None;
        }
        i += 1;
    }
    (i > from).then_some(i)
}

/// The end of the attribute at token `i`, if it has arguments and changes
/// nothing: `@available` is about other platforms or, with `deprecated`,
/// about warnings. (See `unavailable.rs` for what it makes unavailable.)
fn no_op_attribute_end(tokens: &[Token], i: usize) -> Option<usize> {
    let Tok::Ident(name) = &tokens[i].tok else { return None };
    let is = |i: usize, tok: Tok| tokens.get(i).is_some_and(|t| t.tok == tok);
    let word = |i: usize| match tokens.get(i).map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n.as_str(),
        _ => "",
    };
    if !is(i + 1, Tok::LParen) {
        return None;
    }
    if name == "@_semantics" {
        // Hints for Swift's optimizer; others ask for checks.
        let hint = match tokens.get(i + 2).map(|t| &t.tok) {
            Some(Tok::Str(parts)) => match parts.as_slice() {
                [StrPart::Lit(s)] => !s.starts_with("constant_evaluable") && !s.starts_with("oslog."),
                _ => false,
            },
            _ => false,
        };
        return (hint && is(i + 3, Tok::RParen)).then_some(i + 4);
    }
    if name == "@_optimize" || name == "@_effects" {
        return is(i + 3, Tok::RParen).then_some(i + 4);
    }
    if name != "@available" {
        return None;
    }
    let mut at = i + 2;
    if is(at, Tok::Star) {
        // `*, deprecated, message: "..."`
        at += 1;
    } else {
        // `macOS 10.15, iOS 13, *` or `swift 5.9`
        if let Some(end) = platform_versions(tokens, at)
            && is(end, Tok::Star)
        {
            return is(end + 1, Tok::RParen).then_some(end + 2);
        }
        if word(at) == "swift" {
            let known = matches!(&tokens.get(at + 1)?.tok, Tok::Int(v) if *v <= 6)
                || matches!(&tokens.get(at + 1)?.tok, Tok::Float(v) if *v < 7.0);
            if known {
                let end = version_end(tokens, at + 1)?;
                return is(end, Tok::RParen).then_some(end + 1);
            }
        } else if !PLATFORMS.contains(&word(at)) {
            return None;
        }
        at += 1;
    }
    // The long form is about one platform: `macOS, introduced: 10.15`.
    let platform = at;
    while is(at, Tok::Comma) {
        let named = is(at + 2, Tok::Colon);
        at = match word(at + 1) {
            "introduced" | "deprecated" | "obsoleted" if named => version_end(tokens, at + 3)?,
            "deprecated" => at + 2,
            // On a system of Apple's.
            "unavailable" if !is(i + 2, Tok::Star) => at + 2,
            "message" | "renamed" if named && matches!(tokens.get(at + 3).map(|t| &t.tok), Some(Tok::Str(_))) => at + 4,
            _ => return None,
        };
    }
    (at > platform && platform == i + 3 && is(at, Tok::RParen)).then_some(at + 1)
}

/// Whether every branch of an `if` or `switch` gives a value: whether it can
/// be used as an expression.
pub fn has_branch_values(s: &Stmt) -> bool {
    check_branches(s, &HashMap::new()).is_ok()
}

/// `ends` says where blocks end, by where their last statements start.
fn check_branches(s: &Stmt, ends: &HashMap<usize, Span>) -> Result<()> {
    let block = |b: &Block, what: &str| match &b.stmts[crate::any_patterns::bindings(b)..] {
        [Stmt { kind: StmtKind::Expr(_) | StmtKind::Throw(_), .. }] => Ok(()),
        [s @ Stmt { kind: StmtKind::If { .. } | StmtKind::Switch { .. }, .. }] => check_branches(s, ends),
        [] => Err(Diagnostic::error(s.span, format!("expected expression in branch of '{what}' expression"))),
        [.., last] => Err(Diagnostic::error(
            ends.get(&last.span.start).copied().unwrap_or(last.span),
            format!(
                "non-expression branch of '{what}' expression may only end with a 'throw'{}",
                if what == "switch" { " or 'fallthrough'" } else { "" }
            ),
        )),
    };
    match &s.kind {
        StmtKind::If { els: None, .. } => {
            Err(Diagnostic::error(s.span, "'if' must have an unconditional 'else' to be used as expression"))
        }
        StmtKind::If { then, els: Some(els), .. } => {
            block(then, "if")?;
            block(els, "if")
        }
        StmtKind::Switch { cases, .. } => cases.iter().try_for_each(|c| block(&c.body, "switch")),
        _ => unreachable!("only 'if' and 'switch' have branches"),
    }
}

/// The error for an `if` or `switch` (`word`) used as a part of an expression.
fn misplaced_branches(word: &str, span: Span) -> Diagnostic {
    let text = format!("'{word}' may only be used as expression in return, throw, or as the source of an assignment");
    Diagnostic::error(span, text)
}

/// Replaces the values of the branches (see `has_branch_values`) by what
/// `make` makes of them. These statements have the span of the value.
pub fn use_branch_values(s: &mut Stmt, make: &mut dyn FnMut(Expr) -> StmtKind) {
    let mut block = |b: &mut Block| match b.stmts.last_mut().expect("a branch") {
        s @ Stmt { kind: StmtKind::Expr(_), .. } => {
            let kind = std::mem::replace(&mut s.kind, StmtKind::Break(None));
            let StmtKind::Expr(e) = kind else { unreachable!() };
            s.span = e.span;
            s.kind = make(e);
        }
        Stmt { kind: StmtKind::Throw(_), .. } => {}
        s => use_branch_values(s, make),
    };
    match &mut s.kind {
        StmtKind::If { then, els, .. } => {
            block(then);
            els.iter_mut().for_each(block);
        }
        StmtKind::Switch { cases, .. } => cases.iter_mut().for_each(|c| block(&mut c.body)),
        _ => unreachable!("only 'if' and 'switch' have branches"),
    }
}

/// Stands for `@_extern` where a body is allowed.
const SILGEN: &str = "silgen";

/// The hidden field `discard self` sets.
pub const DISCARDED: &str = "$discarded";

/// The parameter of a setter.
fn new_value(name: String, ty: TypeRef, span: Span) -> Param {
    Param {
        label: None,
        name,
        ty,
        span,
        default: None,
        inout: false,
        convention: ParamConvention::Default,
        escaping: false,
        variadic: false,
        autoclosure: false,
    }
}

/// Those of Swift's own protocols that have one.
const PRIMARY: [(&str, &str); 5] = [
    ("RangeExpression", "Bound"),
    ("RawRepresentable", "RawValue"),
    ("Identifiable", "ID"),
    ("Strideable", "Stride"),
    ("SetAlgebra", "Element"),
];

/// The associated types that `protocol P<A, B>` names in its header, for
/// each such protocol in `tokens`: what `P<Int, Bool>` is about.
fn primary_types(tokens: &[Token]) -> HashMap<String, Vec<String>> {
    let name = |i: usize| match tokens.get(i).map(|t| &t.tok) {
        Some(Tok::Ident(n)) => Some(n.clone()),
        _ => None,
    };
    let mut out = HashMap::new();
    for p in ["Sequence", "IteratorProtocol"].iter().chain(&crate::sema::COLLECTIONS) {
        out.insert(p.to_string(), vec!["Element".to_string()]);
    }
    for (p, m) in PRIMARY {
        out.insert(p.to_string(), vec![m.to_string()]);
    }
    for p in ASYNC_PROTOCOLS {
        out.insert(p.to_string(), vec!["Element".to_string(), "Failure".to_string()]);
    }
    for i in 0..tokens.len() {
        if !matches!(&tokens[i].tok, Tok::Ident(w) if w == "protocol") {
            continue;
        }
        let Some(protocol) = name(i + 1) else { continue };
        let mut at = i + 3;
        let mut all = Vec::new();
        if tokens.get(i + 2).is_some_and(|t| t.tok == Tok::Lt) {
            while let Some(n) = name(at) {
                all.push(n);
                at += 1;
                if tokens.get(at).is_none_or(|t| t.tok != Tok::Comma) {
                    break;
                }
                at += 1;
            }
        }
        out.insert(protocol, all);
    }
    out
}

/// A `typealias`. Some stand for their text wherever they are used: generic
/// ones (`typealias Pair<T> = (T, T)`) and those for several protocols
/// (`typealias Both = P & Q`).
#[derive(Clone)]
struct TypeMacro {
    several: bool,
    params: Vec<String>,
    /// What follows the `=`.
    body: Vec<Token>,
    /// It stands for a generic type in a generic type: `Outer.Inner<A, B>`,
    /// with the parameters of both, for `Inner<B>` inside `Outer<A>`.
    nested: bool,
    /// The type that it is a member of, with the names of that type's
    /// parameters and of the types in it.
    owner: Option<(String, Vec<String>, Vec<String>)>,
}

/// The types around a token, while `type_macros` looks for aliases.
#[derive(Default)]
struct TypeScopes {
    /// The type that each open brace is of, or nothing.
    open: Vec<String>,
    /// The type whose brace comes next.
    next: String,
    params: HashMap<String, Vec<String>>,
    members: HashMap<String, Vec<String>>,
    /// Generic types in generic types.
    nested: Vec<(String, String, Vec<String>)>,
    /// The protocols and superclasses of types.
    parents: Vec<(String, Vec<String>)>,
}

impl TypeScopes {
    fn see(&mut self, tokens: &[Token], i: usize) {
        let word = match &tokens[i].tok {
            Tok::LBrace => return self.open.push(std::mem::take(&mut self.next)),
            Tok::RBrace => return drop(self.open.pop()),
            Tok::Struct => "struct",
            Tok::Enum => "enum",
            Tok::Ident(w) => w.as_str(),
            _ => return,
        };
        let types = ["struct", "enum", "class", "actor", "protocol", "extension"];
        let Some(Tok::Ident(name)) = tokens.get(i + 1).map(|t| &t.tok) else { return };
        let around = self.open.last().cloned().unwrap_or_default();
        let member = types.contains(&word) || matches!(word, "typealias" | "associatedtype");
        if member && !around.is_empty() && word != "extension" {
            self.members.entry(around.clone()).or_default().push(name.clone());
        }
        if !types.contains(&word) {
            return;
        }
        let mut full = if around.is_empty() { name.clone() } else { format!("{around}.{name}") };
        let mut at = i + 2;
        if word == "extension" {
            full = name.clone();
            while let [Token { tok: Tok::Dot, .. }, Token { tok: Tok::Ident(n), .. }, ..] = &tokens[at..] {
                full = format!("{full}.{n}");
                at += 2;
            }
        } else {
            let own = generic_names(tokens, &mut at);
            let mut all = self.params.get(&around).cloned().unwrap_or_default();
            if !own.is_empty() && !all.is_empty() {
                self.nested.push((full.clone(), around, own.clone()));
            }
            all.extend(own);
            self.params.insert(full.clone(), all);
        }
        if tokens.get(at).is_some_and(|t| t.tok == Tok::Colon) {
            let list = tokens[at..].iter().map(|t| &t.tok).take_while(|t| !matches!(t, Tok::LBrace | Tok::Where));
            let names = list.filter_map(|t| match t {
                Tok::Ident(n) => Some(n.clone()),
                _ => None,
            });
            self.parents.push((full.clone(), names.collect()));
        }
        self.next = full;
    }
}

/// The names in the list `<T: P, U>` that starts at `at`, if one does.
fn generic_names(tokens: &[Token], at: &mut usize) -> Vec<String> {
    let is = |i: usize, tok: &Tok| tokens.get(i).is_some_and(|t| t.tok == *tok);
    let mut names = Vec::new();
    let mut depth = 0;
    while let Some(t) = tokens.get(*at).filter(|t| depth > 0 || t.tok == Tok::Lt) {
        match &t.tok {
            Tok::Lt => depth += 1,
            Tok::Gt => depth -= 1,
            Tok::Ident(p) if depth == 1 && (is(*at - 1, &Tok::Lt) || is(*at - 1, &Tok::Comma)) => names.push(p.clone()),
            _ => {}
        }
        *at += 1;
        if depth == 0 {
            break;
        }
    }
    names
}

/// Names, and where they are.
type Names = Vec<(String, Span)>;

/// The aliases that are declared at the top level, and the generic ones in
/// types, which `Outer.Name` names.
fn type_macros(tokens: &[Token], primaries: &HashMap<String, Vec<String>>) -> HashMap<String, TypeMacro> {
    let is = |i: usize, tok: &Tok| tokens.get(i).is_some_and(|t| t.tok == *tok);
    let mut out = HashMap::new();
    let mut scopes = TypeScopes::default();
    for i in 0..tokens.len() {
        scopes.see(tokens, i);
        let (Tok::Ident(w), Some(Tok::Ident(name))) = (&tokens[i].tok, tokens.get(i + 1).map(|t| &t.tok)) else {
            continue;
        };
        if w != "typealias" {
            continue;
        }
        let mut at = i + 2;
        let params = generic_names(tokens, &mut at);
        let mut owner = None;
        if !scopes.open.is_empty() && !name.contains(crate::modules::MARK) {
            match scopes.open.last() {
                Some(o) if !o.is_empty() && !params.is_empty() => owner = Some((o.clone(), Vec::new(), Vec::new())),
                _ => continue,
            }
        }
        if !is(at, &Tok::Assign) {
            continue;
        }
        let mut body: Vec<Token> = Vec::new();
        let mut depth = 0;
        for t in &tokens[at + 1..] {
            let ended = t.newline_before && depth == 0 && !body.is_empty();
            if ended || matches!(t.tok, Tok::RBrace | Tok::Semi | Tok::Eof) {
                break;
            }
            depth += matches!(t.tok, Tok::LParen | Tok::LBracket | Tok::Lt) as i32;
            depth -= matches!(t.tok, Tok::RParen | Tok::RBracket | Tok::Gt) as i32;
            body.push(t.clone());
        }
        // (`typealias Ints = Store<Int>`, a protocol too.)
        let known = matches!(&body[..], [Token { tok: Tok::Ident(p), .. }, Token { tok: Tok::Lt, .. }, ..]
            if primaries.contains_key(p));
        let several = known
            || body.iter().any(|t| matches!(t.tok, Tok::Amp | Tok::Op(BinOp::BitAnd)))
                && body.iter().all(|t| {
                    matches!(
                        t.tok,
                        Tok::Ident(_) | Tok::Dot | Tok::Amp | Tok::Op(BinOp::BitAnd) | Tok::Lt | Tok::Gt | Tok::Comma
                    )
                });
        let mut end = tokens.last().unwrap().clone();
        end.tok = Tok::Eof;
        body.push(end);
        let name = owner.as_ref().map_or(name.clone(), |(o, ..)| format!("{o}.{name}"));
        out.insert(name, TypeMacro { several: several && owner.is_none(), params, body, nested: false, owner });
    }
    for (name, owner, params) in std::mem::take(&mut scopes.nested) {
        let owner = Some((owner, Vec::new(), Vec::new()));
        out.insert(name, TypeMacro { several: false, params, body: Vec::new(), nested: true, owner });
    }
    for (o, params, members) in out.values_mut().filter_map(|m| m.owner.as_mut()) {
        *params = scopes.params.remove(o).unwrap_or_default();
        *members = scopes.members.get(o).cloned().unwrap_or_default();
        scopes.params.insert(o.clone(), params.clone());
    }
    // Types have those of what they inherit from.
    while out.values().any(|m| m.owner.is_some()) {
        let mut more = Vec::new();
        for (child, parents) in &scopes.parents {
            for (name, m) in out.iter().filter(|(_, m)| m.owner.is_some()) {
                let Some((o, alias)) = name.rsplit_once('.').filter(|(o, _)| parents.iter().any(|p| p == o)) else {
                    continue;
                };
                let name = format!("{child}.{alias}");
                if o != child && !out.contains_key(&name) {
                    let owner = m.owner.as_ref().map(|(.., members)| (child.clone(), Vec::new(), members.clone()));
                    more.push((name, TypeMacro { owner, ..m.clone() }));
                }
            }
        }
        if more.is_empty() {
            break;
        }
        out.extend(more);
    }
    out
}

#[derive(Clone)]
struct Parser {
    /// Set to its convention by `@_extern` for the `func` that follows.
    pending_extern: Option<String>,
    /// Whether it is in a `mutating` method.
    in_mutating: bool,
    source: Option<std::rc::Rc<crate::diag::SourceFile>>,
    toks: Vec<Token>,
    pos: usize,
    /// After a declaration of a variable: its first token, and where its
    /// name starts. A comma may follow, and another variable.
    vars_from: Option<(usize, usize)>,
    /// Whether the statement that starts here is not in a function.
    at_top: bool,
    /// The accessors of global variables with observers.
    observed_globals: TypeBody,
    /// The property wrappers of the program, by name, and where the
    /// wrapped variables and those that hold their wrappers are.
    wrappers: std::rc::Rc<HashMap<String, Wrapper>>,
    /// The result builders and what they are for, and how many variables
    /// were made for them.
    builders: std::rc::Rc<builders::Builders>,
    built: usize,
    wrapped: Vec<(usize, usize)>,
    /// Where the `?` of a ternary whose first value is an assignment is.
    assigned_branch: Option<usize>,
    /// Variables with the access level of another one: where the names of
    /// both start.
    same_access: Vec<(usize, usize)>,
    operators: std::rc::Rc<operators::Table>,
    /// The precedence group of the operator to the left of the operand here.
    left_group: Option<usize>,
    loop_depth: usize,
    /// How many types the type that is read here is inside of, and itself.
    type_depth: usize,
    switch_depth: usize,
    /// Enclosing statement labels, and whether each labels a loop.
    labels: Vec<(String, bool)>,
    /// In a statement header (`if x {`), where `{` starts the body rather
    /// than a trailing closure.
    no_trailing: bool,
    /// In the expression of a pattern, which a `?` may follow (`case 1?:`).
    in_pattern: bool,
    /// Inside a `defer` body, which control flow may not leave.
    in_defer: bool,
    /// In a `_read` or (`true`) `_modify` accessor: where its `yield`s are.
    yielding: Option<(bool, Vec<Span>)>,
    /// The primary associated types of protocols (`protocol P<A>`).
    primaries: std::rc::Rc<HashMap<String, Vec<String>>>,
    type_macros: std::rc::Rc<HashMap<String, TypeMacro>>,
    /// How many type aliases around this one are being expanded.
    expanding: usize,
    /// The type whose body is being parsed, and whether it is generic.
    alias_owner: Option<(String, bool)>,
    /// `typealias` members of types, as top-level aliases named
    /// `Type.Name`, and nested types, as top-level types named so.
    nested_aliases: Vec<Item>,
    /// Whether the type being parsed starts an expression.
    in_expr: bool,
    /// Expressions marked `unsafe`.
    unsafe_spans: Vec<Span>,
    /// Set by `@unchecked Sendable` in a conformance list.
    unchecked: bool,
    /// The types declared (or extended) `@unchecked Sendable`.
    unchecked_sendable: Vec<(String, Span)>,
    /// The classes declared `final`.
    final_classes: Vec<(String, Span)>,
    /// Where the names of the methods declared `nonisolated` start.
    nonisolated: Vec<usize>,
    required_inits: Vec<usize>,
    final_members: Vec<usize>,
    class_members: Vec<usize>,
    convenience_inits: Vec<usize>,
    /// Of the closure being parsed: see `Closure::used_params`.
    used_params: usize,
    /// Where the names of the constants declared `async let` start.
    async_lets: Vec<usize>,
    /// Where the names of the variables start whose value an `if` or
    /// `switch` gives.
    branch_vars: Vec<usize>,
    /// Statements that follow the one just parsed.
    after: Vec<Stmt>,
    /// Where blocks of several statements end, by where the last one starts.
    block_ends: HashMap<usize, Span>,
    /// While parsing a nested type, its enclosing type's name and a dot.
    nest_prefix: String,
    /// Whether it parses the value in a string's `\(...)`.
    interpolated: bool,
    /// Library modules imported so far.
    imports: Vec<String>,
    /// Dependencies imported so far.
    module_imports: Vec<(String, Span)>,
    mains: Vec<Span>,
    /// Whether `discard self` appeared in the type being parsed.
    saw_discard: bool,
    /// Whether the type being parsed has a statement `self = ...` or
    /// `self.init(...)`.
    saw_replaced_self: bool,
}

/// The parameters, the result, `throws(E)` and `async` before a closure's `in`.
type ClosureHeader = (Vec<(String, Option<TypeRef>, Span)>, Option<TypeRef>, Option<Option<TypeRef>>, bool);

/// The tokens of arguments, if there are any.
type Given = Option<Vec<Token>>;

impl Parser {
    /// Runs `f` with trailing closures allowed or not.
    fn trailing<T>(&mut self, allowed: bool, f: impl FnOnce(&mut Self) -> Result<T>) -> Result<T> {
        let saved = std::mem::replace(&mut self.no_trailing, !allowed);
        let r = f(self);
        self.no_trailing = saved;
        r
    }

    fn peek(&self) -> &Tok {
        &self.toks[self.pos].tok
    }

    fn peek_at(&self, n: usize) -> &Tok {
        let i = (self.pos + n).min(self.toks.len() - 1);
        &self.toks[i].tok
    }

    fn tok(&self) -> &Token {
        &self.toks[self.pos]
    }

    fn span(&self) -> Span {
        self.toks[self.pos].span
    }

    fn prev_span(&self) -> Span {
        self.toks[self.pos.saturating_sub(1)].span
    }

    fn bump(&mut self) -> Token {
        if let Tok::Ident(n) = self.peek()
            && let Some(Ok(n)) = n.strip_prefix('$').map(str::parse::<usize>)
        {
            self.used_params = self.used_params.max(n + 1);
        }
        let t = self.toks[self.pos].clone();
        if self.pos < self.toks.len() - 1 {
            self.pos += 1;
        }
        t
    }

    fn eat(&mut self, t: &Tok) -> bool {
        if self.peek() == t {
            self.bump();
            true
        } else {
            false
        }
    }

    fn expect(&mut self, t: &Tok, what: &str) -> Result<Span> {
        if self.peek() == t {
            Ok(self.bump().span)
        } else {
            Err(Diagnostic::error(
                self.span(),
                format!("expected '{}' {}, found {}", t.spelling(), what, self.peek().describe()),
            ))
        }
    }

    fn ident(&mut self, what: &str) -> Result<(String, Span)> {
        match self.peek().clone() {
            // `try` is a keyword, not a name (the lexer keeps it an identifier
            // because it is also an operator prefix), unless it has backquotes.
            Tok::Ident(n) if n == "try" && self.span().end - self.span().start == n.len() => {
                Err(Diagnostic::error(self.span(), "keyword 'try' cannot be used as an identifier here"))
            }
            Tok::Ident(n) if !n.starts_with('@') => Ok((n, self.bump().span)),
            other => Err(Diagnostic::error(self.span(), format!("expected {what}, found {}", other.describe()))),
        }
    }

    /// After a statement: require a newline, ';', '}' or end of file.
    fn end_of_stmt(&mut self) -> Result<()> {
        let vars = self.vars_from.take();
        if *self.peek() == Tok::Comma
            && let Some((from, name)) = vars
        {
            // `let a = 1, b = 2` is `let a = 1; let b = 2`.
            let len = self.toks[from..].iter().position(|t| matches!(t.tok, Tok::Let | Tok::Var)).unwrap() + 1;
            let mut again = self.toks[from..from + len].to_vec();
            for t in &mut again {
                t.newline_before = false;
            }
            self.toks[self.pos].tok = Tok::Semi;
            self.bump();
            self.same_access.push((name, self.span().start));
            self.toks.splice(self.pos..self.pos, again);
            return Ok(());
        }
        if self.eat(&Tok::Semi) {
            return Ok(());
        }
        let t = self.tok();
        if t.newline_before
            || matches!(t.tok, Tok::RBrace | Tok::Eof)
            || self.switch_depth > 0 && matches!(t.tok, Tok::Case | Tok::Default)
        {
            Ok(())
        } else {
            Err(Diagnostic::error(t.span, "consecutive statements on a line must be separated by ';'"))
        }
    }

    /// `(a, _, (b, c))` after `let`. The inner tuple gets a hidden name here
    /// and a declaration of its own in `inner`, for after this one.
    fn tuple_names(&mut self, mutable: bool, inner: &mut Vec<Stmt>) -> Result<Vec<Option<(String, Span)>>> {
        self.expect(&Tok::LParen, "to start tuple pattern")?;
        let mut names = Vec::new();
        while *self.peek() != Tok::RParen {
            names.push(match self.peek().clone() {
                Tok::Underscore => {
                    self.bump();
                    None
                }
                Tok::LParen => {
                    let start = self.span();
                    let name = format!("$tuple{}", start.start);
                    let init = Expr::new(ExprKind::Name(name.clone()), start);
                    let at = inner.len();
                    let names = self.tuple_names(mutable, inner)?;
                    let kind = StmtKind::TupleDecl { mutable, names, init, types: Vec::new() };
                    inner.insert(at, Stmt { kind, span: start.to(self.prev_span()) });
                    Some((name, start))
                }
                Tok::Ident(n) => Some((n, self.bump().span)),
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!("expected a name in tuple pattern, found {}", other.describe()),
                    ));
                }
            });
            if !self.eat(&Tok::Comma) {
                break;
            }
        }
        self.expect(&Tok::RParen, "to end tuple pattern")?;
        Ok(names)
    }

    /// The type of a variable: `: T`, or for `a` in `var a, b: T` the one
    /// that follows the last name.
    fn var_type(&mut self) -> Result<Option<TypeRef>> {
        if self.eat(&Tok::Colon) {
            return self.type_ref().map(Some);
        }
        let mut n = 0;
        while *self.peek_at(n) == Tok::Comma && matches!(self.peek_at(n + 1), Tok::Ident(_)) {
            n += 2;
        }
        if n == 0 || *self.peek_at(n) != Tok::Colon {
            return Ok(None);
        }
        let saved = self.pos;
        self.pos += n + 1;
        let ty = self.type_ref();
        // In `var a, b: T = e`, `a` has no type.
        let alone = *self.peek() != Tok::Assign;
        self.pos = saved;
        ty.map(|t| alone.then_some(t))
    }

    /// `let shape: some Shape = value` has the type of its value, which
    /// `value as some Shape` checks.
    fn opaque_value(ty: Option<TypeRef>, value: Option<Expr>) -> (Option<TypeRef>, Option<Expr>) {
        match (ty, value) {
            (Some(ty @ TypeRef { kind: TypeRefKind::Opaque(..), .. }), Some(value)) => {
                let span = value.span;
                let (value, kind) = (Box::new(value), CastKind::As);
                (None, Some(Expr::new(ExprKind::Cast { value, kind, ty, target: Type::Unknown }, span)))
            }
            other => other,
        }
    }

    /// At `var name: T {`, a computed variable: goes to its `{`.
    fn computed_global(&mut self) -> Result<Option<(String, Span, TypeRef)>> {
        let (Tok::Var, Tok::Ident(name), Tok::Colon) = (self.peek(), self.peek_at(1), self.peek_at(2)) else {
            return Ok(None);
        };
        let name = name.clone();
        let saved = self.pos;
        let start = self.bump().span;
        let span = self.bump().span;
        self.bump();
        match self.type_ref() {
            Ok(_) if *self.peek() == Tok::LBrace && self.same_access.last().is_some_and(|s| s.1 == span.start) => {
                Err(several_computed(start))
            }
            Ok(_) if *self.peek() == Tok::LBrace && self.observed() => {
                Err(Diagnostic::error(span, "non-member observing properties require an initializer"))
            }
            Ok(ty) if *self.peek() == Tok::LBrace => Ok(Some((name, span, ty))),
            _ => {
                self.pos = saved;
                Ok(None)
            }
        }
    }

    /// The member types after `t`, as in `Stack<Int>.Node`. (In an
    /// expression, what follows can also be an enum case.)
    fn member_types(&mut self, mut t: TypeRef) -> Result<TypeRef> {
        while (!self.in_expr || self.at_generic_member(&t))
            && *self.peek() == Tok::Dot
            && !self.tok().space_before
            && matches!(self.peek_at(1), Tok::Ident(n) if n.starts_with(|c: char| c.is_uppercase()) && n != "Type")
        {
            self.bump();
            let (m, span) = self.ident("member type name")?;
            // `Outer<Int>.Name<String>`
            if let Some((outer, _)) = crate::sema::generic_name(&t)
                && *self.peek() == Tok::Lt
                && !self.tok().space_before
            {
                let name = format!("{outer}.{m}");
                self.bump();
                let mut args = vec![self.type_ref()?];
                while self.eat(&Tok::Comma) {
                    args.push(self.type_ref()?);
                }
                let span = t.span.to(self.close_angle()?);
                let Some(made) = self.expanded_member(Some(&t), &name, &args, span)? else {
                    return Err(Diagnostic::error(span, "generic types nested in generic types are not supported yet"));
                };
                t = made;
                continue;
            }
            t = TypeRef { span: t.span.to(span), kind: TypeRefKind::Member(Box::new(t), m) };
        }
        Ok(t)
    }

    /// Whether `.Name<` follows the type `t`, of which that is a generic
    /// member.
    fn at_generic_member(&self, t: &TypeRef) -> bool {
        let (Tok::Ident(n), Tok::Lt) = (self.peek_at(1), self.peek_at(2)) else { return false };
        crate::sema::generic_name(t).is_some_and(|(o, _)| self.type_macros.contains_key(&format!("{o}.{n}")))
    }

    /// Whether a `final class` starts here.
    fn at_final_class(&self) -> bool {
        matches!(self.peek(), Tok::Ident(n) if n == "final")
            && matches!(self.peek_at(1), Tok::Ident(n) if n == "class")
            && matches!(self.peek_at(2), Tok::Ident(n) if n != "subscript")
    }

    /// Whether the `{` here starts property observers.
    fn observed(&self) -> bool {
        matches!(self.peek_at(1), Tok::Ident(n) if n == "willSet" || n == "didSet")
            && matches!(self.peek_at(2), Tok::LBrace | Tok::LParen)
    }

    /// A `typealias` that is not a member of a type. There is no item for
    /// one whose uses are expanded, see `TypeMacro`.
    fn type_alias(&mut self) -> Result<Option<Item>> {
        let start = self.bump().span;
        let (name, name_span) = self.ident("type alias name")?;
        let mut generics = self.generic_params()?;
        self.expect(&Tok::Assign, "in type alias")?;
        let ty = self.type_ref()?;
        if !generics.is_empty() || self.type_macros.get(&name).is_some_and(|m| m.several) {
            for (i, g) in generics.iter().enumerate() {
                if generics[..i].iter().any(|o| o.name == g.name) {
                    return Err(Diagnostic::error(g.span, format!("invalid redeclaration of '{}'", g.name)));
                }
            }
            self.where_clause(&mut generics, false)?;
            return Ok(None);
        }
        Ok(Some(Item::TypeAlias { name, name_span, ty, span: start.to(self.prev_span()) }))
    }

    /// A type declared inside a function, which has a name of its own (see
    /// `local_types`) and moves to the top level.
    fn local_type(&mut self) -> Result<()> {
        let outside = (
            (self.loop_depth, self.switch_depth, self.no_trailing, self.in_defer, self.type_depth),
            (self.saw_discard, self.saw_replaced_self, self.used_params, self.in_expr),
            std::mem::take(&mut self.nest_prefix),
            self.alias_owner.take(),
            std::mem::take(&mut self.labels),
            std::mem::take(&mut self.after),
        );
        (self.loop_depth, self.switch_depth, self.no_trailing, self.in_defer, self.type_depth) = Default::default();
        self.in_expr = false;
        let item = match self.peek() {
            Tok::Struct => self.struct_decl().map(|s| Some(Item::Struct(s))),
            Tok::Func => self.func(false, false).map(|f| Some(Item::Func(f))),
            _ if self.at_enum() => self.enum_decl().map(|e| Some(Item::Enum(e))),
            Tok::Ident(n) if n == "typealias" => self.type_alias(),
            Tok::Ident(n) if n == "protocol" => self.protocol_decl().map(|p| Some(Item::Protocol(p))),
            _ => self.class_decl().map(|c| Some(Item::Struct(c))),
        };
        let (depths, seen);
        (depths, seen, self.nest_prefix, self.alias_owner, self.labels, self.after) = outside;
        (self.loop_depth, self.switch_depth, self.no_trailing, self.in_defer, self.type_depth) = depths;
        (self.saw_discard, self.saw_replaced_self, self.used_params, self.in_expr) = seen;
        self.nested_aliases.extend(item?);
        Ok(())
    }

    fn program(&mut self) -> Result<Program> {
        let mut items = Vec::new();
        let mut exposes = Vec::new();
        let mut cdecls = Vec::new();
        // The computed variables.
        let mut globals = TypeBody::default();
        loop {
            if *self.peek() == Tok::Eof {
                // The end of a file; the last one's token stays.
                if self.pos + 1 == self.toks.len() {
                    break;
                }
                self.bump();
                continue;
            }
            items.append(&mut self.nested_aliases);
            self.overridden_fields(&mut items);
            if self.eat(&Tok::Semi) {
                continue;
            }
            if self.import()? {
                continue;
            }
            self.nonisolated_modifier();
            if matches!(self.peek(), Tok::Ident(n) if n == "@main") {
                let at = self.bump().span;
                self.mains.push(at);
            }
            if matches!(self.peek(), Tok::Ident(n) if n == "@_expose") {
                let start = self.bump().span;
                self.expect(&Tok::LParen, "after '@_expose'")?;
                let (target, tspan) = self.ident("'wasm'")?;
                if target != "wasm" {
                    return Err(Diagnostic::error(
                        tspan,
                        format!("unsupported '@_expose' target '{target}' (expected 'wasm')"),
                    ));
                }
                let mut ename = None;
                if self.eat(&Tok::Comma) {
                    match self.peek().clone() {
                        Tok::Str(parts)
                            if parts.len() == 1 && matches!(&parts[0], StrPart::Lit(n) if !n.is_empty()) =>
                        {
                            self.bump();
                            let Some(StrPart::Lit(n)) = parts.into_iter().next() else { unreachable!() };
                            ename = Some(n);
                        }
                        _ => {
                            return Err(Diagnostic::error(self.span(), "expected a string literal naming the export"));
                        }
                    }
                }
                self.expect(&Tok::RParen, "to end '@_expose'")?;
                if *self.peek() != Tok::Func {
                    return Err(Diagnostic::error(start, "'@_expose(wasm)' must be followed by a top-level 'func'"));
                }
                let f = self.func(false, false)?;
                if !f.generics.is_empty() {
                    return Err(Diagnostic::error(f.name_span, "'@_expose(wasm)' cannot export a generic function"));
                }
                exposes.push(Expose {
                    name: ename.unwrap_or_else(|| f.name.clone()),
                    func: f.name.clone(),
                    params: f.params.iter().map(|p| p.name.clone()).collect(),
                    span: f.name_span,
                });
                items.push(Item::Func(f));
                self.end_of_stmt()?;
                continue;
            }
            if matches!(self.peek(), Tok::Ident(n) if n == "@_cdecl") {
                let start = self.bump().span;
                self.expect(&Tok::LParen, "after '@_cdecl'")?;
                let cname = match self.peek().clone() {
                    Tok::Str(parts) if parts.len() == 1 && matches!(&parts[0], StrPart::Lit(n) if !n.is_empty()) => {
                        self.bump();
                        let Some(StrPart::Lit(n)) = parts.into_iter().next() else { unreachable!() };
                        n
                    }
                    _ => return Err(Diagnostic::error(self.span(), "expected a string literal naming the C symbol")),
                };
                self.expect(&Tok::RParen, "to end '@_cdecl'")?;
                if *self.peek() != Tok::Func {
                    return Err(Diagnostic::error(start, "'@_cdecl' must be followed by a top-level 'func'"));
                }
                let f = self.func(false, false)?;
                cdecls.push(Expose { func: f.name.clone(), name: cname, params: Vec::new(), span: f.name_span });
                items.push(Item::Func(f));
                self.end_of_stmt()?;
                continue;
            }
            if matches!(self.peek(), Tok::Ident(n) if n == "@_silgen_name") {
                // A function of that symbol: another one's, without a body.
                self.bump();
                self.expect(&Tok::LParen, "after '@_silgen_name'")?;
                let Tok::Str(parts) = self.bump().tok else {
                    return Err(Diagnostic::error(self.prev_span(), "expected a string literal naming the symbol"));
                };
                self.expect(&Tok::RParen, "to end '@_silgen_name'")?;
                self.pending_extern = Some(SILGEN.into());
                let mut f = self.func(false, false)?;
                if f.extern_c.is_some()
                    && let [StrPart::Lit(n)] = &parts[..]
                {
                    f.extern_c = Some(n.clone());
                }
                items.push(Item::Func(f));
                self.end_of_stmt()?;
                continue;
            }
            if matches!(self.peek(), Tok::Ident(n) if n == "@_extern") {
                let start = self.bump().span;
                self.expect(&Tok::LParen, "after '@_extern'")?;
                let (conv, cspan) = self.ident("'c' or 'wasm'")?;
                if conv != "c" && conv != "wasm" {
                    return Err(Diagnostic::error(
                        cspan,
                        format!("unsupported '@_extern' convention '{conv}' (expected 'c' or 'wasm')"),
                    ));
                }
                let mut cname = None;
                if conv == "wasm" {
                    let module = self.extern_argument("module")?;
                    let name = self.extern_argument("name")?;
                    cname = Some(format!("{WASM_IMPORT}{module}#{name}"));
                } else if self.eat(&Tok::Comma) {
                    match self.peek().clone() {
                        Tok::Str(parts)
                            if parts.len() == 1 && matches!(&parts[0], StrPart::Lit(n) if !n.is_empty()) =>
                        {
                            self.bump();
                            let Some(StrPart::Lit(n)) = parts.into_iter().next() else { unreachable!() };
                            cname = Some(n);
                        }
                        _ => {
                            return Err(Diagnostic::error(
                                self.span(),
                                "expected a string literal naming the C symbol",
                            ));
                        }
                    }
                }
                self.expect(&Tok::RParen, "to end '@_extern'")?;
                if *self.peek() != Tok::Func {
                    return Err(Diagnostic::error(
                        start,
                        format!("'@_extern({conv})' must be followed by a top-level 'func'"),
                    ));
                }
                self.pending_extern = Some(conv);
                let mut f = self.func(false, false)?;
                f.extern_c = Some(cname.unwrap_or_else(|| f.name.clone()));
                items.push(Item::Func(f));
                self.end_of_stmt()?;
            } else if *self.peek() == Tok::Func {
                items.push(Item::Func(self.func(false, false)?));
                self.end_of_stmt()?;
            } else if *self.peek() == Tok::Mutating {
                return Err(Diagnostic::error(self.span(), "'mutating' is only valid on methods"));
            } else if matches!(self.peek(), Tok::Ident(n) if n == "typealias") {
                items.extend(self.type_alias()?);
                self.end_of_stmt()?;
            } else if matches!(self.peek(), Tok::Ident(n) if n == "protocol") {
                items.push(Item::Protocol(self.protocol_decl()?));
                self.end_of_stmt()?;
            } else if matches!(self.peek(), Tok::Ident(n) if n == "extension") {
                items.push(Item::Extension(self.extension_decl()?));
                self.end_of_stmt()?;
            } else if self.at_enum() {
                items.push(Item::Enum(self.enum_decl()?));
                self.end_of_stmt()?;
            } else if *self.peek() == Tok::Struct {
                items.push(Item::Struct(self.struct_decl()?));
                self.end_of_stmt()?;
            } else if matches!(self.peek(), Tok::Ident(n) if n == "class")
                || matches!(self.peek(), Tok::Ident(n) if n == "actor") && matches!(self.peek_at(1), Tok::Ident(_))
                || matches!(self.peek(), Tok::Ident(n) if n == "final")
                    && matches!(self.peek_at(1), Tok::Ident(n) if n == "class")
            {
                items.push(Item::Struct(self.class_decl()?));
                self.end_of_stmt()?;
            } else if self.at_wrapper() && !matches!(self.peek(), Tok::Ident(n) if n.starts_with("@__")) {
                let message = "property wrappers are not yet supported in top-level code";
                return Err(Diagnostic::error(self.span(), message));
            } else if let Some((name, span, ty)) = self.computed_global()? {
                self.computed(&mut globals, name, span, ty, true, Vec::new())?;
                if *self.peek() == Tok::Comma {
                    return Err(several_computed(span));
                }
                self.end_of_stmt()?;
            } else {
                self.at_top = true;
                items.push(Item::Stmt(self.stmt()?));
                items.extend(self.after.drain(..).map(Item::Stmt));
            }
        }
        items.append(&mut self.nested_aliases);
        globals.methods.append(&mut self.observed_globals.methods);
        if let Some(first) = globals.methods.first() {
            items.push(Item::Enum(EnumDecl::globals(first.name_span, globals.methods, Vec::new())));
        }
        let imports = std::mem::take(&mut self.imports);
        Ok(Program {
            wrapped: HashSet::new(),
            says_as_any: false,
            items,
            tests: Vec::new(),
            test_uses: Default::default(),
            imports,
            module_imports: std::mem::take(&mut self.module_imports),
            access: Default::default(),
            bodies: Vec::new(),
            file_modules: Default::default(),
            places: Default::default(),
            mains: std::mem::take(&mut self.mains),
            overloads: Default::default(),
            decl_modules: Default::default(),
            exposes,
            cdecls,
            unsafe_spans: std::mem::take(&mut self.unsafe_spans),
            unsafe_decls: Vec::new(),
            codable: false,
            collections: false,
            unavailable: Default::default(),
            more: false,
            async_sequences: false,
            task_locals: false,
            sendable_names: Vec::new(),
            more_collections: false,
            buffers: false,
            dates: false,
            decimals: false,
            urls: false,
            regex: false,
            regex_builder: false,
            mirrors: false,
            key_paths: false,
            extras: Vec::new(),
            conditions: Default::default(),
            dispatch: false,
            threads: false,
            library_len: 0,
            unchecked_sendable: std::mem::take(&mut self.unchecked_sendable),
            final_classes: std::mem::take(&mut self.final_classes),
            nonisolated: std::mem::take(&mut self.nonisolated),
            required_inits: std::mem::take(&mut self.required_inits),
            final_members: std::mem::take(&mut self.final_members),
            class_members: std::mem::take(&mut self.class_members),
            convenience_inits: std::mem::take(&mut self.convenience_inits),
            async_lets: std::mem::take(&mut self.async_lets),
            branch_vars: std::mem::take(&mut self.branch_vars),
            main_actor: Vec::new(),
            main_actor_elsewhere: false,
            local_types: Vec::new(),
            any: None,
        })
    }

    /// Whether the `...` here has nothing after it: `case 1...:`, `(1...)`.
    fn ends_range(&self) -> bool {
        self.toks[(self.pos + 1).min(self.toks.len() - 1)].newline_before
            || matches!(
                self.peek_at(1),
                Tok::RParen
                    | Tok::RBracket
                    | Tok::Comma
                    | Tok::Colon
                    | Tok::LBrace
                    | Tok::RBrace
                    | Tok::Semi
                    | Tok::Where
                    | Tok::Eof
            )
    }

    /// `1...`, `..<1` or `...1` as a value: the library's `name` of `bound`.
    fn one_sided(name: &str, bound: Expr, span: Span) -> Expr {
        let args = vec![Arg { label: None, value: bound }];
        let callee = Callee::Name(name.into(), span);
        Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span)
    }

    /// A range inside `a[...]`: `i..<j`, `i...j`, `i...`, `..<j` or `...j`.
    /// It becomes a call of the marker `__tsSliceIndex` with the bounds
    /// labeled `from:` and `upTo:` or `through:`, which the type checker
    /// turns into a slice (`...` alone has no bounds). Any other index is
    /// returned as it is.
    fn subscript_index(&mut self) -> Result<Expr> {
        let start = self.span();
        let mut args = Vec::new();
        if !matches!(self.peek(), Tok::HalfOpen | Tok::Closed) {
            let lo = self.expr()?;
            // `a[i..<j]` was parsed as a range value.
            if let ExprKind::Call { callee: Callee::Name(n, _), args: bounds, .. } = &lo.kind
                && (n == "__tsRange" || n == "__tsClosedRange")
                && bounds.len() == 2
            {
                let span = lo.span;
                let ExprKind::Call { callee: Callee::Name(n, _), args: mut bounds, .. } = lo.kind else {
                    unreachable!()
                };
                let hi = bounds.pop().unwrap().value;
                let lo = bounds.pop().unwrap().value;
                let upper = if n == "__tsClosedRange" { "through" } else { "upTo" };
                let args =
                    vec![Arg { label: Some("from".into()), value: lo }, Arg { label: Some(upper.into()), value: hi }];
                let callee = Callee::Name("__tsSliceIndex".into(), span);
                return Ok(Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span));
            }
            if !matches!(self.peek(), Tok::HalfOpen | Tok::Closed) {
                return Ok(lo);
            }
            args.push(Arg { label: Some("from".into()), value: lo });
        }
        let op = self.bump();
        let closed = op.tok == Tok::Closed;
        let mut end = op.span;
        if *self.peek() == Tok::RBracket {
            if !closed {
                return Err(Diagnostic::error(self.span(), "expected an upper bound for the range"));
            }
        } else {
            let hi = self.expr()?;
            end = hi.span;
            args.push(Arg { label: Some(if closed { "through" } else { "upTo" }.into()), value: hi });
        }
        let span = start.to(end);
        let callee = Callee::Name("__tsSliceIndex".into(), span);
        Ok(Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span))
    }

    /// `import Testing`, `@testable import M` (the module being tested) and
    /// imports of the package's dependencies are accepted.
    fn import(&mut self) -> Result<bool> {
        let testable = matches!(self.peek(), Tok::Ident(n) if n == "@testable")
            && matches!(self.peek_at(1), Tok::Ident(n) if n == "import");
        if !testable && !matches!(self.peek(), Tok::Ident(n) if n == "import") {
            return Ok(false);
        }
        if testable {
            self.bump();
        }
        self.bump();
        let (name, span) = self.ident("module name")?;
        let dependency = self.source.as_ref().is_some_and(|f| f.modules.contains(&name));
        if LIBRARY_MODULES.contains(&name.as_str()) {
            self.imports.push(name.clone());
        } else if !testable && !IMPLICIT_MODULES.contains(&name.as_str()) && !dependency {
            return Err(Diagnostic::error(span, format!("no such module '{name}'")));
        } else if dependency {
            self.module_imports.push((name, span));
        }
        self.end_of_stmt()?;
        Ok(true)
    }

    /// `, label: "text"` in `@_extern(wasm, module: "...", name: "...")`.
    fn extern_argument(&mut self, label: &str) -> Result<String> {
        self.expect(&Tok::Comma, &format!("before '{label}:' in '@_extern(wasm)'"))?;
        let (l, span) = self.ident(&format!("'{label}:'"))?;
        if l != label {
            return Err(Diagnostic::error(span, format!("expected '{label}:' in '@_extern(wasm)'")));
        }
        self.expect(&Tok::Colon, &format!("after '{label}'"))?;
        let text = match self.peek() {
            Tok::Str(parts) => match parts.as_slice() {
                [StrPart::Lit(n)] if !n.is_empty() => Some(n.clone()),
                _ => None,
            },
            _ => None,
        };
        let Some(text) = text else {
            return Err(Diagnostic::error(self.span(), format!("expected a string literal for '{label}'")));
        };
        self.bump();
        Ok(text)
    }

    /// `nonisolated` or `nonisolated(unsafe)` before a declaration;
    /// whether it is the unsafe form.
    fn nonisolated_modifier(&mut self) -> Option<bool> {
        // `static nonisolated(unsafe) var x`: the other way round.
        if matches!(self.peek(), Tok::Ident(n) if n == "static")
            && matches!(self.peek_at(1), Tok::Ident(n) if n == "nonisolated")
        {
            let n = if *self.peek_at(2) == Tok::LParen { 5 } else { 2 };
            if self.pos + n < self.toks.len() {
                let moved = &mut self.toks[self.pos..self.pos + n];
                moved.rotate_left(1);
                moved[0].newline_before = moved[n - 1].newline_before;
                moved[n - 1].newline_before = false;
            }
        }
        if !matches!(self.peek(), Tok::Ident(n) if n == "nonisolated") {
            return None;
        }
        let unsafe_ = *self.peek_at(1) == Tok::LParen
            && matches!(self.peek_at(2), Tok::Ident(n) if n == "unsafe")
            && *self.peek_at(3) == Tok::RParen;
        let next = if unsafe_ { 4 } else { 1 };
        let decl = matches!(self.peek_at(next), Tok::Func | Tok::Var | Tok::Let | Tok::Init)
            || matches!(self.peek_at(next), Tok::Ident(n) if matches!(n.as_str(), "static" | "subscript" | "final"));
        if !decl || self.toks[(self.pos + next).min(self.toks.len() - 1)].newline_before {
            return None;
        }
        for _ in 0..next {
            self.bump();
        }
        Some(unsafe_)
    }

    fn type_ref(&mut self) -> Result<TypeRef> {
        self.type_depth += 1;
        let t = self.type_ref_inner();
        self.type_depth -= 1;
        t
    }

    fn type_ref_inner(&mut self) -> Result<TypeRef> {
        // `sending T` (region-based isolation is not checked).
        if matches!(self.peek(), Tok::Ident(n) if n == "sending")
            && matches!(self.peek_at(1), Tok::Ident(_) | Tok::LParen | Tok::LBracket)
            && !self.toks[self.pos + 1].newline_before
        {
            self.bump();
        }
        // Attributes; a parameter's `@escaping` is read by `params`.
        // `@convention(c)` marks a C function pointer, which is what a
        // function type is in an `@_extern(c)` function's parameters.
        let attributes = self.span();
        let (mut autoclosure, mut concurrent) = (false, false);
        while let Tok::Ident(a) = self.peek().clone()
            && a.starts_with('@')
        {
            crate::token_rules::type_attribute(&a, self.span())?;
            autoclosure |= a == "@autoclosure";
            concurrent |= a == "@concurrent";
            self.bump();
            if a == "@convention" && *self.peek() == Tok::LParen && *self.peek_at(2) == Tok::RParen {
                self.bump();
                let (convention, _) = self.ident("the name of a convention")?;
                if !matches!(convention.as_str(), "c" | "block" | "thin" | "swift") {
                    return Err(Diagnostic::error(attributes, format!("convention '{convention}' not supported")));
                }
                self.bump();
            }
        }
        if autoclosure || concurrent {
            let t = self.type_ref()?;
            let message = match &t.kind {
                TypeRefKind::Func(params, ..) if autoclosure && !params.is_empty() => {
                    "argument type of '@autoclosure' parameter must be '()'"
                }
                TypeRefKind::Func(_, _, _, false, _) if concurrent => {
                    "cannot use '@concurrent' on non-async function type"
                }
                TypeRefKind::Func(..) => return Ok(t),
                _ if autoclosure => "'@autoclosure' only applies to function types",
                _ => return Ok(t),
            };
            return Err(Diagnostic::error(attributes, message));
        }
        let start = self.span();
        let mut t = if self.eat(&Tok::LParen) {
            let mut elems = Vec::new();
            let (mut unnamed, mut labeled): (Option<Span>, Option<Span>) = (None, None);
            let mut inout: Option<Span> = None;
            while *self.peek() != Tok::RParen {
                // `(_ name: T) -> R`
                if *self.peek() == Tok::Underscore {
                    let named = matches!(self.peek_at(1), Tok::Ident(_)) && *self.peek_at(2) == Tok::Colon;
                    if named || *self.peek_at(1) == Tok::Colon {
                        unnamed.get_or_insert(self.span());
                        self.bump();
                        if !named {
                            self.bump();
                        }
                    }
                }
                let start = self.span();
                let after_name = matches!(&self.toks[self.pos.saturating_sub(1)].tok, Tok::Underscore);
                let label = match (self.peek().clone(), self.peek_at(1)) {
                    (Tok::Ident(l), Tok::Colon) => {
                        self.bump();
                        self.bump();
                        Some(l)
                    }
                    _ => None,
                };
                if matches!(self.peek(), Tok::Ident(w) if w == "consuming") && matches!(self.peek_at(1), Tok::Ident(_))
                {
                    let message = "'consuming' parameters in function types are not supported yet";
                    return Err(Diagnostic::error(self.span(), message));
                }
                // `(borrowing T) -> R`: closure parameters are borrowed anyway.
                if matches!(self.peek(), Tok::Ident(w) if ["borrowing", "__shared", "__owned"].contains(&w.as_str()))
                    && matches!(self.peek_at(1), Tok::Ident(_))
                {
                    self.bump();
                }
                if label.is_some() && !after_name {
                    labeled.get_or_insert(start);
                }
                if matches!(self.peek(), Tok::Ident(w) if w == "inout") {
                    inout.get_or_insert(self.span());
                }
                elems.push((label, self.parameter_type()?));
                if !self.eat(&Tok::Comma) {
                    break;
                }
            }
            let end = self.expect(&Tok::RParen, "to end tuple type")?;
            // `(A, B) async throws -> R`
            let is_async = matches!(self.peek(), Tok::Ident(n) if n == "async")
                && (*self.peek_at(1) == Tok::Arrow || matches!(self.peek_at(1), Tok::Ident(n) if n == "throws"));
            if is_async {
                self.bump();
            }
            let word = matches!(self.peek(), Tok::Ident(n) if n == "throws");
            let typed = word && *self.peek_at(1) == Tok::LParen && !self.toks[self.pos + 1].space_before;
            let throws = typed || word && *self.peek_at(1) == Tok::Arrow;
            let error = if throws { self.throws_clause()?.flatten() } else { None };
            if self.eat(&Tok::Arrow) {
                // `(A, B) -> R`
                if let Some(at) = labeled {
                    let label = elems.iter().find_map(|(l, _)| l.clone()).unwrap_or_default();
                    let message = format!("function types cannot have argument labels; use '_' before '{label}'");
                    return Err(Diagnostic::error(at, message));
                }
                let ret = self.type_ref()?;
                let span = start.to(ret.span);
                let params = elems.into_iter().map(|(_, t)| t).collect();
                return Ok(TypeRef {
                    kind: TypeRefKind::Func(params, Box::new(ret), throws, is_async, error.map(Box::new)),
                    span,
                });
            }
            if let Some(at) = unnamed {
                return Err(Diagnostic::error(at, "tuple element cannot have two labels"));
            }
            if let Some(at) = inout {
                return Err(Diagnostic::error(at, "'inout' may only be used on parameters"));
            }
            match elems.len() {
                0 => TypeRef { kind: TypeRefKind::Name("Void".into()), span: start.to(end) },
                1 if elems[0].0.is_none() => elems.pop().unwrap().1,
                1 => {
                    return Err(Diagnostic::error(
                        start.to(end),
                        "cannot create a single-element tuple with an element label",
                    ));
                }
                _ => {
                    distinct_labels(&elems, start.to(end))?;
                    TypeRef { kind: TypeRefKind::Tuple(elems), span: start.to(end) }
                }
            }
        } else if self.eat(&Tok::LBracket) {
            let elem = self.type_ref()?;
            if self.eat(&Tok::Colon) {
                let value = self.type_ref()?;
                let end = self.expect(&Tok::RBracket, "to end dictionary type")?;
                let kind = TypeRefKind::Dict(Box::new(elem), Box::new(value));
                self.member_types(TypeRef { kind, span: start.to(end) })?
            } else {
                let end = self.expect(&Tok::RBracket, "to end array type")?;
                self.member_types(TypeRef { kind: TypeRefKind::Array(Box::new(elem)), span: start.to(end) })?
            }
        } else if matches!(self.peek(), Tok::Ident(n) if n == "any")
            && *self.peek_at(1) == Tok::LParen
            && !self.toks[self.pos + 1].newline_before
        {
            // `any (P & Q).Type`
            self.bump();
            return self.type_ref();
        } else if matches!(self.peek(), Tok::Ident(n) if n == "any")
            && matches!(self.peek_at(1), Tok::Ident(_))
            && !self.toks[self.pos + 1].newline_before
        {
            self.bump();
            let (protos, same) = self.protocol_list()?;
            TypeRef { kind: TypeRefKind::Existential(protos, same), span: start.to(self.prev_span()) }
        } else if matches!(self.peek(), Tok::Ident(n) if n == "some")
            && matches!(self.peek_at(1), Tok::Ident(_))
            && !self.toks[self.pos + 1].newline_before
        {
            self.bump();
            let mut same = Vec::new();
            let protos = self.constraints("", &mut same)?;
            if *self.peek() == Tok::Question {
                // (`(some P)?` is one.)
                let message = "an 'opaque' type must specify only 'Any', 'AnyObject', protocols, and/or a base class";
                return Err(Diagnostic::error(start, message));
            }
            TypeRef { kind: TypeRefKind::Opaque(protos, same), span: start.to(self.prev_span()) }
        } else {
            let (name, span) = if *self.peek() == Tok::Underscore {
                // (Its value says which: see `sema::unbound`.)
                (PLACEHOLDER.to_string(), self.bump().span)
            } else {
                self.ident("type name")?
            };
            if name == "Dictionary" && *self.peek() == Tok::Lt && !self.tok().space_before {
                self.bump();
                let k = Box::new(self.type_ref()?);
                self.expect(&Tok::Comma, "between dictionary key and value types")?;
                let v = Box::new(self.type_ref()?);
                let end = self.close_angle()?;
                self.member_types(TypeRef { kind: TypeRefKind::Dict(k, v), span: span.to(end) })?
            } else if matches!(name.as_str(), "Array" | "Optional")
                && *self.peek() == Tok::Lt
                && !self.tok().space_before
            {
                self.bump();
                let arg = Box::new(self.type_ref()?);
                let end = self.close_angle()?;
                let kind = if name == "Array" { TypeRefKind::Array(arg) } else { TypeRefKind::Optional(arg, false) };
                self.member_types(TypeRef { kind, span: span.to(end) })?
            } else if *self.peek() == Tok::Lt && !self.tok().space_before {
                self.bump();
                let mut args = vec![self.type_ref()?];
                while self.eat(&Tok::Comma) {
                    args.push(self.type_ref()?);
                }
                let end = self.close_angle()?;
                if let Some(t) = self.expanded_member(None, &name, &args, span.to(end))? {
                    return self.postfix_type(t);
                }
                self.member_types(TypeRef { kind: TypeRefKind::Generic(name, args), span: span.to(end) })?
            } else {
                // `C.Item`: an associated type (or a type's nested alias).
                let mut name = name;
                let mut span = span;
                while *self.peek() == Tok::Dot
                    && !self.tok().space_before
                    && matches!(self.peek_at(1), Tok::Ident(n) if n.starts_with(|c: char| c.is_uppercase()) && (n != "Type" || self.quoted(1)))
                {
                    self.bump();
                    let (m, mspan) = self.ident("member type name")?;
                    name = format!("{name}.{m}");
                    span = span.to(mspan);
                }
                // `Outer.Box<Int>`
                if name.contains('.') && *self.peek() == Tok::Lt && !self.tok().space_before {
                    self.bump();
                    let mut args = vec![self.type_ref()?];
                    while self.eat(&Tok::Comma) {
                        args.push(self.type_ref()?);
                    }
                    let end = self.close_angle()?;
                    if let Some(t) = self.expanded_member(None, &name, &args, span.to(end))? {
                        return self.postfix_type(t);
                    }
                    let t = TypeRef { kind: TypeRefKind::Generic(name, args), span: span.to(end) };
                    let t = self.member_types(t)?;
                    return self.postfix_type(t);
                }
                if self.type_macros.get(&name).is_some_and(|m| !m.params.is_empty()) {
                    let message = format!("reference to generic type '{name}' requires arguments in <...>");
                    return Err(Diagnostic::error(span, message));
                }
                let mut same = Vec::new();
                if let Some(protos) = self.several(&name, span, &mut same, "")? {
                    return self.postfix_type(TypeRef { kind: TypeRefKind::Existential(protos, same), span });
                }
                // `P & Q` is `any P & Q`.
                if matches!(self.peek(), Tok::Amp | Tok::Op(BinOp::BitAnd)) && matches!(self.peek_at(1), Tok::Ident(_))
                {
                    self.pos -= 1;
                    let (protos, same) = self.protocol_list()?;
                    let kind = TypeRefKind::Existential(protos, same);
                    return Ok(TypeRef { kind, span: start.to(self.prev_span()) });
                }
                // `String.Index` is the library's `__StringIndex`.
                if name == "String.Index" || name == "Substring.Index" {
                    name = "__StringIndex".into();
                }
                TypeRef { kind: TypeRefKind::Name(name), span }
            }
        };
        t = self.postfix_type(t)?;
        Ok(t)
    }

    /// `name<args>`, if that is a generic type alias, perhaps of a type around
    /// this place or of `base`, a type with arguments.
    fn expanded_member(
        &mut self,
        base: Option<&TypeRef>,
        name: &str,
        args: &[TypeRef],
        span: Span,
    ) -> Result<Option<TypeRef>> {
        let macros = self.type_macros.clone();
        let find = |n: &str| macros.get(n).filter(|m| !m.params.is_empty());
        let mut found = find(name).map(|m| (name.to_string(), m));
        let mut around = self.alias_owner.as_ref().map(|o| o.0.as_str());
        let own = name.strip_prefix("Self.").unwrap_or(name);
        while let Some(o) = around.filter(|_| found.is_none()) {
            let full = format!("{o}.{own}");
            found = find(&full).map(|m| (full, m));
            around = o.rsplit_once('.').map(|(o, _)| o);
        }
        let Some((full, m)) = found else { return Ok(None) };
        if m.nested {
            let (_, params, _) = m.owner.as_ref().unwrap();
            // (Written in full already.)
            if name == full && base.is_none() && args.len() == params.len() + m.params.len() {
                return Ok(None);
            }
            if args.len() != m.params.len() {
                self.expanded(own, m, args.to_vec(), span)?;
            }
            let given = base.and_then(crate::sema::generic_name).map(|(_, args)| args.to_vec());
            let outer = |n: &String| TypeRef { kind: TypeRefKind::Name(n.clone()), span };
            let mut all = given.unwrap_or_else(|| params.iter().map(outer).collect());
            all.extend_from_slice(args);
            return Ok(Some(TypeRef { kind: TypeRefKind::Generic(full, all), span }));
        }
        let mut t = self.expanded(&full, m, args.to_vec(), span)?;
        if let Some((owner, params, members)) = &m.owner
            && own.contains('.')
        {
            // What the names in that type mean here.
            let mut map: Vec<(String, TypeRef)> = Vec::new();
            for n in members {
                let kind = match base {
                    Some(b) => TypeRefKind::Member(Box::new(b.clone()), n.clone()),
                    None => TypeRefKind::Name(format!("{owner}.{n}")),
                };
                map.push((n.clone(), TypeRef { kind, span }));
            }
            if let Some((_, given)) = base.and_then(crate::sema::generic_name) {
                map.extend(params.iter().cloned().zip(given.iter().cloned()));
            }
            // (Not in the arguments.)
            let hidden: Vec<TypeRef> =
                (0..args.len()).map(|i| TypeRef { kind: TypeRefKind::Name(format!("$argument{i}")), span }).collect();
            t = self.expanded(&full, m, hidden.clone(), span)?;
            t = crate::sema::replaced(&t, &map);
            let back = |(i, a): (usize, &TypeRef)| (format!("$argument{i}"), a.clone());
            t = crate::sema::replaced(&t, &args.iter().enumerate().map(back).collect::<Vec<_>>());
            t.span = span;
        }
        Ok(Some(t))
    }

    /// What the type alias `name` stands for, with these arguments.
    fn expanded(&mut self, name: &str, m: &TypeMacro, args: Vec<TypeRef>, span: Span) -> Result<TypeRef> {
        if m.params.len() != args.len() {
            let how = if args.len() > m.params.len() { "many" } else { "few" };
            let (got, want) = (args.len(), m.params.len());
            let message = format!(
                "generic type '{name}' specialized with too {how} type parameters (got {got}, but expected {want})"
            );
            return Err(Diagnostic::error(span, message));
        }
        let t = self.inside(name, m, span, Self::type_ref)?;
        let map: Vec<(String, TypeRef)> = m.params.iter().cloned().zip(args).collect();
        Ok(TypeRef { kind: crate::sema::replaced(&t, &map).kind, span })
    }

    /// The type that the name `name` stands for, or the last alias on the way
    /// there and `true` if that is not a type with just a name.
    fn plain_type(&self, mut name: String) -> (String, bool) {
        for _ in 0..30 {
            let Some(m) = self.type_macros.get(&name).filter(|m| m.params.is_empty()) else { break };
            let [Token { tok: Tok::Ident(n), .. }, _] = &m.body[..] else { return (name, true) };
            name = n.clone();
        }
        (name, false)
    }

    /// Reads the text of the type alias `name` with `read`.
    fn inside<T>(
        &mut self,
        name: &str,
        m: &TypeMacro,
        span: Span,
        read: impl FnOnce(&mut Self) -> Result<T>,
    ) -> Result<T> {
        if self.expanding > 30 {
            return Err(Diagnostic::error(span, format!("type alias '{name}' references itself")));
        }
        let toks = std::mem::replace(&mut self.toks, m.body.clone());
        let pos = std::mem::replace(&mut self.pos, 0);
        self.expanding += 1;
        let r = read(self);
        self.expanding -= 1;
        (self.toks, self.pos) = (toks, pos);
        r
    }

    /// Whether the name `n` tokens ahead is written in backticks.
    fn quoted(&self, n: usize) -> bool {
        let t = &self.toks[(self.pos + n).min(self.toks.len() - 1)];
        matches!(&t.tok, Tok::Ident(name) if t.span.end - t.span.start > name.len())
    }

    /// `t` with the `?` and `.Type` that follow it.
    fn postfix_type(&mut self, mut t: TypeRef) -> Result<TypeRef> {
        loop {
            // `T.Type`: see `sema/metatypes.rs`.
            if !self.in_expr
                && *self.peek() == Tok::Dot
                && !self.tok().space_before
                && matches!(self.peek_at(1), Tok::Ident(n) if n == "Type")
                && !self.quoted(1)
            {
                self.bump();
                let span = t.span.to(self.bump().span);
                let kind = match &t.kind {
                    TypeRefKind::Name(n) if n == "Any" => {
                        TypeRefKind::Existential(vec![("__AnyMetatype".into(), span)], Vec::new())
                    }
                    _ => TypeRefKind::Generic("__Metatype".into(), vec![t]),
                };
                t = TypeRef { kind, span };
                continue;
            }
            let levels = match self.peek() {
                Tok::Question if !self.tok().space_before => 1,
                // `Int??` lexes as the `??` operator.
                Tok::QuestionQuestion if !self.tok().space_before => 2,
                _ => break,
            };
            let end = self.bump().span;
            let span = t.span.to(end);
            for _ in 0..levels {
                t = TypeRef { kind: TypeRefKind::Optional(Box::new(t), false), span };
            }
        }
        if *self.peek() == Tok::Bang && !self.tok().space_before {
            if self.type_depth > 1 {
                return Err(Diagnostic::error(self.span(), "using '!' is not allowed here; perhaps '?' was intended?"));
            }
            let span = t.span.to(self.bump().span);
            t = TypeRef { kind: TypeRefKind::Optional(Box::new(t), true), span };
        }
        Ok(t)
    }

    /// Reads a statement's last `()`, which is no value here.
    fn eat_unit(&mut self) -> bool {
        let end = self.peek_at(2);
        let next = &self.toks[(self.pos + 2).min(self.toks.len() - 1)];
        let unit = *self.peek() == Tok::LParen
            && *self.peek_at(1) == Tok::RParen
            && (next.newline_before && !matches!(end, Tok::Dot | Tok::Op(_))
                || matches!(end, Tok::RBrace | Tok::Semi | Tok::Eof));
        if unit {
            self.bump();
            self.bump();
        }
        unit
    }

    /// Parses a type again from the token before `save` (an identifier).
    fn reparse_type(&mut self, save: usize) -> Result<TypeRef> {
        self.pos = save - 1;
        self.type_ref()
    }

    /// Expects the `>` closing a generic argument list, splitting a `>>` token.
    fn close_angle(&mut self) -> Result<Span> {
        if *self.peek() == Tok::Op(BinOp::Shr) {
            // Two tokens from now on, so that parsing again from an earlier
            // position sees both.
            let mut first = self.toks[self.pos].clone();
            first.tok = Tok::Gt;
            first.span.end = first.span.start + 1;
            let t = &mut self.toks[self.pos];
            t.tok = Tok::Gt;
            t.span.start += 1;
            t.space_before = false;
            t.newline_before = false;
            let span = first.span;
            self.toks.insert(self.pos, first);
            self.pos += 1;
            return Ok(span);
        }
        self.expect(&Tok::Gt, "to end generic argument list")
    }

    /// A condition list: `let x = y, x > 0`.
    fn conds(&mut self) -> Result<Vec<Cond>> {
        self.trailing(false, Self::conds_inner)
    }

    fn conds_inner(&mut self) -> Result<Vec<Cond>> {
        let mut out = Vec::new();
        loop {
            match self.peek() {
                Tok::Let | Tok::Var => {
                    let mutable = self.bump().tok == Tok::Var;
                    // `if let (a, b) = x` is `if case let (a, b)? = x`.
                    // (`if let _ = x` only asks whether there is a value.)
                    let wildcard = *self.peek() == Tok::Underscore && *self.peek_at(1) == Tok::Assign;
                    if *self.peek() == Tok::LParen || wildcard {
                        let sub = self.pattern(Some(mutable))?;
                        let span = sub.span;
                        self.expect(&Tok::Assign, "after tuple pattern")?;
                        let value = self.expr()?;
                        let kind = PatternKind::OptionalSome(Box::new(sub));
                        out.push(Cond::Case { pattern: Box::new(Pattern { kind, span }), value });
                        if !self.eat(&Tok::Comma) {
                            return Ok(out);
                        }
                        continue;
                    }
                    // `guard let self = self`, in a closure that captures
                    // `self` weakly.
                    let (name, name_span) = if *self.peek() == Tok::SelfKw {
                        ("self".to_string(), self.bump().span)
                    } else {
                        self.ident("variable name")?
                    };
                    let ty = if self.eat(&Tok::Colon) { Some(self.type_ref()?) } else { None };
                    let value = if self.eat(&Tok::Assign) {
                        self.expr()?
                    } else if name == "self" {
                        Expr::new(ExprKind::SelfRef, name_span)
                    } else {
                        Expr::new(ExprKind::Name(name.clone()), name_span)
                    };
                    // `if let x: T = v` is `if let x = v as T?`.
                    let value = match ty {
                        Some(t) => {
                            let (at, span) = (t.span, value.span);
                            let ty = TypeRef { kind: TypeRefKind::Optional(Box::new(t), false), span: at };
                            let value = Box::new(value);
                            Expr::new(ExprKind::Cast { value, kind: CastKind::As, ty, target: Type::Unknown }, span)
                        }
                        None => value,
                    };
                    out.push(Cond::Let { mutable, name, name_span, value, ty: Type::Unknown });
                }
                Tok::Case => {
                    self.bump();
                    let pattern = self.pattern(None)?;
                    self.expect(&Tok::Assign, "after 'case' pattern")?;
                    let value = self.expr()?;
                    out.push(asked(pattern, value));
                }
                // `#available(macOS 13, *)`: there are no versions to check here.
                Tok::Ident(n) if n == "#available" || n == "#unavailable" => {
                    let available = n == "#available";
                    let start = self.bump().span;
                    self.expect(&Tok::LParen, "in availability query")?;
                    if available {
                        if let Some(end) = platform_versions(&self.toks, self.pos) {
                            self.pos = end;
                        }
                        self.expect(&Tok::Star, "after the platforms of an availability query")?;
                    } else {
                        loop {
                            let (name, span) = self.ident("platform name")?;
                            let Some(end) = version_end(&self.toks, self.pos) else {
                                return Err(Diagnostic::error(self.span(), "expected version number"));
                            };
                            if !PLATFORMS.contains(&name.as_str()) {
                                return Err(Diagnostic::error(span, format!("unrecognized platform name '{name}'")));
                            }
                            self.pos = end;
                            if !self.eat(&Tok::Comma) {
                                break;
                            }
                        }
                    }
                    let end = self.expect(&Tok::RParen, "to end availability query")?;
                    out.push(Cond::Expr(Expr::new(ExprKind::Bool(available), start.to(end))));
                }
                _ => out.push(Cond::Expr(self.expr()?)),
            }
            if !self.eat(&Tok::Comma) {
                return Ok(out);
            }
        }
    }

    /// Whether the tuple pattern of a `for` loop here has more in it than
    /// names, or a type after it.
    fn nested_loop_pattern(&self) -> bool {
        let mut i = 1;
        loop {
            match self.peek_at(i) {
                Tok::Ident(_) | Tok::Underscore | Tok::Comma => i += 1,
                Tok::RParen => return *self.peek_at(i + 1) == Tok::Colon,
                _ => return true,
            }
        }
    }

    /// At `enum` or `indirect enum`.
    fn at_enum(&self) -> bool {
        *self.peek() == Tok::Enum
            || matches!(self.peek(), Tok::Ident(n) if n == "indirect") && *self.peek_at(1) == Tok::Enum
    }

    fn enum_decl(&mut self) -> Result<EnumDecl> {
        let indirect = matches!(self.peek(), Tok::Ident(n) if n == "indirect");
        if indirect {
            self.bump();
        }
        self.expect(&Tok::Enum, "")?;
        let (name, name_span) = self.ident("enum name")?;
        let name = format!("{}{name}", self.nest_prefix);
        let mut generics = self.generic_params()?;
        // `enum E: Int, P`: the type checker tells a raw type from a protocol.
        let mut raw_type = None;
        let mut conforms = Vec::new();
        let mut noncopyable = false;
        if self.eat(&Tok::Colon) {
            loop {
                if *self.peek() == Tok::Tilde {
                    let t = self.bump();
                    let (p, span) = self.ident("protocol name")?;
                    if p != "Copyable" {
                        return Err(Diagnostic::error(
                            t.span.to(span),
                            format!("'~{p}' is not supported; only '~Copyable' is"),
                        ));
                    }
                    noncopyable = true;
                } else if raw_type.is_none()
                    && conforms.is_empty()
                    && !matches!(self.peek(), Tok::Ident(n) if self.type_macros.get(n).is_some_and(|m| m.several))
                    && !matches!(self.peek_at(1), Tok::Amp | Tok::Op(BinOp::BitAnd))
                {
                    let mut t = self.type_ref()?;
                    if let TypeRefKind::Name(n) = &mut t.kind {
                        *n = self.unaliased(std::mem::take(n));
                    }
                    raw_type = Some(t);
                } else {
                    self.conformance(&mut conforms)?;
                }
                if !self.eat(&Tok::Comma) {
                    break;
                }
            }
        }
        self.type_where(&mut generics)?;
        self.note_unchecked(&name);
        self.alias_owner = Some((name.clone(), !generics.is_empty()));
        let saw_discard = std::mem::take(&mut self.saw_discard);
        let mut body = self.type_body(Kind::Enum)?;
        if let Some(m) = body.methods.iter().find(|m| m.kind == FuncKind::Deinit) {
            // Swift 6.2 does not allow them either.
            return Err(Diagnostic::error(
                m.name_span,
                if noncopyable {
                    "deinitializers are not yet supported on noncopyable enums".to_string()
                } else {
                    format!("deinitializer cannot be declared in enum '{name}' that conforms to 'Copyable'")
                },
            ));
        }
        if std::mem::replace(&mut self.saw_discard, saw_discard) {
            return Err(Diagnostic::error(name_span, "'discard' requires a deinitializer"));
        }
        if indirect {
            if let Some(c) = body.cases.iter().find(|c| c.indirect) {
                return Err(Diagnostic::error(c.span, "enum case in 'indirect' enum cannot also be 'indirect'"));
            }
            for c in &mut body.cases {
                c.indirect = true;
            }
        }
        if noncopyable && body.cases.iter().any(|c| c.indirect) {
            return Err(Diagnostic::error(
                name_span,
                format!("noncopyable enum '{name}' cannot be marked indirect or have indirect cases yet"),
            ));
        }
        Ok(EnumDecl {
            name,
            name_span,
            generics,
            conforms,
            raw_type,
            noncopyable,
            cases: body.cases,
            methods: body.methods,
            statics: body.statics,
        })
    }

    /// Parses `{ members }` of a struct or enum.
    fn type_body(&mut self, kind: Kind) -> Result<TypeBody> {
        let is_enum = kind == Kind::Enum;
        let what = match kind {
            Kind::Enum => "enum",
            Kind::Struct => "struct",
            Kind::Class => "class",
            Kind::Extension => "extension",
        };
        self.expect(&Tok::LBrace, &format!("to start {what} body"))?;
        let mut body = TypeBody::default();
        let mut overriding: Option<usize> = None;
        let mut finals: Option<usize> = None;
        let mut of_class: Option<usize> = None;
        let mut indirect_case = false;
        let mut nonisolated: Option<(usize, usize, bool)> = None;
        let mut wrapped = Vec::new();
        loop {
            if self.at_wrapper() {
                wrapped.push(self.wrapped(true, matches!(kind, Kind::Struct | Kind::Enum))?);
            }
            // Note what the previous member (if `nonisolated`) declared.
            if let Some((methods, fields, unsafe_)) = nonisolated.take() {
                if let Some(f) = body.fields[fields..].iter().find(|f| f.mutable && !unsafe_) {
                    return Err(Diagnostic::error(
                        f.span,
                        "'nonisolated' cannot be applied to mutable stored properties",
                    ));
                }
                self.nonisolated.extend(body.methods[methods..].iter().map(|m| m.name_span.start));
            }
            // Mark what the previous member (if it had `override`) declared.
            if let Some(start) = overriding.take() {
                for m in body.methods[start..].iter_mut().filter(|m| m.name != FAILABLE) {
                    m.is_override = true;
                }
            }
            if let Some(start) = finals.take() {
                self.final_members.extend(body.methods[start..].iter().map(|m| m.name_span.start));
            }
            if let Some(start) = of_class.take() {
                self.class_members.extend(body.methods[start..].iter().map(|m| m.name_span.start));
            }
            let from = self.pos;
            // The type checker checks what is `final` and what overrides.
            let mut is_override = false;
            let mut is_final = false;
            let mut is_required = false;
            let mut is_convenience = false;
            while let Tok::Ident(n) = self.peek()
                && !self.at_final_class()
                && ((n == "final" || n == "override" || n == "required") && kind == Kind::Class
                    || n == "convenience" && self.convenience_ahead())
            {
                if n == "convenience" {
                    if matches!(kind, Kind::Struct | Kind::Enum) {
                        let text = format!("initializers in {what}s are not marked with 'convenience'");
                        return Err(Diagnostic::error(self.span(), text));
                    }
                    is_convenience = true;
                }
                is_override |= n == "override";
                is_final |= n == "final";
                is_required |= n == "required";
                self.bump();
            }
            if is_required {
                if *self.peek() != Tok::Init {
                    return Err(Diagnostic::error(self.span(), "'required' may only be used on 'init' declarations"));
                }
                self.required_inits.push(self.span().start);
            }
            if is_convenience {
                self.convenience_inits.push(self.span().start);
            }
            if is_override {
                overriding = Some(body.methods.len());
            }
            if is_final {
                finals = Some(body.methods.len());
            }
            // `nonisolated` (or `nonisolated(unsafe)`): an actor member
            // used without `await`.
            if let Some(unsafe_) = self.nonisolated_modifier() {
                nonisolated = Some((body.methods.len(), body.fields.len(), unsafe_));
            }
            if matches!(self.peek(), Tok::Ident(n) if n == "typealias") {
                let start = self.bump().span;
                let (name, name_span) = self.ident("type alias name")?;
                let mut generics = self.generic_params()?;
                self.expect(&Tok::Assign, "in type alias")?;
                let ty = self.type_ref()?;
                self.where_clause(&mut generics, false)?;
                if !generics.is_empty() {
                    continue;
                }
                let span = start.to(self.prev_span());
                if let Some((owner, _)) = &self.alias_owner {
                    let name = format!("{owner}.{name}");
                    self.nested_aliases.push(Item::TypeAlias { name, name_span, ty, span });
                }
                continue;
            }
            let nested_class = self.at_final_class()
                || matches!(self.peek(), Tok::Ident(n) if n == "class" || n == "actor")
                    && matches!(self.peek_at(1), Tok::Ident(n) if n != "subscript" || !matches!(self.peek_at(2), Tok::LParen | Tok::Lt));
            if matches!(self.peek(), Tok::Struct | Tok::Enum) || self.at_enum() || nested_class {
                let owner = self.alias_owner.clone();
                let start = self.span();
                let Some((outer, _)) = owner.clone() else {
                    return Err(Diagnostic::error(start, "types cannot be nested here"));
                };
                let prefix = std::mem::replace(&mut self.nest_prefix, format!("{outer}."));
                let discard = (self.saw_discard, self.saw_replaced_self);
                let item = match self.peek() {
                    Tok::Struct => self.struct_decl().map(Item::Struct),
                    _ if self.at_enum() => self.enum_decl().map(Item::Enum),
                    _ => self.class_decl().map(Item::Struct),
                };
                self.nest_prefix = prefix;
                self.alias_owner = owner;
                (self.saw_discard, self.saw_replaced_self) = discard;
                self.nested_aliases.push(item?);
                self.end_of_stmt()?;
                continue;
            }
            // (An override of a `class func` is an error of the type checker.)
            let is_class_member = matches!(self.peek(), Tok::Ident(n) if n == "class")
                && (matches!(self.peek_at(1), Tok::Func | Tok::Var | Tok::Let)
                    || matches!(self.peek_at(1), Tok::Ident(n) if n == "subscript"));
            if is_class_member && kind != Kind::Class {
                let (all, one) = match self.peek_at(1) {
                    Tok::Func => ("methods", "method"),
                    Tok::Ident(_) => ("subscripts", "subscript"),
                    _ => ("properties", "property"),
                };
                let message =
                    format!("class {all} are only allowed within classes; use 'static' to declare a static {one}");
                return Err(Diagnostic::error(self.span(), message));
            }
            let is_static = is_class_member || matches!(self.peek(), Tok::Ident(n) if n == "static");
            if is_static {
                self.bump();
            }
            if is_class_member {
                of_class = Some(body.methods.len());
            }
            if !is_static && matches!(self.peek(), Tok::Ident(n) if n == "lazy") && *self.peek_at(1) == Tok::Var {
                self.lazy_property(kind == Kind::Class, &mut body)?;
                self.end_of_stmt()?;
                continue;
            }
            // `weak var` / `unowned let` (class properties only).
            let mut ownership = Ownership::Strong;
            if !is_static
                && let Tok::Ident(n) = self.peek()
                && (n == "weak" || n == "unowned")
                && matches!(self.peek_at(1), Tok::Var | Tok::Let)
            {
                let word = n.clone();
                ownership = if word == "weak" { Ownership::Weak } else { Ownership::Unowned };
                let t = self.bump();
                if kind != Kind::Class {
                    return Err(Diagnostic::error(
                        t.span,
                        format!("'{word}' properties are only supported in classes for now"),
                    ));
                }
                if ownership == Ownership::Weak && *self.peek() == Tok::Let {
                    return Err(Diagnostic::error(
                        self.span(),
                        "'weak' must be a mutable variable, because it may change at runtime",
                    ));
                }
            }
            match self.peek().clone() {
                Tok::Ident(n) if n == "deinit" && !is_static => {
                    let start = self.bump().span;
                    if !matches!(kind, Kind::Class | Kind::Struct | Kind::Enum) {
                        return Err(Diagnostic::error(start, "deinitializers may only be declared within a class"));
                    }
                    let body_block = self.func_body_block()?;
                    body.methods.push(FuncDecl {
                        body_end: None,
                        is_override: false,
                        consuming: false,
                        throws: None,
                        extern_c: None,
                        is_async: false,
                        mutating: false,
                        kind: FuncKind::Deinit,
                        symbol: String::new(),
                        name: "deinit".into(),
                        name_span: start,
                        generics: Vec::new(),
                        requires: Vec::new(),
                        params: Vec::new(),
                        ret: None,
                        body: body_block,
                        span: start.to(self.prev_span()),
                    });
                    self.end_of_stmt()?;
                }
                Tok::RBrace if !is_static => {
                    if !wrapped.is_empty() {
                        self.start_wrapped(&mut body, kind == Kind::Struct, wrapped)?;
                    }
                    self.bump();
                    return Ok(body);
                }
                Tok::Semi if !is_static => {
                    self.bump();
                }
                Tok::Ident(n) if n == "indirect" && is_enum && !is_static && *self.peek_at(1) == Tok::Case => {
                    self.bump();
                    indirect_case = true;
                    continue;
                }
                Tok::Case if is_enum && !is_static => {
                    self.bump();
                    let indirect = std::mem::take(&mut indirect_case);
                    loop {
                        let (cname, span) = self.ident("enum case name")?;
                        let mut payload = Vec::new();
                        let mut defaults = Vec::new();
                        if *self.peek() == Tok::LParen && !self.tok().newline_before {
                            self.bump();
                            while *self.peek() != Tok::RParen {
                                // `case a(_ name: Int)`
                                let unlabeled = *self.peek() == Tok::Underscore
                                    && matches!(self.peek_at(1), Tok::Ident(_))
                                    && *self.peek_at(2) == Tok::Colon;
                                if unlabeled {
                                    self.bump();
                                }
                                let label = match (self.peek().clone(), self.peek_at(1)) {
                                    (Tok::Ident(l), Tok::Colon) => {
                                        self.bump();
                                        self.bump();
                                        (!unlabeled).then_some(l)
                                    }
                                    // `case missing(for: String)`
                                    (t, Tok::Colon) if keyword_label(&t).is_some() => {
                                        self.bump();
                                        self.bump();
                                        keyword_label(&t)
                                    }
                                    _ => None,
                                };
                                payload.push((label, self.type_ref()?));
                                defaults.push(if self.eat(&Tok::Assign) { Some(self.expr()?) } else { None });
                                if !self.eat(&Tok::Comma) {
                                    break;
                                }
                            }
                            self.expect(&Tok::RParen, "to end associated values")?;
                        }
                        let raw = if self.eat(&Tok::Assign) { Some(self.unary()?) } else { None };
                        body.cases.push(EnumCaseDecl { name: cname, span, payload, defaults, raw, indirect });
                        if !self.eat(&Tok::Comma) {
                            break;
                        }
                    }
                    self.end_of_stmt()?;
                }
                Tok::Let | Tok::Var => {
                    let start = self.span();
                    let mutable = self.bump().tok == Tok::Var;
                    let (mut fname, fspan) = self.ident("property name")?;
                    let ty = self.var_type()?;
                    if *self.peek() == Tok::LBrace && !self.observed() {
                        // Computed property.
                        let Some(ty) = ty else {
                            return Err(Diagnostic::error(fspan, "computed property must have an explicit type"));
                        };
                        if !mutable {
                            return Err(Diagnostic::error(start, "'let' declarations cannot be computed properties"));
                        }
                        self.computed(&mut body, fname, fspan, ty, is_static, Vec::new())?;
                        self.end_of_stmt()?;
                        continue;
                    }
                    let default = if self.eat(&Tok::Assign) { Some(self.expr()?) } else { None };
                    if ty.is_none() && default.is_none() {
                        return Err(Diagnostic::error(fspan, "type annotation missing in pattern"));
                    }
                    let span = start.to(self.prev_span());
                    if *self.peek() == Tok::LBrace && self.observed() {
                        if is_enum && !is_static {
                            return Err(Diagnostic::error(start, "enums must not contain stored properties"));
                        }
                        if !mutable {
                            return Err(Diagnostic::error(self.span(), LET_OBSERVED));
                        }
                        let inferred = default.as_ref().and_then(|e| self.value_type(e));
                        let Some(ty) = ty.clone().or(inferred) else {
                            let message = "a property with observers needs a type annotation here";
                            return Err(Diagnostic::error(fspan, message));
                        };
                        if is_override {
                            // `super.name` holds the value.
                            self.make_accessors(&fname, fspan, Owner::Super)?;
                            self.computed(&mut body, fname, fspan, ty, false, Vec::new())?;
                            self.end_of_stmt()?;
                            continue;
                        }
                        if is_static {
                            if !is_class_member && default.is_some() {
                                self.make_accessors(&fname, fspan, Owner::Type)?;
                                self.computed(&mut body, fname.clone(), fspan, ty.clone(), true, Vec::new())?;
                                fname = format!("${fname}");
                            }
                        } else {
                            self.observers(&mut body, &fname, fspan, &ty, kind != Kind::Class)?;
                            let ty = Some(ty);
                            body.fields.push(FieldDecl {
                                mutable,
                                ownership,
                                name: fname,
                                name_span: fspan,
                                ty,
                                default,
                                span,
                            });
                            self.end_of_stmt()?;
                            continue;
                        }
                    }
                    if is_static {
                        if is_class_member {
                            let message = "class stored properties not supported in classes; did you mean 'static'?";
                            return Err(Diagnostic::error(fspan, message));
                        }
                        // (`static var last: Int?` starts as `nil`.)
                        let may_miss = mutable && matches!(&ty, Some(t) if matches!(t.kind, TypeRefKind::Optional(..)));
                        let Some(init) = default.or(may_miss.then(|| Expr::new(ExprKind::Nil, fspan))) else {
                            return Err(Diagnostic::error(
                                fspan,
                                "'static var' declaration requires an initializer expression",
                            ));
                        };
                        let (ty, init) = Self::opaque_value(ty, Some(init));
                        let init = init.unwrap();
                        body.statics.push(StaticDecl {
                            mutable,
                            name: fname,
                            name_span: fspan,
                            ty,
                            init,
                            unique: String::new(),
                            resolved: Type::Unknown,
                        });
                    } else if is_enum {
                        return Err(Diagnostic::error(start, "enums must not contain stored properties"));
                    } else {
                        let (ty, default) = Self::opaque_value(ty, default);
                        body.fields.push(FieldDecl {
                            mutable,
                            ownership,
                            name: fname,
                            name_span: fspan,
                            ty,
                            default,
                            span,
                        });
                    }
                    self.vars_from = Some((from, fspan.start));
                    self.end_of_stmt()?;
                }
                // `subscript(i: Int) -> T { ... }`: a computed property with
                // parameters, named "subscript".
                Tok::Ident(n) if n == "subscript" && matches!(self.peek_at(1), Tok::LParen | Tok::Lt) => {
                    let span = self.bump().span;
                    let mut generics = self.generic_params()?;
                    let mut params = self.index_params()?;
                    own_generics(&mut generics, &mut params);
                    self.expect(&Tok::Arrow, "after subscript parameters")?;
                    let ty = self.type_ref()?;
                    let requires = self.where_clause(&mut generics, true)?;
                    if *self.peek() != Tok::LBrace {
                        return Err(Diagnostic::error(self.span(), "expected '{' to start subscript body"));
                    }
                    let mut plain = !is_static
                        && generics.is_empty()
                        && params.iter().all(|p| p.default.is_none() && !p.variadic && !p.autoclosure);
                    let from = body.methods.len();
                    self.computed(&mut body, "subscript".into(), span, ty, false, params)?;
                    let getter = &body.methods[from];
                    plain &= getter.throws.is_none() && !getter.is_async && !getter.mutating;
                    for f in body.methods[from..].iter_mut().filter(|_| !plain) {
                        subscript_function(f, is_static, kind == Kind::Class, &generics);
                    }
                    for f in &mut body.methods[from..] {
                        f.requires.clone_from(&requires);
                    }
                    self.end_of_stmt()?;
                }
                Tok::Func => {
                    let mut f = self.func(false, true)?;
                    if is_static {
                        f.kind = FuncKind::Static;
                    }
                    body.methods.push(f);
                    self.end_of_stmt()?;
                }
                Tok::Ident(n)
                    if (n == "consuming" || n == "borrowing") && !is_static && *self.peek_at(1) == Tok::Func =>
                {
                    let consuming = n == "consuming";
                    self.bump();
                    // (It makes a difference where a type can not be copied.)
                    let mut f = self.func(false, true)?;
                    f.consuming = consuming;
                    body.methods.push(f);
                    self.end_of_stmt()?;
                }
                Tok::Mutating if !is_static => {
                    let t = self.bump();
                    if kind == Kind::Class {
                        return Err(Diagnostic::error(t.span, "'mutating' is not valid on methods in classes"));
                    }
                    if *self.peek() != Tok::Func {
                        return Err(Diagnostic::error(self.span(), "expected 'func' after 'mutating'"));
                    }
                    body.methods.push(self.func(true, true)?);
                    self.end_of_stmt()?;
                }
                Tok::Init if !is_static => {
                    let start = self.bump().span;
                    let forced = *self.peek() == Tok::Bang;
                    let failable = self.eat(&Tok::Question) || self.eat(&Tok::Bang);
                    let mut generics = self.generic_params()?;
                    let mut params = self.params()?;
                    own_generics(&mut generics, &mut params);
                    let is_async = self.eat_word("async");
                    let mut throws = self.throws_clause()?;
                    let requires = self.where_clause(&mut generics, true)?;
                    let mut body_block = self.func_body_block()?;
                    // `init?(x: Int) { nil }`
                    if let [s @ Stmt { kind: StmtKind::Expr(Expr { kind: ExprKind::Nil, .. }), .. }] =
                        body_block.stmts.as_mut_slice()
                        && failable
                    {
                        s.kind = StmtKind::Return(Some(Expr::new(ExprKind::Nil, s.span)));
                    }
                    return_nil(&mut body_block, failable)?;
                    if failable {
                        let end = self.prev_span();
                        let mut made =
                            failable_factory(&params, throws.as_ref(), forced, is_async, &requires, start, end)?;
                        made.generics = generics.clone();
                        body.methods.push(made);
                        throws = throws.or_else(|| Some(Some(named_type(NO_VALUE, start))));
                    }
                    body.methods.push(FuncDecl {
                        body_end: None,
                        is_override: false,
                        consuming: false,
                        throws,
                        extern_c: None,
                        is_async,
                        mutating: kind != Kind::Class,
                        kind: FuncKind::Init,
                        symbol: String::new(),
                        name: "init".into(),
                        name_span: start,
                        generics,
                        requires,
                        params,
                        ret: None,
                        body: body_block,
                        span: start.to(self.prev_span()),
                    });
                    self.end_of_stmt()?;
                }
                Tok::Eof => return Err(Diagnostic::error(self.span(), format!("expected '}}' at end of {what}"))),
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!("expected a declaration in {what}, found {}", other.describe()),
                    ));
                }
            }
        }
    }

    /// A computed local variable, at its `{`: its getter and setter are
    /// local functions (sema/effects.rs).
    fn computed_local(&mut self, name: String, name_span: Span, ty: TypeRef) -> Result<Stmt> {
        let mut body = TypeBody::default();
        self.computed(&mut body, name.clone(), name_span, ty, false, Vec::new())?;
        let span = name_span.to(self.prev_span());
        let place = wrapped_place(&body.methods, &name);
        let mut all = body.methods.into_iter().map(|mut f| {
            let prefix = if f.kind == FuncKind::Setter { LOCAL_SETTER } else { GETTER };
            f.name = format!("{prefix}{name}");
            f.kind = FuncKind::Normal;
            f.mutating = false;
            Stmt { kind: StmtKind::LocalFunc(Box::new(f)), span }
        });
        let getter = all.next().unwrap();
        self.after.extend(all);
        self.after.extend(place.map(|f| Stmt { kind: StmtKind::LocalFunc(Box::new(f)), span }));
        self.end_of_stmt()?;
        Ok(getter)
    }

    /// `var name: T { get-body }` or `{ get { } set { } }`.
    fn computed(
        &mut self,
        body: &mut TypeBody,
        name: String,
        name_span: Span,
        ty: TypeRef,
        is_static: bool,
        index: Vec<Param>,
    ) -> Result<()> {
        let start = self.span();
        let is_accessor =
            |t: &Tok| matches!(t, Tok::Ident(n) if ["get", "set", "_read", "_modify"].contains(&n.as_str()));
        let is = |t: &Tok, words: &[&str]| matches!(t, Tok::Ident(n) if words.contains(&n.as_str()));
        let special = is(self.peek_at(1), &["get"]) && is(self.peek_at(2), &["async", "throws"])
            || (*self.peek_at(1) == Tok::Mutating || is(self.peek_at(1), &["nonmutating", "borrowing", "__consuming"]))
                && is_accessor(self.peek_at(2));
        if is_accessor(self.peek_at(1)) && *self.peek_at(2) == Tok::LBrace
            || special
            || is_accessor(self.peek_at(1)) && matches!(self.peek_at(2), Tok::LParen)
        {
            self.bump(); // {
            let mut getter = None;
            let mut setter = None;
            let mut nonmutating = false;
            let mut effects = Effects::default();
            while *self.peek() != Tok::RBrace {
                if *self.peek() == Tok::Mutating && is_accessor(self.peek_at(1)) {
                    self.bump();
                    effects.mutating |= is(self.peek(), &["get"]);
                    continue;
                }
                let (acc, acc_span) = self.ident("'get' or 'set'")?;
                match acc.as_str() {
                    // The setter does not change the value itself.
                    "nonmutating" if is_accessor(self.peek()) => {
                        nonmutating |= is(self.peek(), &["set"]);
                        continue;
                    }
                    "__consuming" | "borrowing" if is_accessor(self.peek()) => continue,
                    "get" => {
                        effects.is_async = self.eat_word("async");
                        effects.throws = self.throws_clause()?;
                        let b = self.func_body_block()?;
                        getter = Some((b, self.prev_span()));
                    }
                    "_read" => {
                        let mut b = self.yielding_body(false)?;
                        yields::settle(&mut b.0, &b.1)?;
                        getter = getter.or(Some((b.0, self.prev_span())));
                    }
                    "_modify" => {
                        let b = self.yielding_body(true)?.0;
                        setter = setter.or(Some((yields::YIELDED.to_string(), b, acc_span)));
                    }
                    "set" => {
                        let mut pname = "newValue".to_string();
                        if self.eat(&Tok::LParen) {
                            pname = self.ident("setter parameter name")?.0;
                            self.expect(&Tok::RParen, "after setter parameter")?;
                        }
                        let b = self.func_body_block()?;
                        setter = Some((pname, b, acc_span));
                    }
                    "willSet" | "didSet" => return Err(observers::beside(&acc, acc_span, getter.is_some())),
                    _ => return Err(Diagnostic::error(acc_span, "expected 'get' or 'set' accessor")),
                }
                self.eat(&Tok::Semi);
            }
            self.bump(); // }
            let Some((g, end)) = getter else {
                return Err(Diagnostic::error(start, "computed property must have a getter"));
            };
            if let Some((_, _, at)) = &setter {
                effects.beside_setter(*at, &name)?;
            }
            body.methods.push(self.accessor(
                &name,
                name_span,
                Some(ty.clone()),
                index.clone(),
                g,
                FuncKind::Getter,
                is_static,
                start,
            ));
            let f = body.methods.last_mut().unwrap();
            f.body_end = Some(end.end);
            // (One that a setter can follow stays a getter.)
            let in_place = effects.mutating && setter.is_some() && !is_static && name != "subscript";
            if in_place {
                f.mutating = true;
                place_accessor(f);
            } else {
                effects.put(f);
            }
            if let Some((pname, b, span)) = setter {
                let param = new_value(pname, ty, span);
                let mut params = index;
                params.push(param);
                let (kind, name) = match is_static {
                    true => (FuncKind::Static, format!("{STATIC_SETTER}{name}")),
                    false => (FuncKind::Setter, name),
                };
                let mut f = self.accessor(&name, name_span, None, params, b, kind, is_static, start);
                f.mutating &= !nonmutating;
                if in_place {
                    place_accessor(&mut f);
                }
                body.methods.push(f);
            }
        } else {
            let g = self.func_body_block()?;
            body.methods.push(self.accessor(&name, name_span, Some(ty), index, g, FuncKind::Getter, is_static, start));
        }
        Ok(())
    }

    /// Gives the stored properties of classes that a subclass may override
    /// a getter and a setter.
    fn overridden_fields(&mut self, items: &mut [Item]) {
        let mut names = std::collections::HashSet::new();
        for item in &*items {
            if let Item::Struct(s) = item {
                let own = s.methods.iter().filter(|m| m.is_override && m.kind == FuncKind::Getter);
                names.extend(own.map(|m| m.name.clone()));
            }
        }
        for item in items {
            let Item::Struct(s) = item else { continue };
            if !s.is_class {
                continue;
            }
            for f in s.fields.iter().filter(|f| names.contains(&f.name)) {
                let known = s.methods.iter().any(|m| m.name_span == f.name_span);
                let ty = f.ty.clone().or_else(|| f.default.as_ref().and_then(|e| self.value_type(e)));
                if let (false, Some(ty)) = (known, ty) {
                    let mut body = TypeBody::default();
                    self.around_stored(&mut body, &f.name, f.name_span, &ty, f.span, [None; 2]);
                    body.methods.truncate(1 + usize::from(f.mutable));
                    body.methods.iter_mut().for_each(|m| m.span = f.span);
                    s.methods.append(&mut body.methods);
                }
            }
        }
    }

    fn at_wrapper(&self) -> bool {
        matches!(self.peek(), Tok::Ident(n) if n.starts_with('@') && self.wrappers.contains_key(&n[1..]))
    }

    /// `@Wrapper(...) var x: T = value`, at the attribute: puts what it
    /// stands for (see `wrappers`) in its place. Returns the name, how it
    /// starts and the tokens of its wrapper for a value.
    fn wrapped(&mut self, member: bool, in_value: bool) -> Result<(String, Start, Vec<Token>)> {
        let from = self.pos;
        let Token { tok: Tok::Ident(attribute), span: at, .. } = self.bump() else { unreachable!("at a wrapper") };
        let wrapper = self.wrappers[&attribute[1..]].clone();
        let mut v = Wrapped { at, ..Wrapped::default() };
        (v.type_args, v.args) = self.wrapper_args()?;
        while self.at_wrapper() {
            let Token { tok: Tok::Ident(attribute), .. } = self.bump() else { unreachable!("at a wrapper") };
            let wrapper = self.wrappers[&attribute[1..]].clone();
            let (type_args, args) = self.wrapper_args()?;
            v.inner.push(Inner { wrapper, type_args, args });
        }
        let modifiers = self.pos;
        while !matches!(self.peek(), Tok::Var | Tok::Let) {
            match self.peek() {
                Tok::Ident(n) if n == "static" || n == "override" => {}
                Tok::Ident(n) if n == "lazy" || n == "weak" || n == "unowned" => {
                    return Err(Diagnostic::error(
                        at,
                        format!("property wrapper cannot be applied to a '{n}' property"),
                    ));
                }
                _ => return Err(Diagnostic::error(at, "a property wrapper is only supported on a variable")),
            }
            self.bump();
        }
        v.modifiers = self.toks[modifiers..self.pos].to_vec();
        if self.bump().tok == Tok::Let {
            return Err(Diagnostic::error(at, "property wrapper can only be applied to a 'var'"));
        }
        (v.name, v.name_span) = self.ident("variable name")?;
        if self.eat(&Tok::Colon) {
            let start = self.pos;
            self.type_ref()?;
            v.ty = self.toks[start..self.pos].to_vec();
        }
        if self.eat(&Tok::Assign) {
            let start = self.pos;
            let seen = (self.used_params, self.unsafe_spans.len(), self.after.len());
            let value = self.expr()?;
            self.used_params = seen.0;
            self.unsafe_spans.truncate(seen.1);
            self.after.truncate(seen.2);
            v.init = Some(self.toks[start..self.pos].to_vec());
            if v.ty.is_empty() {
                v.ty = self.value_type(&value).and_then(|t| type_tokens(&t)).unwrap_or_default();
            }
        }
        if *self.peek() == Tok::LBrace && !self.tok().newline_before {
            if !self.observed() {
                return Err(Diagnostic::error(at, "property wrapper cannot be applied to a computed property"));
            }
            self.make_accessors(&v.name, v.name_span, Owner::Wrapped)?;
            let end = observers::closing(&self.toks, self.pos);
            v.observers = self.toks[self.pos..=end].to_vec();
            self.pos = end + 1;
        }
        if *self.peek() == Tok::Comma {
            return Err(Diagnostic::error(at, "property wrapper can only apply to a single variable"));
        }
        let made = wrapper.make(&v, member, in_value)?;
        self.toks.splice(from..self.pos, made.tokens);
        self.pos = from;
        self.wrapped.push((v.name_span.start, at.start));
        Ok((v.name, made.start, made.from_value))
    }

    /// `<Int>` and `(0...9)` after the name of a wrapper, without brackets.
    fn wrapper_args(&mut self) -> Result<(Given, Given)> {
        let (mut type_args, mut args) = (None, None);
        if *self.peek() == Tok::Lt {
            self.bump();
            let start = self.pos;
            self.type_ref()?;
            while self.eat(&Tok::Comma) {
                self.type_ref()?;
            }
            type_args = Some(self.toks[start..self.pos].to_vec());
            self.close_angle()?;
        }
        if *self.peek() == Tok::LParen && !self.tok().space_before {
            let end = wrappers::close(&self.toks, self.pos);
            args = Some(self.toks[self.pos + 1..end].to_vec());
            self.pos = (end + 1).min(self.toks.len() - 1);
        }
        Ok((type_args, args))
    }

    /// Makes the initializers in `body` start the wrappers of `wrapped` when
    /// they give the variables a value. A struct without one gets its
    /// memberwise initializer here: its parameters are the variables.
    fn start_wrapped(
        &mut self,
        body: &mut TypeBody,
        is_struct: bool,
        wrapped: Vec<(String, Start, Vec<Token>)>,
    ) -> Result<()> {
        let mut starts = Vec::new();
        for (name, start, from_value) in wrapped {
            let at = self.pos;
            let count = from_value.len();
            self.toks.splice(at..at, from_value);
            let value = self.expr()?;
            self.toks.drain(at..at + count);
            self.pos = at;
            starts.push((name, start, value));
        }
        for f in body.methods.iter_mut().filter(|f| f.kind == FuncKind::Init) {
            for (name, start, value) in &starts {
                let delegates = f.body.stmts.iter().any(|s| {
                    matches!(&s.kind, StmtKind::Expr(e)
                        if matches!(&e.kind, ExprKind::Call { callee: Callee::Method(x, n, _), .. }
                            if n == "init" && matches!(x.kind, ExprKind::SelfRef)))
                });
                let mut done = *start != Start::Later || delegates;
                let hidden = f.params.iter().any(|p| p.name == *name);
                start_with(&mut f.body, name, value, hidden, &mut done);
            }
        }
        if !is_struct || body.methods.iter().any(|m| m.kind == FuncKind::Init) {
            return Ok(());
        }
        let mut fields = Vec::new();
        for f in &body.fields {
            let mut f = f.clone();
            let wrapper = starts.iter().find(|s| f.name.strip_prefix('_') == Some(&s.0));
            if let Some((name, start, value)) = wrapper.filter(|s| s.1 != Start::Own) {
                let getter = body.methods.iter().find(|m| m.kind == FuncKind::Getter && m.name == *name);
                f.name.clone_from(name);
                f.ty = getter.and_then(|g| g.ret.clone());
                f.default = f.default.filter(|_| *start == Start::Value);
                for _ in 0..wrapper_layers(value) {
                    f.default = match f.default.map(|e| e.kind) {
                        Some(ExprKind::Call { mut args, .. }) => Some(args.remove(0).value),
                        _ => None,
                    };
                }
            } else if f.ty.is_none() {
                f.ty = f.default.as_ref().and_then(|e| self.value_type(e));
            }
            fields.push(f);
        }
        let mut init = memberwise_init(&fields, self.span());
        for p in &mut init.params {
            p.escaping = matches!(p.ty.kind, TypeRefKind::Func(..));
            if let Some((name, ..)) = starts.iter().find(|s| p.name.strip_prefix('_') == Some(&s.0)) {
                p.label = Some(name.clone());
            }
        }
        for (name, _, value) in starts.iter().filter(|s| s.1 != Start::Own) {
            start_with(&mut init.body, name, value, true, &mut false);
        }
        body.methods.push(init);
        Ok(())
    }

    /// Puts a getter and a setter in the place of the observers here.
    fn make_accessors(&mut self, name: &str, at: Span, of: Owner) -> Result<()> {
        let end = observers::closing(&self.toks, self.pos);
        let new = observers::accessors(&self.toks[self.pos..=end], name, at, of)?;
        self.toks.splice(self.pos..=end, new);
        Ok(())
    }

    /// `{ willSet { ... } didSet { ... } }`: a getter and a setter with the
    /// name of the stored property, which only they, and the initializers,
    /// use directly. The observers are methods that the setter calls.
    fn observers(
        &mut self,
        body: &mut TypeBody,
        name: &str,
        name_span: Span,
        ty: &TypeRef,
        mutating: bool,
    ) -> Result<()> {
        let start = self.bump().span;
        let first = self.ident("'willSet' or 'didSet'")?;
        self.pos -= 1;
        let mut found: [Option<bool>; 2] = [None, None];
        while *self.peek() != Tok::RBrace {
            let (word, span) = self.ident("'willSet' or 'didSet'")?;
            let which = match word.as_str() {
                "willSet" => 0,
                "didSet" => 1,
                "get" | "set" => return Err(observers::beside(&first.0, first.1, word == "get")),
                _ => return Err(Diagnostic::error(span, "expected 'willSet' or 'didSet'")),
            };
            if found[which].is_some() {
                let message = format!("variable already has '{word}'");
                return Err(Diagnostic::error(span, message));
            }
            let mut param = ["newValue", "oldValue"][which].to_string();
            let mut used = false;
            if self.eat(&Tok::LParen) {
                param = self.ident("parameter name")?.0;
                self.expect(&Tok::RParen, "after the parameter name")?;
                used = true;
            }
            let from = self.pos;
            let block = self.func_body_block()?;
            used |= observers::mentions(&self.toks[from..self.pos], &param);
            found[which] = Some(used);
            let param = new_value(param, ty.clone(), span);
            let method = format!("${word}_{name}");
            let mut f = self.accessor(&method, span, None, vec![param], block, FuncKind::Normal, false, start);
            f.mutating = mutating;
            body.methods.push(f);
            self.eat(&Tok::Semi);
        }
        self.bump();
        self.around_stored(body, name, name_span, ty, start, found);
        Ok(())
    }

    /// The getter and the setter of the stored property `name`, which has
    /// these observers (and whether they use their parameter).
    fn around_stored(
        &mut self,
        body: &mut TypeBody,
        name: &str,
        name_span: Span,
        ty: &TypeRef,
        start: Span,
        found: [Option<bool>; 2],
    ) {
        let expr = |kind| Expr::new(kind, name_span);
        let this = || Box::new(expr(ExprKind::SelfRef));
        let stored = || expr(ExprKind::Member(this(), name.to_string(), name_span));
        let named = |n: &str| expr(ExprKind::Name(n.to_string()));
        let stmt = |kind| Stmt { kind, span: name_span };
        let call = |word: &str, value: Expr| {
            let callee = Callee::Method(this(), format!("${word}_{name}"), name_span);
            let args = vec![Arg { label: None, value }];
            stmt(StmtKind::Expr(expr(ExprKind::Call { callee, args, target: CallTarget::Unresolved })))
        };
        let mut stmts = Vec::new();
        if found[0].is_some() {
            stmts.push(call("willSet", named("$new")));
        }
        // Without a use of the old value, the new one stands for it.
        let mut old = "$new";
        if found[1] == Some(true) {
            old = "$old";
            stmts.push(stmt(StmtKind::VarDecl {
                mutable: false,
                name: old.into(),
                name_span,
                ty: None,
                init: Some(stored()),
                resolved: Type::Unknown,
            }));
        }
        stmts.push(stmt(StmtKind::Assign { target: stored(), op: AssignOp::Assign, value: named("$new") }));
        if found[1].is_some() {
            stmts.push(call("didSet", named(old)));
        }
        let get = Block { stmts: vec![stmt(StmtKind::Return(Some(stored())))] };
        let param = new_value("$new".into(), ty.clone(), name_span);
        let ty = Some(ty.clone());
        body.methods.push(self.accessor(name, name_span, ty, vec![], get, FuncKind::Getter, false, start));
        let set = Block { stmts };
        body.methods.push(self.accessor(name, name_span, None, vec![param], set, FuncKind::Setter, false, start));
    }

    /// `lazy var name: T = value` in a function, as a hidden variable and
    /// one with accessors: puts their tokens in its place.
    fn lazy_variable(&mut self) -> Result<()> {
        let from = self.pos;
        let at = self.bump().span;
        self.bump(); // var
        let name = self.ident("variable name")?;
        let span = self.span();
        let start = self.pos + 1;
        let mut ty = None;
        if self.eat(&Tok::Colon) {
            self.type_ref()?;
            ty = Some(self.toks[start..self.pos].to_vec());
        }
        self.expect(&Tok::Assign, "to give the 'lazy' variable its value")?;
        let start = self.pos;
        let seen = (self.used_params, self.unsafe_spans.len(), self.after.len());
        let value = self.expr()?;
        self.used_params = seen.0;
        self.unsafe_spans.truncate(seen.1);
        self.after.truncate(seen.2);
        let Some(ty) = ty.or_else(|| self.value_type(&value).and_then(|t| type_tokens(&t))) else {
            return Err(Diagnostic::error(span, "a 'lazy' variable needs a type annotation here"));
        };
        let hidden = format!("ts__lazy_{}", name.0);
        let mut out = wrappers::quote(&format!("var {hidden}: ("), at);
        out.extend(ty.iter().cloned());
        out.extend(wrappers::quote(")? = nil; var", at));
        out.push(Token { tok: Tok::Ident(name.0), span: name.1, newline_before: false, space_before: true });
        out.extend(wrappers::quote(":", at));
        out.extend(ty.iter().cloned());
        out.extend(wrappers::quote(&format!("{{ get {{ if {hidden} == nil {{ let ts__lazyValue:"), at));
        out.extend(ty);
        out.extend(wrappers::quote("=", at));
        out.extend_from_slice(&self.toks[start..self.pos]);
        let rest = format!("; {hidden} = ts__lazyValue }}; return {hidden}! }} set {{ {hidden} = newValue }} }}");
        out.extend(wrappers::quote(&rest, at));
        self.toks.splice(from..self.pos, out);
        self.pos = from;
        Ok(())
    }

    /// The type of the value `e`, if that is plain to see.
    fn value_type(&self, e: &Expr) -> Option<TypeRef> {
        let name = match &e.kind {
            ExprKind::Int(_) => "Int",
            ExprKind::Float(_) => "Double",
            ExprKind::Bool(_) => "Bool",
            ExprKind::Str(_) => "String",
            ExprKind::Unary(UnOp::Neg, x) => return self.value_type(x),
            ExprKind::Call { callee: Callee::Type(t), .. } => return Some(t.clone()),
            ExprKind::Call { callee: Callee::Name(n, _), .. } if n.starts_with(char::is_uppercase) => n,
            ExprKind::Member(base, ..) | ExprKind::Call { callee: Callee::Method(base, ..), .. }
                if matches!(base.kind, ExprKind::SelfRef) =>
            {
                return self.told_type(e);
            }
            // `State.idle` and `Event.key("a")` are of that type, most of the time.
            ExprKind::Member(base, member, _) | ExprKind::Call { callee: Callee::Method(base, member, _), .. } => {
                let ExprKind::Name(n) = &base.kind else { return None };
                if !n.starts_with(char::is_uppercase) {
                    return None;
                }
                self.static_type(n, member)?
            }
            ExprKind::ArrayLit(elems) => {
                let kind = TypeRefKind::Array(Box::new(self.value_type(elems.first()?)?));
                return Some(TypeRef { kind, span: e.span });
            }
            _ => return self.told_type(e),
        };
        Some(named_type(name, e.span))
    }

    /// The type of `e`, in the body of a type, from what it names: functions
    /// and properties that say theirs, and what a closure gives.
    fn told_type(&self, e: &Expr) -> Option<TypeRef> {
        match &e.kind {
            ExprKind::Name(n) => self.declared_type(n, false),
            ExprKind::Member(base, n, _) if matches!(base.kind, ExprKind::SelfRef) => self.declared_type(n, false),
            ExprKind::Call { callee: Callee::Name(n, _), .. } => self.declared_type(n, true),
            ExprKind::Call { callee: Callee::Method(base, n, _), .. } if matches!(base.kind, ExprKind::SelfRef) => {
                self.declared_type(n, true)
            }
            ExprKind::Binary(op, a, b) => {
                let (a, b) = (self.value_type(a)?, self.value_type(b)?);
                match op {
                    BinOp::Eq | BinOp::Ne | BinOp::Lt | BinOp::Gt | BinOp::Le | BinOp::Ge | BinOp::And | BinOp::Or => {
                        Some(named_type("Bool", e.span))
                    }
                    // (`2 * width`: the number is what the other is.)
                    _ => Some(if matches!(&a.kind, TypeRefKind::Name(n) if n == "Int") { b } else { a }),
                }
            }
            ExprKind::Ternary(_, a, _) => self.value_type(a),
            ExprKind::Call { callee: Callee::Value(f), args, .. } if args.is_empty() => {
                let ExprKind::Closure(c) = &f.kind else { return None };
                if c.ret.is_some() || c.throws || c.is_async {
                    return c.ret.clone();
                }
                let (last, before) = c.body.stmts.split_last()?;
                let value = match &last.kind {
                    StmtKind::Return(Some(x)) => x,
                    StmtKind::Expr(x) if before.is_empty() => x,
                    _ => return None,
                };
                let ExprKind::Name(n) = &value.kind else { return self.value_type(value) };
                let own = before.iter().find_map(|s| match &s.kind {
                    StmtKind::VarDecl { name, ty, init, .. } if name == n => Some((ty, init)),
                    _ => None,
                });
                match own {
                    Some((Some(t), _)) => Some(t.clone()),
                    Some((None, init)) => self.value_type(init.as_ref()?),
                    None => self.value_type(value),
                }
            }
            _ => None,
        }
    }

    /// The type that the property or function `name` says it has: one of the
    /// type around the next token, or else a global one.
    fn declared_type(&self, name: &str, function: bool) -> Option<TypeRef> {
        let mut depth = 0;
        let open = (0..self.pos).rev().find(|k| {
            match self.toks[*k].tok {
                Tok::RBrace => depth += 1,
                Tok::LBrace if depth == 0 => return true,
                Tok::LBrace => depth -= 1,
                _ => {}
            }
            false
        });
        let at = open
            .and_then(|k| self.declared_at(k + 1, name, function))
            .or_else(|| self.declared_at(0, name, function))?;
        let mut there = self.clone();
        there.pos = at;
        there.type_ref().ok()
    }

    /// Where the type starts that `name`, declared in the block that starts
    /// at `from`, says it has.
    fn declared_at(&self, from: usize, name: &str, function: bool) -> Option<usize> {
        let word = |k: usize| match self.toks.get(k).map(|t| &t.tok) {
            Some(Tok::Ident(n)) => n.as_str(),
            _ => "",
        };
        let is = |k: usize, tok: &Tok| self.toks.get(k).is_some_and(|t| t.tok == *tok);
        let mut depth = 0;
        let mut found = None;
        for k in from..self.toks.len() {
            match self.toks[k].tok {
                Tok::LBrace | Tok::LParen => depth += 1,
                Tok::RBrace | Tok::RParen if depth == 0 => break,
                Tok::RBrace | Tok::RParen => depth -= 1,
                Tok::Let | Tok::Var if !function && depth == 0 && word(k + 1) == name => {
                    return is(k + 2, &Tok::Colon).then_some(k + 3);
                }
                Tok::Func if function && depth == 0 && word(k + 1) == name => {
                    if found.is_some() || !is(k + 2, &Tok::LParen) {
                        return None;
                    }
                    let mut inside = 0;
                    let close = (k + 2..self.toks.len()).find(|i| {
                        inside += is(*i, &Tok::LParen) as i32 - is(*i, &Tok::RParen) as i32;
                        inside == 0
                    })?;
                    found = Some(close + 1);
                }
                _ => {}
            }
        }
        let at = found?;
        is(at, &Tok::Arrow).then_some(at + 1)
    }

    /// The name of the type of `owner.member`: what a `static let member` of
    /// the program says, or else `owner`.
    fn static_type<'a>(&'a self, owner: &'a str, member: &str) -> Option<&'a str> {
        let word = |k: usize| match self.toks.get(k).map(|t| &t.tok) {
            Some(Tok::Ident(n)) => n.as_str(),
            _ => "",
        };
        let declared = |k: &usize| {
            matches!(self.toks[*k].tok, Tok::Let | Tok::Var | Tok::Func)
                && word(k + 1) == member
                && *k > 0
                && word(k - 1) == "static"
        };
        let Some(k) = (0..self.toks.len()).find(declared) else { return Some(owner) };
        let ends = |k: usize| {
            self.toks.get(k).is_none_or(|t| {
                t.newline_before || matches!(t.tok, Tok::LBrace | Tok::RBrace | Tok::Assign | Tok::Semi | Tok::Comma)
            })
        };
        let named = |t: &'a str| if t == "Self" { owner } else { t };
        match (&self.toks.get(k + 2)?.tok, &self.toks.get(k + 3)?.tok) {
            (Tok::Colon, Tok::Ident(t)) if ends(k + 4) => Some(named(t)),
            (Tok::Assign, Tok::Int(_)) if ends(k + 4) => Some("Int"),
            (Tok::Assign, Tok::Float(_)) if ends(k + 4) => Some("Double"),
            (Tok::Assign, Tok::Str(_)) if ends(k + 4) => Some("String"),
            (Tok::Assign, Tok::True | Tok::False) if ends(k + 4) => Some("Bool"),
            (Tok::Assign, Tok::Ident(t)) if t.starts_with(char::is_uppercase) => {
                let called = self.toks.get(k + 4).is_some_and(|t| t.tok == Tok::LParen && !t.newline_before);
                called.then(|| named(t))
            }
            _ => None,
        }
    }

    /// `lazy var name: T = value`: a hidden optional stored property, set
    /// by a getter the first time it is read.
    fn lazy_property(&mut self, in_class: bool, body: &mut TypeBody) -> Result<()> {
        let start = self.bump().span;
        self.bump(); // var
        let (name, name_span) = self.ident("property name")?;
        let at = self.span();
        let ty = if self.eat(&Tok::Colon) { Some(self.type_ref()?) } else { None };
        self.expect(&Tok::Assign, "to give the 'lazy' property its value")?;
        let value = self.expr()?;
        let Some(ty) = ty.or_else(|| self.value_type(&value)) else {
            return Err(Diagnostic::error(at, "a 'lazy' property needs a type annotation here"));
        };
        let span = start.to(self.prev_span());
        let hidden = format!("{LAZY}{name}");
        let slot =
            || Expr::new(ExprKind::Member(Box::new(Expr::new(ExprKind::SelfRef, span)), hidden.clone(), span), span);
        let name_of = |n: &str| Expr::new(ExprKind::Name(n.into()), span);
        let stmt = |kind: StmtKind| Stmt { kind, span };
        body.fields.push(FieldDecl {
            mutable: true,
            ownership: Ownership::Strong,
            name: hidden.clone(),
            name_span: span,
            ty: Some(TypeRef { kind: TypeRefKind::Optional(Box::new(ty.clone()), false), span: ty.span }),
            default: Some(Expr::new(ExprKind::Nil, span)),
            span,
        });
        // if let v = self.$lazy_name { return v }
        // let v: T = value; self.$lazy_name = v; return v
        let getter = Block {
            stmts: vec![
                stmt(StmtKind::If {
                    conds: vec![Cond::Let {
                        mutable: false,
                        name: "$lazyValue".into(),
                        name_span: span,
                        value: slot(),
                        ty: Type::Unknown,
                    }],
                    then: Block { stmts: vec![stmt(StmtKind::Return(Some(name_of("$lazyValue"))))] },
                    els: None,
                }),
                stmt(StmtKind::VarDecl {
                    mutable: false,
                    name: "$lazyValue".into(),
                    name_span: span,
                    ty: Some(ty.clone()),
                    init: Some(value),
                    resolved: Type::Unknown,
                }),
                stmt(StmtKind::Assign { target: slot(), op: AssignOp::Assign, value: name_of("$lazyValue") }),
                stmt(StmtKind::Return(Some(name_of("$lazyValue")))),
            ],
        };
        body.methods.push(self.accessor(
            &name,
            name_span,
            Some(ty.clone()),
            Vec::new(),
            getter,
            FuncKind::Getter,
            false,
            start,
        ));
        let param = Param {
            label: None,
            name: "newValue".into(),
            ty,
            span,
            default: None,
            inout: false,
            convention: ParamConvention::Default,
            escaping: false,
            variadic: false,
            autoclosure: false,
        };
        let setter = Block {
            stmts: vec![stmt(StmtKind::Assign { target: slot(), op: AssignOp::Assign, value: name_of("newValue") })],
        };
        body.methods.push(self.accessor(&name, name_span, None, vec![param], setter, FuncKind::Setter, false, start));
        if !in_class {
            // Reading it changes the value.
            let n = body.methods.len() - 2;
            body.methods[n].mutating = true;
            body.methods[n..].iter_mut().for_each(place_accessor);
        }
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn accessor(
        &self,
        name: &str,
        name_span: Span,
        ret: Option<TypeRef>,
        params: Vec<Param>,
        body: Block,
        kind: FuncKind,
        is_static: bool,
        start: Span,
    ) -> FuncDecl {
        let kind = match (kind, is_static) {
            (FuncKind::Getter, true) => FuncKind::StaticGetter,
            (k, _) => k,
        };
        FuncDecl {
            body_end: None,
            is_override: false,
            consuming: false,
            throws: None,
            extern_c: None,
            is_async: false,
            mutating: kind == FuncKind::Setter,
            kind,
            symbol: String::new(),
            name: name.to_string(),
            name_span,
            generics: Vec::new(),
            requires: Vec::new(),
            params,
            ret,
            body,
            span: start.to(self.prev_span()),
        }
    }

    /// A function body, with loop/switch context reset.
    fn func_body_block(&mut self) -> Result<Block> {
        let saved = (self.loop_depth, self.switch_depth, std::mem::take(&mut self.labels), self.in_defer);
        (self.loop_depth, self.switch_depth, self.in_defer) = (0, 0, false);
        let open = self.span();
        let body = self.block().and_then(|b| self.built_body(open, b));
        (self.loop_depth, self.switch_depth, self.labels, self.in_defer) = saved;
        body
    }

    /// The body of a `_read` or `_modify` accessor, and where it yields.
    fn yielding_body(&mut self, modify: bool) -> Result<(Block, Vec<Span>)> {
        let at = self.span();
        let outer = self.yielding.replace((modify, Vec::new()));
        let body = self.func_body_block();
        let (_, places) = std::mem::replace(&mut self.yielding, outer).unwrap();
        let body = body?;
        // (One that stops the program gives nothing.)
        let stops = |s: &Stmt| {
            matches!(&s.kind, StmtKind::Expr(e) if matches!(&e.kind, ExprKind::Call { callee: Callee::Name(n, _), .. }
                if n == "fatalError" || n == "preconditionFailure"))
        };
        if places.is_empty() && !body.stmts.last().is_some_and(stops) {
            return Err(Diagnostic::error(at, "accessor must yield before returning"));
        }
        Ok((body, places))
    }

    /// `yield x` in a `_read` accessor, or `yield &x` in a `_modify` one.
    fn yield_stmt(&mut self, modify: bool) -> Result<Stmt> {
        let start = self.span();
        self.bump();
        let kind = if modify {
            if !self.eat(&Tok::Op(BinOp::BitAnd)) {
                self.expect(&Tok::Amp, "before what is changed")?;
            }
            let target = self.unary()?;
            let value = Expr::new(ExprKind::Name(yields::YIELDED.into()), target.span);
            StmtKind::Assign { target, op: AssignOp::Assign, value }
        } else {
            StmtKind::Return(Some(self.expr()?))
        };
        let span = start.to(self.prev_span());
        self.yielding.as_mut().unwrap().1.push(span);
        self.end_of_stmt()?;
        Ok(Stmt { kind, span })
    }

    /// At `@unknown default` or `@unknown case`.
    fn at_unknown_case(&self) -> bool {
        matches!(self.peek(), Tok::Ident(n) if n == "@unknown") && matches!(self.peek_at(1), Tok::Case | Tok::Default)
    }

    fn switch_stmt(&mut self) -> Result<Stmt> {
        let start = self.expect(&Tok::Switch, "")?;
        let subject = self.trailing(false, Self::expr)?;
        self.expect(&Tok::LBrace, "after 'switch' subject")?;
        let (mut cases, mut all_tests) = (Vec::new(), Vec::new());
        self.switch_depth += 1;
        while *self.peek() != Tok::RBrace {
            let cstart = self.span();
            let mut patterns = Vec::new();
            let mut guard = None;
            let mut tests: Vec<(usize, Expr)> = Vec::new();
            // `@unknown default`: there are no cases to come that it could
            // warn about.
            let unknown = self.at_unknown_case();
            if unknown {
                self.bump();
            }
            match self.peek() {
                Tok::Default => {
                    let word = self.bump().span;
                    if !matches!(self.peek(), Tok::Colon | Tok::Where) {
                        return Err(Diagnostic::error(word, "expected ':' after 'default'"));
                    }
                }
                Tok::Case => {
                    self.bump();
                    loop {
                        let start = self.span();
                        patterns.push(self.pattern(None)?);
                        if unknown && !matches!(patterns.last().unwrap().kind, PatternKind::Wildcard) {
                            return Err(Diagnostic::error(
                                start,
                                "'@unknown' is only supported for catch-all cases (\"case _\")",
                            ));
                        }
                        // `where` is about the pattern before it.
                        if self.eat(&Tok::Where) {
                            let test = self.expr()?;
                            if self.eat(&Tok::Comma) {
                                tests.push((patterns.len(), test));
                                continue;
                            }
                            guard = Some(test);
                            break;
                        }
                        if !self.eat(&Tok::Comma) {
                            break;
                        }
                    }
                }
                Tok::Eof => return Err(Diagnostic::error(self.span(), "expected '}' at end of 'switch'")),
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!(
                            "all statements inside a switch must be covered by a 'case' or 'default', found {}",
                            other.describe()
                        ),
                    ));
                }
            }
            let colon = self.expect(&Tok::Colon, "after case pattern")?;
            let mut stmts = Vec::new();
            while !matches!(self.peek(), Tok::Case | Tok::Default | Tok::RBrace | Tok::Eof) && !self.at_unknown_case() {
                if self.eat(&Tok::Semi) {
                    continue;
                }
                stmts.push(self.stmt()?);
                stmts.append(&mut self.after);
            }
            self.ends_with(&stmts, self.prev_span());
            if stmts.is_empty() {
                let label = if patterns.is_empty() { "default" } else { "case" };
                return Err(Diagnostic::error(
                    cstart.to(colon),
                    format!("'{label}' label in a 'switch' must have at least one executable statement"),
                )
                .with_note("add 'break' to do nothing"));
            }
            if unknown && *self.peek() != Tok::RBrace {
                let text = "'@unknown' can only be applied to the last case in a switch";
                return Err(Diagnostic::error(cstart, text));
            }
            let mut names = Vec::new();
            patterns.iter().for_each(|p| bound_names(p, &mut names));
            let body = Block { stmts: apart(stmts, &names) };
            cases.push(SwitchCase { patterns, guard, body, span: cstart.to(colon) });
            all_tests.push(tests);
        }
        self.switch_depth -= 1;
        self.bump();
        if cases.is_empty() {
            return Err(Diagnostic::error(
                start,
                "'switch' statement body must have at least one 'case' or 'default' block",
            ));
        }
        crate::fallthrough::expand(&mut cases, &self.toks[..self.pos])?;
        for case in &cases {
            for p in case.patterns.iter().skip(1) {
                if let Some(var) = binds_otherwise(&case.patterns[0], p) {
                    let (this, that) = if var { ("var", "let") } else { ("let", "var") };
                    return Err(Diagnostic::error(
                        p.span,
                        format!("'{this}' pattern binding must match previous '{that}' pattern binding"),
                    ));
                }
            }
        }
        // `case .a(let x) where x > 1, .b(let x) where x > 5:` is two cases.
        if all_tests.iter().any(|t| !t.is_empty()) {
            let whole = std::mem::take(&mut cases);
            for (mut case, tests) in whole.into_iter().zip(all_tests) {
                let mut from = 0;
                for (to, test) in tests {
                    let patterns = case.patterns.drain(..to - from).collect();
                    cases.push(SwitchCase { patterns, guard: Some(test), body: case.body.clone(), span: case.span });
                    from = to;
                }
                cases.push(case);
            }
        }
        Ok(Stmt { kind: StmtKind::Switch { subject, cases }, span: start.to(self.prev_span()) })
    }

    /// Parses a pattern. `bind` is `Some(mutable)` inside `let`/`var`,
    /// where bare identifiers introduce new variables.
    fn pattern(&mut self, bind: Option<bool>) -> Result<Pattern> {
        let start = self.span();
        let is = |p: &Self, word: &str| matches!(p.peek(), Tok::Ident(n) if n == word);
        if is(self, "is") {
            self.bump();
            let sub = Box::new(Pattern { kind: PatternKind::Wildcard, span: start });
            let kind = PatternKind::Cast(sub, self.type_ref()?, [Type::Unknown; 2]);
            return Ok(Pattern { kind, span: start.to(self.prev_span()) });
        }
        let mut p = self.uncast_pattern(bind)?;
        while is(self, "as") {
            self.bump();
            let kind = PatternKind::Cast(Box::new(p), self.type_ref()?, [Type::Unknown; 2]);
            p = Pattern { kind, span: start.to(self.prev_span()) };
        }
        Ok(p)
    }

    /// Without the `as T` that can follow.
    fn uncast_pattern(&mut self, bind: Option<bool>) -> Result<Pattern> {
        let start = self.span();
        let kind = match self.peek().clone() {
            Tok::Underscore => {
                self.bump();
                PatternKind::Wildcard
            }
            Tok::Let | Tok::Var if bind.is_none() => {
                let mutable = self.bump().tok == Tok::Var;
                return self.pattern(Some(mutable));
            }
            // `(p, q)`: a tuple pattern; `(p)` is just `p`.
            Tok::LParen if self.paren_pattern() => {
                self.bump();
                let mut elems = Vec::new();
                while *self.peek() != Tok::RParen {
                    elems.push(self.pattern(bind)?);
                    if !self.eat(&Tok::Comma) {
                        break;
                    }
                }
                self.expect(&Tok::RParen, "to end tuple pattern")?;
                if elems.len() == 1 {
                    let mut p = elems.pop().unwrap();
                    p.span = start.to(self.prev_span());
                    return Ok(p);
                }
                PatternKind::Tuple(elems)
            }
            Tok::Dot => {
                self.bump();
                let (case, _) = self.ident("enum case name")?;
                let subpatterns = self.subpatterns(bind)?;
                PatternKind::EnumCase { type_name: None, case, subpatterns, resolved: None }
            }
            // `Tree<Int>.leaf(let x)` is `.leaf(let x) as Tree<Int>`.
            Tok::Ident(n)
                if n.starts_with(|c: char| c.is_ascii_uppercase())
                    && *self.peek_at(1) == Tok::Lt
                    && let Some(t) = self.type_before_case() =>
            {
                self.bump();
                let at = self.span();
                let (case, _) = self.ident("enum case name")?;
                let subpatterns = self.subpatterns(bind)?;
                let kind = PatternKind::EnumCase { type_name: None, case, subpatterns, resolved: None };
                let inner = Pattern { kind, span: at.to(self.prev_span()) };
                PatternKind::Cast(Box::new(inner), t, [Type::Unknown; 2])
            }
            Tok::Ident(n)
                if n.starts_with(|c: char| c.is_ascii_uppercase())
                    && *self.peek_at(1) == Tok::Dot
                    && matches!(self.peek_at(2), Tok::Ident(_)) =>
            {
                self.bump();
                self.bump();
                // `Outer.Inner.case`
                let mut n = n;
                while let (Tok::Ident(m), Tok::Dot, Tok::Ident(_)) =
                    (self.peek().clone(), self.peek_at(1), self.peek_at(2))
                {
                    if !m.starts_with(|c: char| c.is_ascii_uppercase()) {
                        break;
                    }
                    n = format!("{n}.{m}");
                    self.bump();
                    self.bump();
                }
                let n = self.plain_type(n).0;
                let (case, _) = self.ident("enum case name")?;
                let subpatterns = self.subpatterns(bind)?;
                PatternKind::EnumCase { type_name: Some(n), case, subpatterns, resolved: None }
            }
            Tok::Ident(n) if bind.is_some() => {
                self.bump();
                PatternKind::Bind { name: n, mutable: bind.unwrap(), ty: Type::Unknown }
            }
            Tok::HalfOpen | Tok::Closed => {
                let inclusive = self.bump().tok == Tok::Closed;
                let lo = Expr::no_bound(start.start);
                PatternKind::Range { lo, hi: self.binary(PREC_RANGE + 1)?, inclusive }
            }
            _ => {
                let outer = std::mem::replace(&mut self.in_pattern, true);
                let lo = self.binary(PREC_RANGE + 1);
                self.in_pattern = outer;
                let lo = lo?;
                if *self.peek() == Tok::Closed && self.ends_range() {
                    let end = self.bump().span.end;
                    PatternKind::Range { lo, hi: Expr::no_bound(end), inclusive: true }
                } else if matches!(self.peek(), Tok::HalfOpen | Tok::Closed) {
                    let inclusive = self.bump().tok == Tok::Closed;
                    let hi = self.binary(PREC_RANGE + 1)?;
                    PatternKind::Range { lo, hi, inclusive }
                } else {
                    PatternKind::Expr(lo)
                }
            }
        };
        let mut p = Pattern { kind, span: start.to(self.prev_span()) };
        // `let x?` matches a non-nil optional.
        while matches!(
            p.kind,
            PatternKind::Wildcard
                | PatternKind::Bind { .. }
                | PatternKind::EnumCase { .. }
                | PatternKind::Tuple(_)
                | PatternKind::Expr(_)
                | PatternKind::Cast(..)
        ) && matches!(self.peek(), Tok::Question | Tok::QuestionQuestion)
            && !self.tok().space_before
        {
            let levels = if self.bump().tok == Tok::QuestionQuestion { 2 } else { 1 };
            for _ in 0..levels {
                p = Pattern { span: start.to(self.prev_span()), kind: PatternKind::OptionalSome(Box::new(p)) };
            }
        }
        Ok(p)
    }

    /// The generic type here, if a case of it follows.
    fn type_before_case(&mut self) -> Option<TypeRef> {
        let start = self.pos;
        if self.toks[start + 1].space_before {
            return None;
        }
        if let Ok(t) = self.type_ref()
            && *self.peek() == Tok::Dot
            && matches!(self.peek_at(1), Tok::Ident(_))
        {
            return Some(t);
        }
        self.pos = start;
        None
    }

    /// Whether the `(` here starts a tuple pattern rather than a
    /// parenthesized expression: it holds a top-level comma, `_`, `let`
    /// or `var`.
    fn paren_pattern(&self) -> bool {
        let mut depth = 0;
        let mut k = self.pos;
        while k < self.toks.len() {
            match &self.toks[k].tok {
                Tok::LParen | Tok::LBracket | Tok::LBrace => depth += 1,
                Tok::RParen | Tok::RBracket | Tok::RBrace => {
                    depth -= 1;
                    if depth == 0 {
                        // `()`
                        return k == self.pos + 1;
                    }
                }
                Tok::Comma if depth == 1 => return true,
                Tok::Underscore | Tok::Let | Tok::Var if depth == 1 => return true,
                Tok::Eof => return false,
                Tok::Colon if depth <= 1 => return false,
                _ => {}
            }
            k += 1;
        }
        false
    }

    fn subpatterns(&mut self, bind: Option<bool>) -> Result<Vec<(Option<String>, Pattern)>> {
        let mut subs = Vec::new();
        if *self.peek() != Tok::LParen || self.tok().newline_before {
            return Ok(subs);
        }
        self.bump();
        while *self.peek() != Tok::RParen {
            let label = match (self.peek().clone(), self.peek_at(1)) {
                (Tok::Ident(l), Tok::Colon) => {
                    self.bump();
                    self.bump();
                    Some(l)
                }
                (t, Tok::Colon) if keyword_label(&t).is_some() => {
                    self.bump();
                    self.bump();
                    keyword_label(&t)
                }
                _ => None,
            };
            subs.push((label, self.pattern(bind)?));
            if !self.eat(&Tok::Comma) {
                break;
            }
        }
        self.expect(&Tok::RParen, "to end pattern")?;
        Ok(subs)
    }

    fn struct_decl(&mut self) -> Result<StructDecl> {
        self.expect(&Tok::Struct, "")?;
        let (name, name_span) = self.ident("struct name")?;
        let name = format!("{}{name}", self.nest_prefix);
        let mut generics = self.generic_params()?;
        let mut conforms = Vec::new();
        let mut noncopyable = false;
        if self.eat(&Tok::Colon) {
            loop {
                if *self.peek() == Tok::Tilde {
                    let t = self.bump();
                    let (p, span) = self.ident("protocol name")?;
                    if p != "Copyable" {
                        return Err(Diagnostic::error(
                            t.span.to(span),
                            format!("'~{p}' is not supported; only '~Copyable' is"),
                        ));
                    }
                    noncopyable = true;
                } else {
                    self.conformance(&mut conforms)?;
                }
                if !self.eat(&Tok::Comma) {
                    break;
                }
            }
        }
        self.type_where(&mut generics)?;
        self.note_unchecked(&name);
        self.alias_owner = Some((name.clone(), !generics.is_empty()));
        self.saw_discard = false;
        self.saw_replaced_self = false;
        let mut body = self.type_body(Kind::Struct)?;
        let deinit = body.methods.iter().position(|m| m.kind == FuncKind::Deinit);
        if let Some(i) = deinit
            && !noncopyable
        {
            return Err(Diagnostic::error(
                body.methods[i].name_span,
                format!("deinitializer cannot be declared in struct '{name}' that conforms to 'Copyable'"),
            ));
        }
        // An initializer that replaces `self` does the same for the object
        // it started with.
        let replaced = std::mem::take(&mut self.saw_replaced_self) && noncopyable && deinit.is_some();
        if std::mem::take(&mut self.saw_discard) || replaced {
            // `discard self` sets a hidden flag that the deinitializer
            // checks first.
            let Some(i) = deinit else {
                return Err(Diagnostic::error(name_span, format!("'discard' requires a deinitializer in '{name}'")));
            };
            let span = body.methods[i].span;
            body.fields.push(FieldDecl {
                mutable: true,
                ownership: Ownership::Strong,
                name: DISCARDED.into(),
                name_span: span,
                ty: Some(TypeRef { kind: TypeRefKind::Name("Bool".into()), span }),
                default: Some(Expr::new(ExprKind::Bool(false), span)),
                span,
            });
            let flag =
                Expr::new(ExprKind::Member(Box::new(Expr::new(ExprKind::SelfRef, span)), DISCARDED.into(), span), span);
            let not = Expr::new(ExprKind::Unary(UnOp::Not, Box::new(flag)), span);
            let old = std::mem::take(&mut body.methods[i].body.stmts);
            body.methods[i].body.stmts = vec![Stmt {
                kind: StmtKind::If { conds: vec![Cond::Expr(not)], then: Block { stmts: old }, els: None },
                span,
            }];
        }
        if noncopyable {
            if let Some((p, span)) = conforms.first() {
                return Err(Diagnostic::error(
                    *span,
                    format!("noncopyable struct '{name}' cannot conform to '{p}' yet"),
                ));
            }
            if !body.methods.iter().any(|m| m.kind == FuncKind::Init) {
                body.methods.push(memberwise_init(&body.fields, name_span));
            }
        }
        Ok(StructDecl {
            is_class: false,
            noncopyable,
            is_actor: false,
            superclass: None,
            superclass_args: Vec::new(),
            conforms,
            name,
            name_span,
            generics,
            fields: body.fields,
            methods: body.methods,
            statics: body.statics,
        })
    }

    /// `A, B & C`
    fn name_list(&mut self) -> Result<Vec<(String, Span)>> {
        let mut out = Vec::new();
        loop {
            self.conformance(&mut out)?;
            if !self.eat(&Tok::Comma) {
                return Ok(out);
            }
        }
    }

    /// Adds `A` or `A & B` to `out`.
    fn conformance(&mut self, out: &mut Vec<(String, Span)>) -> Result<()> {
        loop {
            let (name, span) = self.protocol_name()?;
            match self.several(&name, span, &mut Vec::new(), "")? {
                None => out.push((name, span)),
                Some(all) => {
                    let new: Vec<_> = all.into_iter().filter(|(p, _)| !out.iter().any(|(q, _)| q == p)).collect();
                    out.extend(new);
                }
            }
            if !(self.eat(&Tok::Amp) || self.eat(&Tok::Op(BinOp::BitAnd))) {
                return Ok(());
            }
        }
    }

    /// A protocol in a conformance list: `@unchecked Sendable` is
    /// `Sendable`, noted in `unchecked`. (`@retroactive` says that the type
    /// and the protocol are another module's, which changes nothing.)
    fn protocol_name(&mut self) -> Result<(String, Span)> {
        if matches!(self.peek(), Tok::Ident(a) if a == "@unchecked")
            && matches!(self.peek_at(1), Tok::Ident(p) if p == "Sendable")
        {
            self.bump();
            self.unchecked = true;
        }
        if matches!(self.peek(), Tok::Ident(a) if a == "@retroactive") {
            self.bump();
        }
        let (written, span) = self.ident("protocol name")?;
        Ok((self.unaliased(written), span))
    }

    /// The protocol or class that `written` stands for, or an alias for
    /// several (`typealias Shown = CustomStringConvertible`).
    fn unaliased(&self, written: String) -> String {
        let (name, alias) = self.plain_type(written.clone());
        let known = !alias || self.type_macros.get(&name).is_some_and(|m| m.several);
        if known { name } else { written }
    }

    /// Records that type `name` was declared `@unchecked Sendable`, if
    /// its conformance list said so.
    fn note_unchecked(&mut self, name: &str) {
        if std::mem::take(&mut self.unchecked) {
            let span = self.prev_span();
            self.unchecked_sendable.push((name.to_string(), span));
        }
    }

    fn extension_decl(&mut self) -> Result<ExtensionDecl> {
        self.bump(); // extension
        let start = self.span();
        let mut arguments = None;
        let (mut target, mut target_span);
        if *self.peek() == Tok::LBracket {
            // `extension [Int]`, `extension [String: Int]`
            let t = self.type_ref()?;
            target_span = t.span;
            let (name, args) = match t.kind {
                TypeRefKind::Array(e) => ("Array", vec![*e]),
                TypeRefKind::Dict(k, v) => ("Dictionary", vec![*k, *v]),
                TypeRefKind::Optional(w, _) => ("Optional", vec![*w]),
                _ => unreachable!(),
            };
            target = name.to_string();
            arguments = Some((args, target_span));
        } else {
            (target, target_span) = self.ident("type name")?;
        }
        // `extension Outer.Inner`
        while *self.peek() == Tok::Dot && matches!(self.peek_at(1), Tok::Ident(_)) {
            self.bump();
            let (m, span) = self.ident("type name")?;
            target = format!("{target}.{m}");
            target_span = target_span.to(span);
        }
        if *self.peek() == Tok::Lt {
            self.bump();
            let mut args = vec![self.type_ref()?];
            while self.eat(&Tok::Comma) {
                args.push(self.type_ref()?);
            }
            self.close_angle()?;
            arguments = Some((args, start.to(self.prev_span())));
        }
        while *self.peek() == Tok::Question {
            // `extension Int?`
            let kind = match arguments {
                Some((args, _)) => TypeRefKind::Generic(target, args),
                None => TypeRefKind::Name(target),
            };
            let wrapped = TypeRef { kind, span: start.to(self.prev_span()) };
            self.bump();
            target_span = start;
            target = "Optional".into();
            arguments = Some((vec![wrapped], start.to(self.prev_span())));
        }
        let conforms = if self.eat(&Tok::Colon) { self.name_list()? } else { Vec::new() };
        self.note_unchecked(&target);
        if *self.peek() == Tok::Where && conforms.len() == 1 && conforms[0].0 == "Copyable" {
            // Conditional `Copyable` conformance.
            self.bump();
            let mut params = Vec::new();
            loop {
                let (p, span) = self.ident("generic parameter name")?;
                self.expect(&Tok::Colon, "after the generic parameter")?;
                let (c, cspan) = self.ident("protocol name")?;
                if c != "Copyable" {
                    return Err(Diagnostic::error(
                        cspan,
                        "a conditional 'Copyable' conformance may only require 'Copyable'",
                    ));
                }
                params.push((p, span));
                if !self.eat(&Tok::Comma) {
                    break;
                }
            }
            self.expect(&Tok::LBrace, "to start the extension body")?;
            if *self.peek() != Tok::RBrace {
                return Err(Diagnostic::error(
                    self.span(),
                    "members in a conditional 'Copyable' extension are not supported yet",
                ));
            }
            self.bump();
            return Ok(ExtensionDecl {
                target,
                target_span,
                conforms,
                copyable_where: Some(params),
                requires: Vec::new(),
                arguments: None,
                fields: Vec::new(),
                methods: Vec::new(),
                statics: Vec::new(),
            });
        }
        let requires = self.where_clause(&mut [], true)?;
        self.alias_owner = Some((target.clone(), false));
        let body = self.type_body(Kind::Extension)?;
        Ok(ExtensionDecl {
            target,
            target_span,
            conforms,
            copyable_where: None,
            requires,
            arguments,
            fields: body.fields,
            methods: body.methods,
            statics: body.statics,
        })
    }

    fn protocol_decl(&mut self) -> Result<ProtocolDecl> {
        self.bump(); // protocol
        let (name, name_span) = self.ident("protocol name")?;
        let mut primary: Vec<(String, Span)> = Vec::new();
        if self.eat(&Tok::Lt) {
            loop {
                let (n, span) = self.ident("primary associated type name")?;
                if primary.iter().any(|(p, _)| *p == n) {
                    return Err(Diagnostic::error(span, format!("duplicate primary associated type name '{n}'")));
                }
                primary.push((n, span));
                if !self.eat(&Tok::Comma) {
                    break;
                }
            }
            self.expect(&Tok::Gt, "to complete primary associated type list")?;
        }
        let mut parents = if self.eat(&Tok::Colon) { self.name_list()? } else { Vec::new() };
        let mut wheres = Vec::new();
        for r in self.where_clause(&mut [], true)? {
            match r {
                // `where Self: P` is the same as inheriting from `P`.
                Requirement { name, member: None, kind: RequirementKind::Conforms(ps), .. } if name == "Self" => {
                    parents.extend(ps)
                }
                r => wheres.push(r),
            }
        }
        // What an actor has takes `await` from elsewhere.
        let mut of_actors = false;
        for i in 0..parents.len() {
            if parents[i].0 == "class" {
                if i > 0 {
                    let message = match parents[0].0 == "AnyObject" {
                        true => "redundant 'class' requirement",
                        false => "'class' must come first in the requirement list",
                    };
                    return Err(Diagnostic::error(parents[i].1, message));
                }
                parents[i].0 = "AnyObject".into();
            }
            if parents[i].0 == "Actor" && !self.declares_actor_protocol() {
                of_actors = true;
                parents[i].0 = "AnyObject".into();
            }
        }
        self.expect(&Tok::LBrace, "to start protocol body")?;
        let mut funcs = Vec::new();
        let mut props = Vec::new();
        let mut assoc = Vec::new();
        loop {
            if self.eat(&Tok::Semi) {
                continue;
            }
            if self.eat(&Tok::RBrace) {
                break;
            }
            if matches!(self.peek(), Tok::Ident(n) if n == "associatedtype") {
                self.bump();
                let (aname, aspan) = self.ident("associated type name")?;
                let mut same = Vec::new();
                let mut constraints = Vec::new();
                if self.eat(&Tok::Colon) {
                    constraints = self.constraints(&aname, &mut same)?;
                    while self.eat(&Tok::Comma) {
                        constraints.extend(self.constraints(&aname, &mut same)?);
                    }
                }
                wheres.extend(same.into_iter().filter_map(|r| r.on("Self", aspan)));
                let default = if self.eat(&Tok::Assign) { Some(self.type_ref()?) } else { None };
                let own = self.where_clause(&mut [], true)?;
                if let Some(r) = own.iter().find(|r| r.name == "Self" && r.member.is_none()) {
                    return Err(Diagnostic::error(
                        r.span,
                        "constraint with subject type of 'Self' is not supported; consider adding requirement to protocol inheritance clause instead",
                    ));
                }
                wheres.extend(own);
                assoc.push(AssocType { name: aname, span: aspan, constraints, default });
                self.end_of_stmt()?;
                continue;
            }
            if matches!(self.peek(), Tok::Ident(n) if n == "typealias") {
                let start = self.bump().span;
                let (alias, name_span) = self.ident("type alias name")?;
                let mut generics = self.generic_params()?;
                if *self.peek() != Tok::Assign {
                    let message = "type alias is missing an assigned type; use 'associatedtype' to define an associated type requirement";
                    return Err(Diagnostic::error(name_span, message));
                }
                self.bump();
                let ty = self.type_ref()?;
                self.where_clause(&mut generics, false)?;
                let span = start.to(self.prev_span());
                if generics.is_empty() {
                    self.nested_aliases.push(Item::TypeAlias { name: format!("{name}.{alias}"), name_span, ty, span });
                }
                self.end_of_stmt()?;
                continue;
            }
            let isolated = of_actors && self.nonisolated_modifier().is_none();
            let start = self.span();
            let is_static = matches!(self.peek(), Tok::Ident(n) if n == "static");
            if is_static {
                self.bump();
            }
            let mutating = self.eat(&Tok::Mutating);
            match self.peek().clone() {
                Tok::Func => {
                    self.bump();
                    let (fname, fspan) = self.function_name()?;
                    let mut generics = self.generic_params()?;
                    let mut params = self.params()?;
                    operator_labels(&fname, &mut params)?;
                    let is_async = self.eat_word("async") || isolated && !is_static;
                    let throws = self.throws_clause()?;
                    let ret = if self.eat(&Tok::Arrow) { Some(self.type_ref()?) } else { None };
                    let requires = self.where_clause(&mut generics, true)?;
                    if let Some(r) = requires.first() {
                        let message = "requirements on associated types in protocol methods are not supported yet";
                        return Err(Diagnostic::error(r.span, message));
                    }
                    own_generics(&mut generics, &mut params);
                    if let Some(d) = params.iter().find_map(|p| p.default.as_ref()) {
                        return Err(Diagnostic::error(d.span, "default argument not permitted in a protocol method"));
                    }
                    if *self.peek() == Tok::LBrace {
                        return Err(Diagnostic::error(self.span(), "protocol methods must not have bodies"));
                    }
                    funcs.push(FuncDecl {
                        body_end: None,
                        is_override: false,
                        consuming: false,
                        throws,
                        extern_c: None,
                        is_async,
                        mutating,
                        kind: if is_static { FuncKind::Static } else { FuncKind::Normal },
                        symbol: String::new(),
                        name: fname,
                        name_span: fspan,
                        generics,
                        requires: Vec::new(),
                        params,
                        ret,
                        body: Block::default(),
                        span: start.to(self.prev_span()),
                    });
                }
                Tok::Init if !is_static => {
                    let ispan = self.bump().span;
                    let forced = *self.peek() == Tok::Bang;
                    if self.eat(&Tok::Question) || self.eat(&Tok::Bang) {
                        // Every type that conforms has the function that
                        // stands for calls of `init?`.
                        let params = self.params()?;
                        let is_async = self.eat_word("async");
                        let throws = self.throws_clause()?;
                        let end = self.prev_span();
                        let mut made = failable_factory(&params, throws.as_ref(), forced, is_async, &[], ispan, end)?;
                        made.body = Block::default();
                        funcs.push(made);
                        self.end_of_stmt()?;
                        continue;
                    }
                    let params = self.params()?;
                    let is_async = self.eat_word("async");
                    let throws = self.throws_clause()?;
                    funcs.push(FuncDecl {
                        body_end: None,
                        is_override: false,
                        consuming: false,
                        throws,
                        extern_c: None,
                        is_async,
                        mutating: true,
                        kind: FuncKind::Init,
                        symbol: String::new(),
                        name: "init".into(),
                        name_span: ispan,
                        generics: Vec::new(),
                        requires: Vec::new(),
                        params,
                        ret: None,
                        body: Block::default(),
                        span: start.to(self.prev_span()),
                    });
                }
                Tok::Var => {
                    self.bump();
                    let (pname, pspan) = self.ident("property name")?;
                    self.expect(&Tok::Colon, "after property name")?;
                    let ty = self.type_ref()?;
                    let (settable, sets_elsewhere, mut effects) = self.required_accessors(pspan, "property")?;
                    effects.is_async |= isolated && !is_static;
                    if effects.any() {
                        let (kind, body) = (FuncKind::Getter, Block::default());
                        let mut f = self.accessor(&pname, pspan, Some(ty), Vec::new(), body, kind, is_static, start);
                        effects.put(&mut f);
                        funcs.push(f);
                        self.end_of_stmt()?;
                        continue;
                    }
                    props.push(PropReq { name: pname, name_span: pspan, ty, settable, sets_elsewhere, is_static });
                }
                Tok::Ident(n) if n == "subscript" && matches!(self.peek_at(1), Tok::LParen | Tok::Lt) => {
                    let span = self.bump().span;
                    let mut generics = self.generic_params()?;
                    let mut params = self.index_params()?;
                    if let Some(p) = params.iter().find(|p| p.default.is_some()) {
                        let message = "default argument not permitted in a protocol subscript";
                        return Err(Diagnostic::error(p.span, message));
                    }
                    self.expect(&Tok::Arrow, "after subscript parameters")?;
                    let ty = self.type_ref()?;
                    let requires = self.where_clause(&mut generics, true)?;
                    let (settable, sets_elsewhere, effects) = self.required_accessors(span, "subscript")?;
                    let plain =
                        !is_static && generics.is_empty() && !params.iter().any(|p| p.variadic) && !effects.any();
                    let name = "subscript";
                    let from = funcs.len();
                    let (kind, body) = (FuncKind::Getter, Block::default());
                    funcs.push(self.accessor(name, span, Some(ty.clone()), params.clone(), body, kind, false, start));
                    effects.put(funcs.last_mut().unwrap());
                    if settable {
                        params.push(new_value("newValue".into(), ty, span));
                        let (kind, body) = (FuncKind::Setter, Block::default());
                        funcs.push(self.accessor(name, span, None, params, body, kind, false, start));
                        funcs.last_mut().unwrap().mutating &= !sets_elsewhere;
                    }
                    for f in &mut funcs[from..] {
                        if !plain {
                            subscript_function(f, is_static, false, &generics);
                        }
                        f.requires.clone_from(&requires);
                    }
                }
                Tok::Let => {
                    return Err(Diagnostic::error(
                        self.span(),
                        "protocols cannot require properties to be immutable; declare read-only properties by using 'var' with a '{ get }' specifier",
                    ));
                }
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!("expected a requirement in protocol body, found {}", other.describe()),
                    ));
                }
            }
            self.end_of_stmt()?;
        }
        let results = funcs.iter().filter_map(|f| f.ret.as_ref()).chain(props.iter().map(|p| &p.ty));
        if let Some(t) = results.into_iter().find(|t| matches!(t.kind, TypeRefKind::Opaque(..))) {
            let message = "'some' type cannot be the return type of a protocol requirement; did you mean to add an associated type?";
            return Err(Diagnostic::error(t.span, message));
        }
        Ok(ProtocolDecl { name, name_span, parents, funcs, props, assoc, primary, wheres })
    }

    /// Whether the program has a protocol named `Actor`, as `_Concurrency`.
    fn declares_actor_protocol(&self) -> bool {
        self.toks.windows(2).any(|w| word_of(&w[0]) == "protocol" && word_of(&w[1]) == "Actor")
    }

    /// `{ get }` or `{ get set }` after a requirement declared at `at`:
    /// whether it can be set, and by a `nonmutating` setter.
    fn required_accessors(&mut self, at: Span, what: &str) -> Result<(bool, bool, Effects)> {
        self.expect(&Tok::LBrace, &format!("for {what} requirement ('{{ get }}' or '{{ get set }}')"))?;
        let (mut settable, mut elsewhere) = (false, false);
        let mut gettable = false;
        let mut effects = Effects::default();
        let mut set_at = at;
        loop {
            if *self.peek() == Tok::Mutating && matches!(self.peek_at(1), Tok::Ident(w) if w == "get" || w == "set") {
                self.bump();
                effects.mutating |= matches!(self.peek(), Tok::Ident(w) if w == "get");
            }
            let Tok::Ident(w) = self.peek().clone() else { break };
            match w.as_str() {
                "get" => {
                    gettable = true;
                    self.bump();
                    effects.is_async = self.eat_word("async");
                    effects.throws = self.throws_clause()?;
                    self.eat(&Tok::Semi);
                    continue;
                }
                "set" => (settable, set_at) = (true, self.span()),
                "nonmutating" if matches!(self.peek_at(1), Tok::Ident(w) if w == "set") => elsewhere = true,
                _ => {
                    return Err(Diagnostic::error(self.span(), "expected 'get' or 'set' in property requirement"));
                }
            }
            self.bump();
            self.eat(&Tok::Semi);
        }
        self.expect(&Tok::RBrace, "to end property requirement")?;
        if gettable {
            if settable {
                effects.beside_setter(set_at, what)?;
            }
            return Ok((settable, elsewhere, effects));
        }
        let message = match (settable, what) {
            (true, "subscript") => "subscript with a setter must also have a getter",
            (true, _) => "variable with a setter must also have a getter",
            (false, "subscript") => "subscript in protocol must have explicit { get } or { get set } specifier",
            (false, _) => "property in protocol must have explicit { get } or { get set } specifier",
        };
        Err(Diagnostic::error(at, message))
    }

    /// The parameters of a subscript, which have no argument label unless
    /// one is written: `subscript(row r: Int)`.
    fn index_params(&mut self) -> Result<Vec<Param>> {
        let from = self.pos;
        let mut params = self.params()?;
        let mut after_variadic = false;
        for p in &mut params {
            let at = self.toks[from..self.pos].iter().position(|t| t.span.start == p.span.start);
            let single = at.is_none_or(|i| self.toks[from + i + 1].tok == Tok::Colon);
            if single {
                p.label = None;
            }
            if p.inout {
                return Err(Diagnostic::error(p.span, "this subscript parameter is not supported yet"));
            }
            if p.label.is_none() && after_variadic {
                let message = "a parameter following a variadic parameter requires a label";
                return Err(Diagnostic::error(p.span, message));
            }
            after_variadic = p.variadic;
        }
        Ok(params)
    }

    /// The `where` of a generic type.
    fn type_where(&mut self, generics: &mut [GenericParam]) -> Result<()> {
        if *self.peek() == Tok::Where && generics.is_empty() {
            let message = "'where' clause cannot be applied to a non-generic top-level declaration";
            return Err(Diagnostic::error(self.span(), message));
        }
        self.where_clause(generics, false).map(|_| ())
    }

    fn class_decl(&mut self) -> Result<StructDecl> {
        let is_final = matches!(self.peek(), Tok::Ident(n) if n == "final");
        if is_final {
            self.bump();
        }
        let is_actor = matches!(self.peek(), Tok::Ident(n) if n == "actor");
        self.bump(); // class / actor
        let (name, name_span) = self.ident("class name")?;
        let name = format!("{}{name}", self.nest_prefix);
        let mut generics = self.generic_params()?;
        // `class C: Base, P`: the type checker tells a superclass from a protocol.
        let mut superclass_args = Vec::new();
        let mut conforms = Vec::new();
        if self.eat(&Tok::Colon) {
            self.conformance(&mut conforms)?;
            if conforms.len() == 1 && self.eat(&Tok::Lt) {
                superclass_args.push(self.type_ref()?);
                while self.eat(&Tok::Comma) {
                    superclass_args.push(self.type_ref()?);
                }
                self.close_angle()?;
            }
            if self.eat(&Tok::Comma) {
                conforms.extend(self.name_list()?);
            }
        }
        let superclass = if conforms.is_empty() { None } else { Some(conforms.remove(0)) };
        self.type_where(&mut generics)?;
        self.note_unchecked(&name);
        if is_final {
            self.final_classes.push((name.clone(), name_span));
        }
        self.alias_owner = Some((name.clone(), !generics.is_empty()));
        let body = self.type_body(Kind::Class)?;
        Ok(StructDecl {
            noncopyable: false,
            is_actor,
            is_class: true,
            superclass,
            superclass_args,
            conforms,
            name,
            name_span,
            generics,
            fields: body.fields,
            methods: body.methods,
            statics: body.statics,
        })
    }

    fn params(&mut self) -> Result<Vec<Param>> {
        self.expect(&Tok::LParen, "to start parameter list")?;
        let mut params = Vec::new();
        while *self.peek() != Tok::RParen {
            let pstart = self.span();
            // `label name: T`, `_ name: T`, or `name: T`
            let first = match self.peek().clone() {
                Tok::Underscore => {
                    self.bump();
                    None
                }
                Tok::Ident(n) if !n.starts_with('@') => {
                    self.bump();
                    Some(n)
                }
                // Keywords work as argument labels: `in xs: [T]`.
                t if matches!(self.peek_at(1), Tok::Ident(_)) && keyword_label(&t).is_some() => {
                    self.bump();
                    keyword_label(&t)
                }
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!("expected parameter name, found {}", other.describe()),
                    ));
                }
            };
            let (label, name) = if let Tok::Ident(n) = self.peek().clone()
                && !n.starts_with('@')
            {
                self.bump();
                (first, n)
            } else if first.is_none() && *self.peek() != Tok::Colon {
                return Err(Diagnostic::error(self.span(), "expected parameter name after '_'"));
            } else if first.is_none() || self.eat(&Tok::Underscore) {
                // `_: T` and `label _: T`: nothing in the body names it.
                (first, format!("$unused{}", params.len()))
            } else {
                (first.clone(), first.unwrap())
            };
            self.expect(&Tok::Colon, "after parameter name")?;
            let inout = matches!(self.peek(), Tok::Ident(n) if n == "inout");
            if inout {
                self.bump();
                self.no_escaping_inout()?;
            }
            let mut convention = ParamConvention::Default;
            if matches!(self.peek(), Tok::Ident(n) if n == "isolated")
                && matches!(self.peek_at(1), Tok::Ident(_) | Tok::LParen | Tok::LBracket)
            {
                return Err(Diagnostic::error(self.span(), "'isolated' parameters are not supported yet"));
            }
            if let Tok::Ident(n) = self.peek()
                && ["borrowing", "consuming", "__shared", "__owned"].contains(&n.as_str())
                && !inout
            {
                let borrows = n == "borrowing" || n == "__shared";
                convention = if borrows { ParamConvention::Borrowing } else { ParamConvention::Consuming };
                self.bump();
            }
            // `@escaping`: the closure may outlive the call.
            let marked = |name: &str| {
                let attributes = (0..).map_while(|i| match self.peek_at(i) {
                    Tok::Ident(a) if a.starts_with('@') => Some(a),
                    _ => None,
                });
                attributes.into_iter().any(|a| a == name)
            };
            let (escaping, autoclosure) = (marked("@escaping"), marked("@autoclosure"));
            if escaping && inout {
                return Err(Diagnostic::error(self.span(), "inout expression is implicitly escaping"));
            }
            let mut ty = self.type_ref()?;
            if convention == ParamConvention::Consuming && matches!(ty.kind, TypeRefKind::Func(..)) && !escaping {
                return Err(Diagnostic::error(
                    pstart.to(ty.span),
                    "'consuming' cannot be applied to nonescaping closure",
                ));
            }
            let mut span = pstart.to(ty.span);
            // `xs: Int...`: an array of the arguments.
            let variadic = *self.peek() == Tok::Closed;
            if variadic {
                let end = self.bump().span;
                if inout || autoclosure {
                    let word = if inout { "'inout'" } else { "'@autoclosure'" };
                    let message = format!("{word} must not be used on variadic parameters");
                    return Err(Diagnostic::error(pstart.to(end), message));
                }
                if *self.peek() == Tok::Assign {
                    return Err(Diagnostic::error(self.span(), "variadic parameter cannot have a default value"));
                }
                span = pstart.to(end);
                let tspan = ty.span.to(end);
                ty = TypeRef { kind: TypeRefKind::Array(Box::new(ty)), span: tspan };
            }
            let mut default = if self.eat(&Tok::Assign) { Some(bare_closure(self.expr()?)) } else { None };
            if autoclosure {
                default = default.map(Closure::delaying);
            }
            // Where a variadic parameter's arguments end shows by the next label.
            if label.is_none() && params.last().is_some_and(|p: &Param| p.variadic) {
                return Err(Diagnostic::error(pstart, "a parameter following a variadic parameter requires a label"));
            }
            params.push(Param { label, name, span, ty, default, inout, convention, escaping, variadic, autoclosure });
            if !self.eat(&Tok::Comma) {
                break;
            }
        }
        self.expect(&Tok::RParen, "to end parameter list")?;
        Ok(params)
    }

    /// Refuses `inout @escaping T`, after the `inout`.
    fn no_escaping_inout(&self) -> Result<()> {
        if matches!(self.peek(), Tok::Ident(n) if n == "@escaping") {
            return Err(Diagnostic::error(self.span(), "inout expression is implicitly escaping"));
        }
        Ok(())
    }

    /// The type of a closure's parameter: `T` or `inout T`.
    fn parameter_type(&mut self) -> Result<TypeRef> {
        let start = self.span();
        if !self.eat_word("inout") {
            return self.type_ref();
        }
        self.no_escaping_inout()?;
        let t = self.type_ref()?;
        let span = start.to(t.span);
        Ok(TypeRef { kind: TypeRefKind::Generic(INOUT.into(), vec![t]), span })
    }

    /// Whether the `await` at hand is used as a plain name (`await = 1`,
    /// `f(await)`), not as the operator.
    fn await_is_name(&self) -> bool {
        let next = self.peek_at(1);
        self.toks[(self.pos + 1).min(self.toks.len() - 1)].newline_before
            || matches!(
                next,
                Tok::Assign | Tok::RParen | Tok::Comma | Tok::Colon | Tok::Dot | Tok::RBracket | Tok::RBrace | Tok::Eof
            )
    }

    /// Skips the contextual keyword `word` if it is next.
    fn eat_word(&mut self, word: &str) -> bool {
        let found = matches!(self.peek(), Tok::Ident(n) if n == word);
        if found {
            self.bump();
        }
        found
    }

    /// `throws`, `throws(E)` or nothing.
    fn throws_clause(&mut self) -> Result<Option<Option<TypeRef>>> {
        match self.peek() {
            Tok::Ident(n) if n == "throws" => {
                self.bump();
                if *self.peek() == Tok::LParen && !self.tok().space_before {
                    self.bump();
                    let t = self.type_ref()?;
                    self.expect(&Tok::RParen, "after thrown error type")?;
                    return Ok(Some(Some(t)));
                }
                Ok(Some(None))
            }
            // `rethrows`: marked with the error type name `rethrows` (see
            // `sema::RETHROWS`).
            Tok::Ident(n) if n == "rethrows" => {
                let span = self.bump().span;
                Ok(Some(Some(TypeRef { kind: TypeRefKind::Name("rethrows".into()), span })))
            }
            _ => Ok(None),
        }
    }

    fn function_name(&mut self) -> Result<(String, Span)> {
        if let Tok::Custom(fix, op) = self.peek() {
            let name = fix.function(op);
            return Ok((name, self.bump().span));
        }
        self.ident("function name")
    }

    fn func(&mut self, mutating: bool, member: bool) -> Result<FuncDecl> {
        let start = self.expect(&Tok::Func, "")?;
        // `static func == (lhs: T, rhs: T) -> Bool` defines an operator.
        let (name, name_span) = self.function_name()?;
        let mut generics = self.generic_params()?;
        let mut params = self.params()?;
        operator_labels(&name, &mut params)?;
        own_generics(&mut generics, &mut params);
        let is_async = self.eat_word("async");
        let throws = self.throws_clause()?;
        let ret = if self.eat(&Tok::Arrow) { Some(self.type_ref()?) } else { None };
        let requires = self.where_clause(&mut generics, member)?;
        let mut extern_c = self.pending_extern.take();
        if extern_c.as_deref() == Some(SILGEN) && *self.peek() == Tok::LBrace {
            extern_c = None;
        }
        if extern_c.as_deref().is_some_and(|c| c != SILGEN) && operators::is_operator(&name) {
            return Err(Diagnostic::error(name_span, "'@_extern(c)' operators are not supported yet"));
        }
        let body = if let Some(conv) = &extern_c {
            if *self.peek() == Tok::LBrace {
                return Err(Diagnostic::error(
                    self.span(),
                    format!("an '@_extern({conv})' function cannot have a body"),
                ));
            }
            Block { stmts: Vec::new() }
        } else {
            let outer = std::mem::replace(&mut self.in_mutating, mutating);
            let body = self.func_body_block();
            self.in_mutating = outer;
            body?
        };
        Ok(FuncDecl {
            body_end: None,
            is_override: false,
            consuming: false,
            throws,
            extern_c,
            is_async,
            mutating,
            kind: FuncKind::Normal,
            symbol: String::new(),
            name,
            name_span,
            generics,
            requires,
            params,
            ret,
            body,
            span: start.to(self.prev_span()),
        })
    }

    /// `<T, U: P & Q>` after a declaration's name, if present.
    fn generic_params(&mut self) -> Result<Vec<GenericParam>> {
        let mut out = Vec::new();
        if !self.eat(&Tok::Lt) {
            return Ok(out);
        }
        loop {
            let (name, span) = self.ident("generic parameter name")?;
            let mut constraints = Vec::new();
            let mut assoc_reqs = Vec::new();
            let mut noncopyable = false;
            if self.eat(&Tok::Colon) {
                // `T: ~Copyable`, `T: P & ~Copyable`
                loop {
                    if *self.peek() == Tok::Tilde {
                        let t = self.bump();
                        let (p, pspan) = self.ident("protocol name")?;
                        if p != "Copyable" {
                            return Err(Diagnostic::error(
                                t.span.to(pspan),
                                format!("'~{p}' is not supported; only '~Copyable' is"),
                            ));
                        }
                        noncopyable = true;
                    } else {
                        constraints.extend(self.constraint("", &mut assoc_reqs)?);
                    }
                    if !(self.eat(&Tok::Amp) || self.eat(&Tok::Op(BinOp::BitAnd))) {
                        break;
                    }
                }
            }
            out.push(GenericParam { name, span, constraints, assoc_reqs, noncopyable });
            if !self.eat(&Tok::Comma) {
                break;
            }
        }
        self.expect(&Tok::Gt, "to end generic parameter list")?;
        Ok(out)
    }

    /// `P & Q & R`
    fn protocol_list(&mut self) -> Result<(Names, Vec<AssocReq>)> {
        let mut same = Vec::new();
        let out = self.constraints("", &mut same)?;
        match same.iter().find(|r| matches!(r, AssocReq::Inherits(..))) {
            Some(AssocReq::Inherits(_, span, t)) => {
                let TypeRefKind::Generic(name, _) = &t.kind else { unreachable!() };
                let message = format!("'{name}<...>' is not supported as a constraint here yet");
                Err(Diagnostic::error(*span, message))
            }
            _ => Ok((out, same)),
        }
    }

    /// `P & Q<Int>`: what `subject` (an associated type, or empty for the
    /// type itself) conforms to. What `Q`'s primary associated types are
    /// goes to `same`.
    fn constraints(&mut self, subject: &str, same: &mut Vec<AssocReq>) -> Result<Vec<(String, Span)>> {
        let mut out = self.constraint(subject, same)?;
        // `A & B` lexes `&` as the bitwise operator.
        while self.eat(&Tok::Amp) || self.eat(&Tok::Op(BinOp::BitAnd)) {
            out.extend(self.constraint(subject, same)?);
        }
        Ok(out)
    }

    /// The protocols that the alias `name` stands for, if it is one for several.
    fn several(
        &mut self,
        name: &str,
        span: Span,
        same: &mut Vec<AssocReq>,
        subject: &str,
    ) -> Result<Option<Vec<(String, Span)>>> {
        let macros = self.type_macros.clone();
        let Some(m) = macros.get(name).filter(|m| m.several) else { return Ok(None) };
        let all = self.inside(name, m, span, |p| p.constraints(subject, same))?;
        Ok(Some(all.into_iter().map(|(p, _)| (p, span)).collect()))
    }

    /// `P` or `P<Int>`.
    fn constraint(&mut self, subject: &str, same: &mut Vec<AssocReq>) -> Result<Vec<(String, Span)>> {
        let (name, span) = self.ident("protocol name")?;
        let name = self.unaliased(name);
        if let Some(all) = self.several(&name, span, same, subject)? {
            return Ok(all);
        }
        if *self.peek() != Tok::Lt {
            return Ok(vec![(name, span)]);
        }
        let at = self.bump().span;
        let mut args = vec![self.type_ref()?];
        while self.eat(&Tok::Comma) {
            args.push(self.type_ref()?);
        }
        self.close_angle()?;
        let Some(primary) = self.primaries.get(&name) else {
            // A generic class.
            let t = TypeRef { kind: TypeRefKind::Generic(name, args), span: span.to(self.prev_span()) };
            same.push(AssocReq::Inherits(subject.to_string(), span, t));
            return Ok(Vec::new());
        };
        if primary.is_empty() {
            let message = format!("protocol '{name}' does not have primary associated types that can be constrained");
            return Err(Diagnostic::error(span, message));
        }
        if primary.len() != args.len() {
            let how = if args.len() > primary.len() { "many" } else { "few" };
            return Err(Diagnostic::error(
                span,
                format!(
                    "protocol type '{name}' specialized with too {how} type arguments (got {}, but expected {})",
                    args.len(),
                    primary.len()
                ),
            ));
        }
        for (p, t) in primary.iter().zip(args) {
            if p == "Failure" && ASYNC_PROTOCOLS.contains(&&*name) {
                continue;
            }
            let path = if subject.is_empty() { p.clone() } else { format!("{subject}.{p}") };
            same.push(AssocReq::Same(path, at, t));
        }
        Ok(vec![(name, span)])
    }

    /// `where T: P, U: Q & R`, adding the requirements to `generics`. In a
    /// `member`, or an extension, there can be some on the type's own
    /// parameters, too, which are returned.
    fn where_clause(&mut self, generics: &mut [GenericParam], member: bool) -> Result<Vec<Requirement>> {
        let mut others = Vec::new();
        if !self.eat(&Tok::Where) {
            return Ok(others);
        }
        loop {
            let (name, span) = self.ident("generic parameter name")?;
            // `C.Item: P` / `C.Item == T` constrain an associated type.
            let mut assoc: Option<(String, Span)> = None;
            while self.eat(&Tok::Dot) {
                let (m, mspan) = self.ident("associated type name")?;
                assoc = Some(match assoc {
                    Some((path, first)) => (format!("{path}.{m}"), first),
                    None => (m, mspan),
                });
            }
            let Some(g) = generics.iter_mut().find(|g| g.name == name) else {
                if !member {
                    return Err(Diagnostic::error(span, format!("cannot find type '{name}' in scope")));
                }
                let kind = if self.eat(&Tok::EqEq) {
                    RequirementKind::Same(self.type_ref()?)
                } else {
                    self.expect(&Tok::Colon, "in 'where' requirement")?;
                    let mut same = Vec::new();
                    let of = assoc.as_ref().map_or("", |a| a.0.as_str());
                    let all = self.constraints(of, &mut same)?;
                    others.extend(same.into_iter().filter_map(|r| r.on(&name, span)));
                    RequirementKind::Conforms(all)
                };
                others.push(Requirement { name, span, member: assoc, kind });
                if !self.eat(&Tok::Comma) {
                    return Ok(others);
                }
                continue;
            };
            match assoc {
                None if self.eat(&Tok::EqEq) => {
                    let t = self.type_ref()?;
                    g.assoc_reqs.push(AssocReq::Same(String::new(), span, t));
                }
                None => {
                    self.expect(&Tok::Colon, "in 'where' requirement")?;
                    let all = self.constraints("", &mut g.assoc_reqs)?;
                    g.constraints.extend(all);
                }
                Some((m, mspan)) => {
                    if self.eat(&Tok::EqEq) {
                        let t = self.type_ref()?;
                        g.assoc_reqs.push(AssocReq::Same(m, mspan, t));
                    } else {
                        self.expect(&Tok::Colon, "in 'where' requirement")?;
                        let protos = self.constraints(&m, &mut g.assoc_reqs)?;
                        g.assoc_reqs.push(AssocReq::Conforms(m, mspan, protos));
                    }
                }
            }
            if !self.eat(&Tok::Comma) {
                return Ok(others);
            }
        }
    }

    fn block(&mut self) -> Result<Block> {
        self.expect(&Tok::LBrace, "to start block")?;
        self.trailing(true, Self::block_rest)
    }

    /// Statements up to and including the closing `}`.
    fn block_rest(&mut self) -> Result<Block> {
        let mut stmts = Vec::new();
        loop {
            match self.peek() {
                Tok::RBrace => {
                    let end = self.bump().span;
                    self.ends_with(&stmts, end);
                    return Ok(Block { stmts });
                }
                Tok::Eof => {
                    return Err(Diagnostic::error(self.span(), "expected '}' at end of block"));
                }
                Tok::Semi => {
                    self.bump();
                }
                _ => {
                    stmts.push(self.stmt()?);
                    stmts.append(&mut self.after);
                }
            }
        }
    }

    /// `catch`, `catch let e`, `catch let e as E`, `catch is E`,
    /// `catch E.case(let x)`, each with an optional `where` guard.
    /// `catch A, B { ... }`: a clause for each pattern, with the same body.
    fn catch_clause(&mut self, out: &mut Vec<CatchClause>) -> Result<()> {
        let start = self.bump().span;
        let mut heads = vec![self.caught()?];
        while self.eat(&Tok::Comma) {
            heads.push(self.caught()?);
        }
        let body = self.block()?;
        let span = start.to(self.prev_span());
        out.extend(heads.into_iter().map(|(ty, pattern, guard)| CatchClause {
            ty,
            pattern,
            guard,
            body: body.clone(),
            span,
            cast: None,
        }));
        Ok(())
    }

    fn caught(&mut self) -> Result<(Option<TypeRef>, Option<Pattern>, Option<Expr>)> {
        let mut ty = None;
        let mut pattern = None;
        if !matches!(self.peek(), Tok::LBrace | Tok::Where) {
            if matches!(self.peek(), Tok::Ident(n) if n == "is") {
                self.bump();
                ty = Some(self.type_ref()?);
            } else {
                let mut p = self.trailing(false, |p| p.pattern(None))?;
                if let PatternKind::Cast(sub, t, _) = p.kind {
                    ty = Some(t);
                    p = *sub;
                } else if let PatternKind::EnumCase { type_name: Some(t), .. } = &p.kind {
                    // `catch let E.case(x)`
                    ty = Some(TypeRef { kind: TypeRefKind::Name(t.clone()), span: p.span });
                }
                pattern = Some(p);
            }
        }
        let guard = if self.eat(&Tok::Where) { Some(self.trailing(false, Self::expr)?) } else { None };
        Ok((ty, pattern, guard))
    }

    /// At `convenience`: whether it marks an initializer.
    fn convenience_ahead(&self) -> bool {
        let mut i = 1;
        while matches!(self.peek_at(i), Tok::Ident(n) if n == "override" || n == "required") {
            i += 1;
        }
        *self.peek_at(i) == Tok::Init
    }

    /// Notes where the block `stmts` ends.
    fn ends_with(&mut self, stmts: &[Stmt], end: Span) {
        if let [_, .., last] = stmts {
            self.block_ends.insert(last.span.start, end);
        }
    }

    /// Whether a line starts with an expression, which belongs to a `return`
    /// on the line before.
    fn at_value(&self) -> bool {
        match self.peek() {
            Tok::Ident(n) if self.quoted(0) => !n.is_empty(),
            Tok::Ident(n) => {
                let word = n.as_str();
                let starts = ["defer", "do", "throw", "fallthrough", "class", "actor", "protocol", "extension"];
                let starts = starts.contains(&word) || ["typealias", "import", "static", "async"].contains(&word);
                !starts && !word.starts_with(['#', '@']) && *self.peek_at(1) != Tok::Colon
            }
            Tok::Int(_) | Tok::Float(_) | Tok::Str(_) | Tok::True | Tok::False | Tok::Nil | Tok::SelfKw => true,
            Tok::LParen | Tok::LBracket | Tok::Dot | Tok::Minus | Tok::Bang | Tok::Tilde => true,
            _ => false,
        }
    }

    /// At an `if` or `switch`, where an expression goes.
    fn at_branches(&self) -> bool {
        matches!(self.peek(), Tok::If | Tok::Switch)
    }

    /// An `if` or `switch` used as an expression: a statement whose branches
    /// do with their values what `make` says.
    fn branches(&mut self, make: &mut dyn FnMut(Expr) -> StmtKind) -> Result<Stmt> {
        let mut s = self.branch_stmt()?;
        use_branch_values(&mut s, make);
        Ok(s)
    }

    /// An `if` or `switch` whose branches all have values. `as T` after it
    /// applies to each of them.
    fn branch_stmt(&mut self) -> Result<Stmt> {
        let word = if *self.peek() == Tok::If { "if" } else { "switch" };
        let start = self.span();
        let mut s = if word == "if" { self.if_stmt()? } else { self.switch_stmt()? };
        check_branches(&s, &self.block_ends)?;
        while matches!(self.peek(), Tok::Ident(n) if n == "as")
            && !self.tok().newline_before
            && !matches!(self.peek_at(1), Tok::Question | Tok::Bang)
        {
            self.bump();
            let ty = self.type_ref()?;
            use_branch_values(&mut s, &mut |e| {
                let span = e.span;
                let cast =
                    ExprKind::Cast { value: Box::new(e), kind: CastKind::As, ty: ty.clone(), target: Type::Unknown };
                StmtKind::Expr(Expr::new(cast, span))
            });
        }
        let t = self.tok();
        if !t.newline_before
            && !matches!(t.tok, Tok::RBrace | Tok::Semi | Tok::Comma | Tok::Case | Tok::Default | Tok::Eof)
        {
            return Err(misplaced_branches(word, start));
        }
        Ok(s)
    }

    /// `let name: ty = if ...`: a variable without a value, and then the
    /// statement whose branches each give it one.
    fn branches_var(&mut self, mutable: bool, name: String, name_span: Span, ty: Option<TypeRef>) -> Result<Stmt> {
        let from = self.pos;
        let mut s = self.branch_stmt()?;
        self.branch_vars.push(name_span.start);
        // Inside, the name may mean something else: then the value goes
        // through a variable with another name.
        let hidden = self.toks[from..self.pos].iter().any(|t| matches!(&t.tok, Tok::Ident(n) if *n == name));
        let first = if hidden { format!("$branches_{name}") } else { name.clone() };
        use_branch_values(&mut s, &mut |value| {
            let target = Expr::new(ExprKind::Name(first.clone()), name_span);
            StmtKind::Assign { target, op: AssignOp::Assign, value }
        });
        self.after.push(s);
        let var = |mutable, name, ty, init| Stmt {
            kind: StmtKind::VarDecl { mutable, name, name_span, ty, init, resolved: Type::Unknown },
            span: name_span,
        };
        if hidden {
            let value = Expr::new(ExprKind::Name(first.clone()), name_span);
            self.after.push(var(mutable, name, None, Some(value)));
            return Ok(var(false, first, ty, None));
        }
        Ok(var(mutable, name, ty, None))
    }

    fn stmt(&mut self) -> Result<Stmt> {
        if self.at_wrapper() {
            self.wrapped(false, false)?;
        }
        let start = self.span();
        let at_top = std::mem::take(&mut self.at_top);
        if !at_top && matches!(self.peek(), Tok::Ident(n) if n == "lazy") && *self.peek_at(1) == Tok::Var {
            self.lazy_variable()?;
        }
        if let Some((modify, _)) = self.yielding
            && matches!(self.peek(), Tok::Ident(n) if n == "yield")
        {
            return self.yield_stmt(modify);
        }
        if *self.peek() == Tok::Func && !matches!(self.peek_at(1), Tok::Ident(n) if crate::local_types::is_local(n)) {
            let f = self.func(false, false)?;
            return Ok(Stmt { kind: StmtKind::LocalFunc(Box::new(f)), span: start.to(self.prev_span()) });
        }
        let next = usize::from(matches!(self.peek(), Tok::Ident(n) if n == "final" || n == "indirect"));
        let keyword = match self.peek_at(next) {
            Tok::Struct | Tok::Enum | Tok::Func => true,
            Tok::Ident(n) => ["class", "actor", "protocol", "typealias"].contains(&n.as_str()),
            _ => false,
        };
        if keyword && matches!(self.peek_at(next + 1), Tok::Ident(n) if n.contains(crate::modules::MARK)) {
            self.local_type()?;
            // (The block still counts it.)
            let kind = StmtKind::Block(Block { stmts: Vec::new() });
            let span = start.to(self.prev_span());
            self.end_of_stmt()?;
            return Ok(Stmt { kind, span });
        }
        if matches!(self.peek(), Tok::Ident(n) if n == "extension") && matches!(self.peek_at(1), Tok::Ident(_)) {
            return Err(Diagnostic::error(start, "declaration is only valid at file scope"));
        }
        // `async let x = f()`: a `let` whose value a task works out
        // (`sema::concurrency::async_let`).
        if matches!(self.peek(), Tok::Ident(n) if n == "async") && *self.peek_at(1) == Tok::Let {
            self.bump();
            let mut s = self.stmt()?;
            if let StmtKind::VarDecl { init: Some(init), name_span, .. } = &mut s.kind {
                self.async_lets.push(name_span.start);
                let span = init.span;
                let e = std::mem::replace(init, Expr::new(ExprKind::Nil, span));
                *init = Expr::new(ExprKind::Await(Box::new(e)), span);
            }
            return Ok(s);
        }
        if matches!(self.peek(), Tok::Ident(n) if n == "discard") && *self.peek_at(1) == Tok::SelfKw {
            self.bump();
            self.bump();
            let span = start.to(self.prev_span());
            self.saw_discard = true;
            // Becomes `self.<flag> = true` (see `struct_decl`).
            let flag =
                Expr::new(ExprKind::Member(Box::new(Expr::new(ExprKind::SelfRef, span)), DISCARDED.into(), span), span);
            let value = Expr::new(ExprKind::Bool(true), span);
            return Ok(Stmt { kind: StmtKind::Assign { target: flag, op: AssignOp::Assign, value }, span });
        }
        if *self.peek() == Tok::SelfKw
            && (*self.peek_at(1) == Tok::Assign
                || (*self.peek_at(1) == Tok::Dot && matches!(self.peek_at(2), Tok::Init)))
        {
            self.saw_replaced_self = true;
        }
        if let Tok::Ident(label) = self.peek().clone()
            && *self.peek_at(1) == Tok::Colon
        {
            let is_loop = matches!(self.peek_at(2), Tok::While | Tok::For | Tok::Repeat);
            let ok = is_loop
                || matches!(self.peek_at(2), Tok::Switch | Tok::If)
                || matches!(self.peek_at(2), Tok::Ident(n) if n == "do");
            if !ok {
                return Err(Diagnostic::error(
                    start,
                    "labels are only valid on loops, 'if', 'switch' and 'do' statements",
                ));
            }
            if self.labels.iter().any(|(l, _)| *l == label) {
                return Err(Diagnostic::error(
                    start,
                    format!("label '{label}' cannot be reused on an inner statement"),
                ));
            }
            self.bump();
            self.bump();
            self.labels.push((label.clone(), is_loop));
            let body = self.stmt();
            self.labels.pop();
            let mut body = body?;
            let span = start.to(self.prev_span());
            // A `for await` loop is a block around a `while`: the label goes on the loop.
            if let StmtKind::Block(b) = &mut body.kind
                && let [Stmt { kind: StmtKind::VarDecl { name, .. }, .. }, lp] = b.stmts.as_mut_slice()
                && name.starts_with("$asyncIterator")
            {
                let inner = std::mem::replace(lp, Stmt { kind: StmtKind::Break(None), span });
                *lp = Stmt { kind: StmtKind::Labeled { label, body: Box::new(inner) }, span };
                return Ok(body);
            }
            return Ok(Stmt { kind: StmtKind::Labeled { label, body: Box::new(body) }, span });
        }
        let async_let = self.pos > 0
            && matches!(&self.toks[self.pos - 1].tok, Tok::Ident(n) if n == "async")
            && *self.peek() == Tok::Let;
        let from = self.pos - usize::from(async_let);
        let mut vars = None;
        let kind = match self.peek().clone() {
            Tok::Let | Tok::Var if *self.peek_at(1) == Tok::LParen => {
                let mutable = self.bump().tok == Tok::Var;
                vars = Some(self.span().start);
                let mut inner = Vec::new();
                let names = self.tuple_names(mutable, &mut inner)?;
                // `let (a, b): (Int, String) = e` checks `e` against the type.
                let ty = if self.eat(&Tok::Colon) { Some(self.type_ref()?) } else { None };
                // Without a value, each is a variable of its own.
                if let (Some(TypeRef { kind: TypeRefKind::Tuple(types), .. }), false) =
                    (&ty, *self.peek() == Tok::Assign)
                    && types.len() == names.len()
                    && inner.is_empty()
                {
                    let mut all = Vec::new();
                    for (name, (_, ty)) in names.into_iter().zip(types) {
                        let Some((name, name_span)) = name else { continue };
                        let (ty, resolved) = (Some(ty.clone()), Type::Unknown);
                        let kind = StmtKind::VarDecl { mutable, name, name_span, ty, init: None, resolved };
                        all.push(Stmt { kind, span: name_span });
                    }
                    self.end_of_stmt()?;
                    if all.is_empty() {
                        return Ok(Stmt { kind: StmtKind::Block(Block { stmts: all }), span: self.prev_span() });
                    }
                    let first = all.remove(0);
                    self.after.append(&mut all);
                    return Ok(first);
                }
                self.expect(&Tok::Assign, "after tuple pattern")?;
                let mut init = self.expr()?;
                if let Some(ty) = ty {
                    let span = init.span;
                    init = Expr::new(
                        ExprKind::Cast { value: Box::new(init), kind: CastKind::As, ty, target: Type::Unknown },
                        span,
                    );
                }
                self.after.append(&mut inner);
                StmtKind::TupleDecl { mutable, names, init, types: Vec::new() }
            }
            Tok::Let | Tok::Var => {
                let mutable = self.bump().tok == Tok::Var;
                if *self.peek() == Tok::Underscore {
                    // `let _: T = e` checks `e` against the type and drops it.
                    vars = Some(self.bump().span.start);
                    let ty = if self.eat(&Tok::Colon) { Some(self.type_ref()?) } else { None };
                    self.expect(&Tok::Assign, "after '_'")?;
                    let mut value = self.expr()?;
                    let span = value.span;
                    if let Some(ty) = ty {
                        let kind = CastKind::As;
                        value =
                            Expr::new(ExprKind::Cast { value: Box::new(value), kind, ty, target: Type::Unknown }, span);
                    }
                    StmtKind::Block(Block { stmts: vec![Stmt { kind: StmtKind::Expr(value), span }] })
                } else {
                    let (name, name_span) = self.ident("variable name")?;
                    let ty = self.var_type()?;
                    if mutable
                        && *self.peek() == Tok::LBrace
                        && !self.observed()
                        && let Some(ty) = ty
                    {
                        return self.computed_local(name, name_span, ty);
                    }
                    let assigned = self.eat(&Tok::Assign);
                    if assigned && self.at_branches() {
                        let mut s = self.branches_var(mutable, name, name_span, ty)?;
                        s.span = start.to(self.prev_span());
                        self.vars_from = Some((from, name_span.start));
                        self.end_of_stmt()?;
                        return Ok(s);
                    }
                    let mut init = if assigned { Some(self.expr()?) } else { None };
                    if let (None, Some(e)) = (&ty, &mut init) {
                        crate::closure_types::infer(e);
                    }
                    let (ty, init) = Self::opaque_value(ty, init);
                    if ty.is_none() && init.is_none() {
                        return Err(Diagnostic::error(name_span, "type annotation missing in pattern"));
                    }
                    vars = Some(name_span.start);
                    if *self.peek() == Tok::LBrace && self.observed() {
                        if !mutable {
                            return Err(Diagnostic::error(self.span(), LET_OBSERVED));
                        }
                        let Some(value) = &init else {
                            let message = "non-member observing properties require an initializer";
                            return Err(Diagnostic::error(name_span, message));
                        };
                        if self.same_access.last().is_some_and(|s| s.1 == name_span.start) {
                            return Err(several_computed(start));
                        }
                        let Some(ty) = ty.or_else(|| self.value_type(value)) else {
                            let message = "a variable with observers needs a type annotation here";
                            return Err(Diagnostic::error(name_span, message));
                        };
                        let span = start.to(self.prev_span());
                        self.make_accessors(&name, name_span, Owner::Scope)?;
                        if at_top {
                            let mut body = std::mem::take(&mut self.observed_globals);
                            self.computed(&mut body, name.clone(), name_span, ty.clone(), true, Vec::new())?;
                            self.observed_globals = body;
                            if *self.peek() == Tok::Comma {
                                return Err(several_computed(name_span));
                            }
                            self.end_of_stmt()?;
                        } else {
                            let getter = self.computed_local(name.clone(), name_span, ty.clone())?;
                            self.after.push(getter);
                        }
                        let (name, ty) = (format!("${name}"), Some(ty));
                        let kind = StmtKind::VarDecl { mutable, name, name_span, ty, init, resolved: Type::Unknown };
                        return Ok(Stmt { kind, span });
                    }
                    StmtKind::VarDecl { mutable, name, name_span, ty, init, resolved: Type::Unknown }
                }
            }
            Tok::If => return self.if_stmt(),
            Tok::Switch => return self.switch_stmt(),
            Tok::Guard => {
                self.bump();
                let conds = self.conds()?;
                self.expect(&Tok::Else, "after 'guard' condition")?;
                let els = self.block()?;
                StmtKind::Guard { conds, els }
            }
            Tok::Repeat => {
                self.bump();
                self.loop_depth += 1;
                let body = self.block()?;
                self.loop_depth -= 1;
                self.expect(&Tok::While, "after 'repeat' body")?;
                let cond = self.expr()?;
                StmtKind::RepeatWhile { body, cond }
            }
            Tok::While => {
                self.bump();
                let conds = self.conds()?;
                self.loop_depth += 1;
                let body = self.block()?;
                self.loop_depth -= 1;
                return Ok(Stmt { kind: StmtKind::While { conds, body }, span: start.to(self.prev_span()) });
            }
            Tok::For => {
                self.bump();
                // `for try await x in seq`: an async sequence.
                let try_span = self.span();
                let tried = matches!(self.peek(), Tok::Ident(n) if n == "try")
                    && matches!(self.peek_at(1), Tok::Ident(n) if n == "await");
                if tried {
                    self.bump();
                }
                let awaited = matches!(self.peek(), Tok::Ident(n) if n == "await")
                    && matches!(self.peek_at(1), Tok::Ident(_) | Tok::Underscore | Tok::LParen);
                if awaited {
                    self.bump();
                }
                // `for unsafe x in seq` (SE-0458): iterating uses unsafe
                // code. The sequence itself is checked as any expression.
                if matches!(self.peek(), Tok::Ident(n) if n == "unsafe")
                    && matches!(self.peek_at(1), Tok::Ident(_) | Tok::Underscore | Tok::LParen)
                    && *self.peek_at(1) != Tok::In
                {
                    self.bump();
                }
                let loop_var = |p: &mut Self| -> Result<Option<(String, Span)>> {
                    match p.peek().clone() {
                        Tok::Underscore => {
                            p.bump();
                            Ok(None)
                        }
                        Tok::Ident(n) => Ok(Some((n, p.bump().span))),
                        other => Err(Diagnostic::error(
                            p.span(),
                            format!("expected loop variable, found {}", other.describe()),
                        )),
                    }
                };
                let var_span = self.span();
                // `for case P in`, `for var x in`, `for x: T in` and nested
                // patterns: the body takes the element apart.
                let mut first = Vec::new();
                let mut written = None;
                let general = matches!(self.peek(), Tok::Case | Tok::Var | Tok::Let)
                    || *self.peek_at(1) == Tok::Colon
                    || *self.peek() == Tok::LParen && self.nested_loop_pattern();
                let (vars, tuple) = if general {
                    let name = format!("$element{}", var_span.start);
                    let element = || Expr::new(ExprKind::Name(name.clone()), var_span);
                    let filters = self.eat(&Tok::Case);
                    let bind = match self.peek() {
                        Tok::Let | Tok::Var if !filters => Some(self.bump().tok == Tok::Var),
                        _ => (!filters).then_some(false),
                    };
                    let mut pattern = self.pattern(bind)?;
                    let mut value = element();
                    if self.eat(&Tok::Colon) {
                        let ty = self.type_ref()?;
                        written = Some(ty.clone());
                        value = value.converted(ty);
                    }
                    let kind = match &mut pattern.kind {
                        PatternKind::Bind { name, mutable, .. } => StmtKind::VarDecl {
                            mutable: *mutable,
                            name: std::mem::take(name),
                            name_span: pattern.span,
                            ty: None,
                            init: Some(value),
                            resolved: Type::Unknown,
                        },
                        _ => {
                            let skip = Block { stmts: vec![Stmt { kind: StmtKind::Continue(None), span: var_span }] };
                            let conds = vec![Cond::Case { pattern: Box::new(pattern), value }];
                            StmtKind::Guard { conds, els: skip }
                        }
                    };
                    first.push(Stmt { kind, span: var_span });
                    (vec![Some((name, var_span))], false)
                } else if self.eat(&Tok::LParen) {
                    let mut vars = vec![loop_var(self)?];
                    while self.eat(&Tok::Comma) {
                        vars.push(loop_var(self)?);
                    }
                    self.expect(&Tok::RParen, "to end tuple pattern")?;
                    (vars, true)
                } else {
                    (vec![loop_var(self)?], false)
                };
                self.expect(&Tok::In, "after for-in pattern")?;
                let saved = std::mem::replace(&mut self.no_trailing, true);
                let lo = self.prefixed(|p| p.binary(PREC_RANGE + 1));
                self.no_trailing = saved;
                let mut lo = lo?;
                // The sequence was parsed tighter than `??`, comparisons and
                // ternaries, to find a range operator. Without one, the rest
                // of the expression follows: `for x in a ?? b`,
                // `for x in c ? a : b`.
                if !matches!(self.peek(), Tok::HalfOpen | Tok::Closed) {
                    lo = self.trailing(false, |p| p.binary_rest(lo, PREC_OR))?;
                }
                if *self.peek() == Tok::Question && self.tok().space_before {
                    self.bump();
                    let a = self.trailing(false, Self::expr)?;
                    self.expect(&Tok::Colon, "in ternary expression")?;
                    let b = self.trailing(false, Self::expr)?;
                    let span = lo.span.to(b.span);
                    lo = Expr::new(ExprKind::Ternary(Box::new(lo), Box::new(a), Box::new(b)), span);
                }
                let range = match self.peek() {
                    Tok::HalfOpen => Some(false),
                    Tok::Closed => Some(true),
                    _ => None,
                };
                let hi = match range {
                    Some(_) => {
                        if tuple {
                            return Err(Diagnostic::error(var_span, "a range's elements are integers, not tuples"));
                        }
                        let open = range == Some(true) && self.ends_range();
                        let at = self.bump().span;
                        // `for i in 1...`
                        Some(match open {
                            true => Expr::new(ExprKind::Int(i64::MAX as i128), at),
                            false => self.trailing(false, |p| p.binary(PREC_RANGE + 1))?,
                        })
                    }
                    None => None,
                };
                // `for x: Int64 in [1, 2]`: the literals have the type, too.
                let mut hi = hi;
                if let Some(t) = written {
                    let number = |e: &Expr| matches!(e.kind, ExprKind::Int(_) | ExprKind::Float(_));
                    if matches!(&lo.kind, ExprKind::ArrayLit(_)) && hi.is_none() {
                        let span = t.span;
                        lo = lo.converted(TypeRef { kind: TypeRefKind::Array(Box::new(t)), span });
                    } else if number(&lo)
                        && let Some(h) = hi.take_if(|h| number(h))
                    {
                        lo = lo.converted(t.clone());
                        hi = Some(h.converted(t));
                    }
                }
                let filter = if self.eat(&Tok::Where) { Some(self.trailing(false, Self::expr)?) } else { None };
                self.loop_depth += 1;
                let mut body = self.block()?;
                self.loop_depth -= 1;
                // `for x in r where c { ... }` runs the body only when `c` holds.
                if let Some(c) = filter {
                    let span = c.span;
                    let not = Expr::new(
                        ExprKind::Unary(UnOp::Not, Box::new(Expr::new(ExprKind::Paren(Box::new(c)), span))),
                        span,
                    );
                    let skip = Block { stmts: vec![Stmt { kind: StmtKind::Continue(None), span }] };
                    body.stmts.insert(
                        0,
                        Stmt { kind: StmtKind::If { conds: vec![Cond::Expr(not)], then: skip, els: None }, span },
                    );
                }
                let mut names = Vec::new();
                first.iter().for_each(|s| declared_names(s, &mut names));
                body.stmts = apart(body.stmts, &names);
                body.stmts.splice(0..0, first);
                if awaited {
                    return self.for_await(start, try_span, tried, vars, tuple, lo, body);
                }
                let kind = match (range, hi) {
                    (Some(inclusive), Some(hi)) => {
                        let var = vars.into_iter().next().unwrap().map(|v| v.0);
                        StmtKind::ForRange { var, var_span, lo, hi, inclusive, body }
                    }
                    _ => StmtKind::ForEach { vars, tuple, seq: lo, body, elem: Type::Unknown },
                };
                return Ok(Stmt { kind, span: start.to(self.prev_span()) });
            }
            Tok::Return => {
                let kw = self.bump().span;
                if self.in_defer {
                    return Err(Diagnostic::error(kw, "'return' cannot transfer control out of a defer statement"));
                }
                let t = self.tok();
                let ends = matches!(t.tok, Tok::RBrace | Tok::Semi | Tok::Eof) || t.newline_before && !self.at_value();
                let value = if self.at_branches() {
                    // On the next line, too.
                    return self.branches(&mut |e| StmtKind::Return(Some(e)));
                } else if ends {
                    None
                } else {
                    Some(self.expr()?)
                };
                StmtKind::Return(value)
            }
            Tok::Break | Tok::Continue => {
                let t = self.bump();
                let is_break = t.tok == Tok::Break;
                let label = match self.tok() {
                    Token { tok: Tok::Ident(l), newline_before: false, .. } => Some((l.clone(), self.bump().span)),
                    _ => None,
                };
                let out_of_defer = match &label {
                    Some((l, _)) => self.in_defer && !self.labels.iter().any(|(x, _)| x == l),
                    None => self.in_defer && self.loop_depth == 0 && (!is_break || self.switch_depth == 0),
                };
                if out_of_defer {
                    return Err(Diagnostic::error(
                        t.span,
                        format!("'{}' cannot transfer control out of a defer statement", t.tok.spelling()),
                    ));
                }
                if let Some((l, span)) = &label {
                    match self.labels.iter().find(|(x, _)| x == l) {
                        None => return Err(Diagnostic::error(*span, format!("cannot find label '{l}' in scope"))),
                        Some((_, false)) if !is_break => {
                            return Err(Diagnostic::error(
                                *span,
                                format!("'continue' label '{l}' does not refer to a loop"),
                            ));
                        }
                        _ => {}
                    }
                } else if self.loop_depth == 0 && (!is_break || self.switch_depth == 0) {
                    let mut d =
                        Diagnostic::error(t.span, format!("'{}' is only allowed inside a loop", t.tok.spelling()));
                    if is_break && !self.labels.is_empty() {
                        d = d.with_note("use a labeled 'break' to leave an 'if' or 'do' statement");
                    }
                    return Err(d);
                }
                let label = label.map(|l| l.0);
                if is_break { StmtKind::Break(label) } else { StmtKind::Continue(label) }
            }
            // A closure; the type checker rejects it unless it is a
            // single-expression body's value: `{ x in { x + 1 } }`.
            Tok::LBrace => StmtKind::Expr(self.expr()?),
            Tok::Ident(ref n) if n == "defer" && *self.peek_at(1) == Tok::LBrace => {
                self.bump();
                let saved = (self.loop_depth, self.switch_depth, std::mem::take(&mut self.labels), self.in_defer);
                (self.loop_depth, self.switch_depth, self.in_defer) = (0, 0, true);
                let b = self.block();
                (self.loop_depth, self.switch_depth, self.labels, self.in_defer) = saved;
                return Ok(Stmt { kind: StmtKind::Defer(b?), span: start.to(self.prev_span()) });
            }
            Tok::Ident(ref n)
                if n == "do"
                    && (*self.peek_at(1) == Tok::LBrace
                        || matches!(self.peek_at(1), Tok::Ident(n) if n == "throws")) =>
            {
                self.bump();
                let at = self.span();
                let throws = self.throws_clause()?.map(|t| t.unwrap_or_else(|| named_type("Error", at)));
                let b = self.block()?;
                let mut catches = Vec::new();
                while matches!(self.peek(), Tok::Ident(n) if n == "catch") {
                    self.catch_clause(&mut catches)?;
                }
                if catches.is_empty() {
                    if throws.is_some() {
                        return Err(Diagnostic::error(
                            at,
                            "a 'do' statement with a 'throws' clause must have at least one 'catch'",
                        ));
                    }
                    return Ok(Stmt { kind: StmtKind::Block(b), span: start.to(self.prev_span()) });
                }
                let kind = StmtKind::DoCatch { throws, body: b, catches, error_var: String::new() };
                return Ok(Stmt { kind, span: start.to(self.prev_span()) });
            }
            Tok::Ident(ref n) if n == "throw" => {
                self.bump();
                let e = self.expr()?;
                StmtKind::Throw(e)
            }
            Tok::LParen if *self.peek_at(1) == Tok::RParen && self.eat_unit() => {
                StmtKind::Block(Block { stmts: Vec::new() })
            }
            Tok::Underscore if *self.peek_at(1) == Tok::Assign => {
                self.bump();
                self.bump();
                if self.eat_unit() {
                    self.end_of_stmt()?;
                    return Ok(Stmt {
                        kind: StmtKind::Block(Block { stmts: Vec::new() }),
                        span: start.to(self.prev_span()),
                    });
                }
                let mut e = self.expr()?;
                let span = e.span;
                // (`{ ... }` alone is no statement.)
                if matches!(e.kind, ExprKind::Closure(_)) {
                    e = Expr::new(ExprKind::Paren(Box::new(e)), span);
                }
                // In a block: it is no value of the body it is alone in.
                StmtKind::Block(Block { stmts: vec![Stmt { kind: StmtKind::Expr(e), span }] })
            }
            _ => {
                let from = self.pos;
                let seen = (self.used_params, self.unsafe_spans.len(), self.after.len());
                let marked = self.unsafe_keyword();
                let e = match self.expr() {
                    Ok(e) => e,
                    Err(d) => {
                        let Some(question) = self.assigned_branch.take() else { return Err(d) };
                        self.used_params = seen.0;
                        self.unsafe_spans.truncate(seen.1);
                        self.after.truncate(seen.2);
                        self.assigned_branches(from, question, d)?;
                        return self.stmt();
                    }
                };
                let marked = marked.then(|| self.unsafe_spans.len() - 1);
                let op = self.assign_op();
                match op {
                    Some(op) => {
                        self.bump();
                        if op == AssignOp::Assign && self.at_branches() {
                            return self.branches(&mut |mut value| {
                                // `state = if busy { .busy } else { state }` is no mistake.
                                if matches!(value.kind, ExprKind::Name(_) | ExprKind::Member(..)) {
                                    let span = value.span;
                                    value = Expr::new(ExprKind::Paren(Box::new(value)), span);
                                }
                                StmtKind::Assign { target: e.clone(), op, value }
                            });
                        }
                        let value = self.expr()?;
                        // `unsafe` in front of an assignment covers both sides.
                        if let Some(i) = marked {
                            self.unsafe_spans[i] = self.unsafe_spans[i].to(value.span);
                        }
                        let (mut target, mut value) = (e, value);
                        crate::places::cover(&mut target, &mut value);
                        let mut stmts = crate::places::without_default(&mut target, op, &mut value);
                        let apart = if op == AssignOp::Assign { crate::places::apart(&target, &value) } else { None };
                        let kind = match apart {
                            Some(stmts) => StmtKind::Block(Block { stmts }),
                            None => StmtKind::Assign { target, op, value },
                        };
                        if stmts.is_empty() {
                            kind
                        } else {
                            stmts.push(Stmt { kind, span: start.to(self.prev_span()) });
                            StmtKind::Block(Block { stmts })
                        }
                    }
                    None => StmtKind::Expr(e),
                }
            }
        };
        let span = start.to(self.prev_span());
        self.vars_from = vars.map(|name| (from, name));
        self.end_of_stmt()?;
        Ok(Stmt { kind, span })
    }

    /// The assignment operator that comes next, if any.
    /// `c ? x += 1 : f()`, which starts at token `from`, as
    /// `if (c) { x += 1 } else { f() }`: puts those tokens in its place.
    fn assigned_branches(&mut self, from: usize, question: usize, error: Diagnostic) -> Result<()> {
        let (mut depth, mut inner) = (0, 0);
        let mut colon = None;
        for (k, t) in self.toks.iter().enumerate().skip(from) {
            match t.tok {
                Tok::LParen | Tok::LBracket | Tok::LBrace => depth += 1,
                Tok::RParen | Tok::RBracket | Tok::RBrace => depth -= 1,
                _ => {}
            }
            if depth < 0 || k == question && depth != 0 {
                break;
            }
            if k > question && depth == 0 {
                match t.tok {
                    Tok::Question if t.space_before => inner += 1,
                    Tok::Colon if inner > 0 => inner -= 1,
                    Tok::Colon => {
                        colon = Some(k);
                        break;
                    }
                    _ => {}
                }
            }
        }
        let Some(colon) = colon else { return Err(error) };
        let seen = (self.used_params, self.unsafe_spans.len(), self.after.len());
        self.pos = colon + 1;
        self.expr()?;
        self.used_params = seen.0;
        self.unsafe_spans.truncate(seen.1);
        self.after.truncate(seen.2);
        let at = self.toks[question].span;
        let mut new = wrappers::quote("if (", at);
        new[0].newline_before = self.toks[from].newline_before;
        new.extend_from_slice(&self.toks[from..question]);
        new.extend(wrappers::quote(") {", at));
        new.extend_from_slice(&self.toks[question + 1..colon]);
        new.extend(wrappers::quote("} else {", at));
        new.extend_from_slice(&self.toks[colon + 1..self.pos]);
        new.extend(wrappers::quote("}", at));
        self.toks.splice(from..self.pos, new);
        self.pos = from;
        Ok(())
    }

    fn assign_op(&self) -> Option<AssignOp> {
        match self.peek() {
            Tok::Assign => Some(AssignOp::Assign),
            Tok::PlusEq => Some(AssignOp::Compound(BinOp::Add)),
            Tok::MinusEq => Some(AssignOp::Compound(BinOp::Sub)),
            Tok::StarEq => Some(AssignOp::Compound(BinOp::Mul)),
            Tok::SlashEq => Some(AssignOp::Compound(BinOp::Div)),
            Tok::PercentEq => Some(AssignOp::Compound(BinOp::Rem)),
            Tok::OpEq(op) => Some(AssignOp::Compound(*op)),
            _ => None,
        }
    }

    fn if_stmt(&mut self) -> Result<Stmt> {
        let start = self.expect(&Tok::If, "")?;
        let conds = self.conds()?;
        let then = self.block()?;
        let els = if self.eat(&Tok::Else) {
            if *self.peek() == Tok::If {
                let nested = self.if_stmt()?;
                Some(Block { stmts: vec![nested] })
            } else {
                Some(self.block()?)
            }
        } else {
            None
        };
        Ok(Stmt { kind: StmtKind::If { conds, then, els }, span: start.to(self.prev_span()) })
    }

    /// `try`/`await` in front of an operand parsed by `operand`, as in
    /// `for x in try items() { ... }`.
    /// Whether the next token is the contextual keyword `unsafe` (Swift
    /// 6.2) rather than a name: it is followed, on the same line, by the
    /// start of an expression.
    fn unsafe_keyword(&self) -> bool {
        if !matches!(self.peek(), Tok::Ident(n) if n == "unsafe") {
            return false;
        }
        let next = &self.toks[(self.pos + 1).min(self.toks.len() - 1)];
        !next.newline_before
            && (matches!(
                next.tok,
                Tok::Ident(_)
                    | Tok::Int(_)
                    | Tok::Float(_)
                    | Tok::Str(_)
                    | Tok::SelfKw
                    | Tok::True
                    | Tok::False
                    | Tok::Nil
            ) || (matches!(next.tok, Tok::LParen | Tok::LBracket | Tok::Amp) && next.space_before))
    }

    /// `unsafe e`: the expression is recorded and parsed as `e`.
    fn unsafe_expr(&mut self, inner: fn(&mut Self) -> Result<Expr>) -> Result<Expr> {
        let start = self.bump().span;
        let e = inner(self)?;
        self.unsafe_spans.push(start.to(e.span));
        Ok(e)
    }

    fn prefixed(&mut self, operand: fn(&mut Self) -> Result<Expr>) -> Result<Expr> {
        if self.unsafe_keyword() {
            let start = self.bump().span;
            let e = self.prefixed(operand)?;
            self.unsafe_spans.push(start.to(e.span));
            return Ok(e);
        }
        if matches!(self.peek(), Tok::Ident(n) if n == "await") && !self.await_is_name() {
            let start = self.bump().span;
            let inner = self.prefixed(operand)?;
            let span = start.to(inner.span);
            return Ok(Expr::new(ExprKind::Await(Box::new(inner)), span));
        }
        if matches!(self.peek(), Tok::Ident(n) if n == "try") {
            let start = self.bump().span;
            let kind = if self.tok().space_before {
                TryKind::Plain
            } else if self.eat(&Tok::Question) {
                TryKind::Optional
            } else if self.eat(&Tok::Bang) {
                TryKind::Forced
            } else {
                TryKind::Plain
            };
            let inner = self.prefixed(operand)?;
            let span = start.to(inner.span);
            return Ok(Expr::new(ExprKind::Try(kind, Box::new(inner)), span));
        }
        operand(self)
    }

    pub fn expr(&mut self) -> Result<Expr> {
        if self.unsafe_keyword() {
            // `unsafe` covers everything to its right.
            return self.unsafe_expr(Self::expr);
        }
        if matches!(self.peek(), Tok::Ident(n) if n == "await") && !self.await_is_name() {
            // `await` covers everything to its right.
            let start = self.bump().span;
            let inner = self.expr()?;
            let span = start.to(inner.span);
            return Ok(Expr::new(ExprKind::Await(Box::new(inner)), span));
        }
        if matches!(self.peek(), Tok::Ident(n) if n == "try") {
            // `try` covers everything to its right.
            let start = self.bump().span;
            let kind = if self.tok().space_before {
                TryKind::Plain
            } else if self.eat(&Tok::Question) {
                TryKind::Optional
            } else if self.eat(&Tok::Bang) {
                TryKind::Forced
            } else {
                TryKind::Plain
            };
            let inner = self.expr()?;
            let span = start.to(inner.span);
            return Ok(Expr::new(ExprKind::Try(kind, Box::new(inner)), span));
        }
        let start = self.ternary()?;
        self.loose(start, 0)
    }

    /// The operators after `lhs` that bind as loosely as the ternary one or
    /// assignment, from the level `min` on.
    fn loose(&mut self, mut lhs: Expr, min: u32) -> Result<Expr> {
        while let Tok::Custom(Fix::Infix, op) = self.peek() {
            let op = op.clone();
            let group = self.operators.group(&op);
            let level = self.operators.groups[group].level;
            if level < min {
                break;
            }
            self.bump();
            let mut rhs = self.ternary()?;
            let right = self.operators.groups[group].assoc == Assoc::Right;
            rhs = self.loose(rhs, if right { level } else { level + 1 })?;
            lhs = operator_call(op, lhs, Some(rhs));
            if let Tok::Custom(Fix::Infix, next) = self.peek() {
                let next = self.operators.group(next);
                if !right || next != group {
                    self.beside(Some(group), next)?;
                }
            }
        }
        Ok(lhs)
    }

    fn ternary(&mut self) -> Result<Expr> {
        let mut cond = self.binary(2 * STEP + 1)?;
        // Ternary `c ? a : b` (a `?` with space before; `x?` is optional binding).
        if *self.peek() == Tok::Question && self.tok().space_before {
            self.bump();
            let question = self.pos - 1;
            let a = self.expr()?;
            if self.assign_op().is_some() {
                self.assigned_branch = Some(question);
            }
            self.expect(&Tok::Colon, "in ternary expression")?;
            let marked = matches!(self.peek(), Tok::Ident(n) if n == "try" || n == "await") || self.unsafe_keyword();
            let b = if marked { self.expr()? } else { self.ternary()? };
            let span = cond.span.to(b.span);
            cond = Expr::new(ExprKind::Ternary(Box::new(cond), Box::new(a), Box::new(b)), span);
        }
        Ok(cond)
    }

    fn binop_info(t: &Tok) -> Option<(BinOp, u32)> {
        Some(match t {
            Tok::OrOr => (BinOp::Or, PREC_OR),
            Tok::AndAnd => (BinOp::And, PREC_AND),
            Tok::EqEq => (BinOp::Eq, PREC_CMP),
            Tok::NotEq => (BinOp::Ne, PREC_CMP),
            Tok::Lt => (BinOp::Lt, PREC_CMP),
            Tok::Le => (BinOp::Le, PREC_CMP),
            Tok::Gt => (BinOp::Gt, PREC_CMP),
            Tok::Ge => (BinOp::Ge, PREC_CMP),
            Tok::Plus => (BinOp::Add, PREC_ADD),
            Tok::Minus => (BinOp::Sub, PREC_ADD),
            Tok::Star => (BinOp::Mul, PREC_MUL),
            Tok::Slash => (BinOp::Div, PREC_MUL),
            Tok::Percent => (BinOp::Rem, PREC_MUL),
            Tok::Op(op @ (BinOp::Shl | BinOp::Shr | BinOp::MShl | BinOp::MShr)) => (*op, PREC_SHIFT),
            Tok::Op(op @ (BinOp::BitAnd | BinOp::WMul)) => (*op, PREC_MUL),
            Tok::Op(op @ (BinOp::Identical | BinOp::NotIdentical)) => (*op, PREC_CMP),
            Tok::Op(op) => (*op, PREC_ADD),
            _ => return None,
        })
    }

    /// Precedence climbing. All Swift standard operators used here are
    /// left-associative except comparisons, which are non-associative.
    fn binary(&mut self, min_prec: u32) -> Result<Expr> {
        // `..<b` and `...b` as values.
        if let Tok::HalfOpen | Tok::Closed = self.peek()
            && min_prec <= PREC_RANGE
        {
            let op = self.bump();
            let bound = self.binary(PREC_RANGE + 1)?;
            let span = op.span.to(bound.span);
            let name = if op.tok == Tok::Closed { "PartialRangeThrough" } else { "PartialRangeUpTo" };
            return self.binary_rest(Self::one_sided(name, bound, span), min_prec);
        }
        let left = self.left_group.take();
        let lhs = self.unary()?;
        self.left_group = left;
        self.binary_rest(lhs, min_prec)
    }

    /// The operators after `lhs`, binding at least as tightly as `min_prec`.
    fn binary_rest(&mut self, mut lhs: Expr, min_prec: u32) -> Result<Expr> {
        // The group of the operator to the left.
        let mut left = self.left_group.take();
        loop {
            if let Tok::Custom(Fix::Infix, op) = self.peek() {
                let (op, group) = (op.clone(), self.operators.group(op));
                self.beside(left, group)?;
                let level = self.operators.groups[group].level;
                if level < min_prec {
                    break;
                }
                self.bump();
                self.left_group = Some(group);
                let right = self.operators.groups[group].assoc == Assoc::Right;
                let rhs = self.binary(if right { level } else { level + 1 })?;
                self.left_group = None;
                lhs = operator_call(op, lhs, Some(rhs));
                left = Some(group);
                continue;
            }
            // `x is T` / `x as? T` bind tighter than `??` and comparisons.
            if min_prec <= PREC_COALESCE
                && let Tok::Ident(w) = self.peek()
                && (w == "is" || w == "as")
            {
                let is = w == "is";
                self.bump();
                let kind = if is {
                    CastKind::Is
                } else if *self.peek() == Tok::Question && !self.tok().space_before {
                    self.bump();
                    CastKind::AsOptional
                } else if *self.peek() == Tok::Bang && !self.tok().space_before {
                    self.bump();
                    CastKind::AsForced
                } else {
                    CastKind::As
                };
                let ty = self.type_ref()?;
                let span = lhs.span.to(ty.span);
                lhs = Expr::new(ExprKind::Cast { value: Box::new(lhs), kind, ty, target: Type::Unknown }, span);
                continue;
            }
            // `a...` as a value.
            if *self.peek() == Tok::Closed && PREC_RANGE >= min_prec && self.ends_range() {
                // (A subscript takes it as it is.)
                if *self.peek_at(1) == Tok::RBracket {
                    break;
                }
                let span = lhs.span.to(self.bump().span);
                lhs = Self::one_sided("PartialRangeFrom", lhs, span);
                continue;
            }
            // `a..<b` and `a...b` as values.
            if matches!(self.peek(), Tok::HalfOpen | Tok::Closed) && PREC_RANGE >= min_prec {
                let closed = self.bump().tok == Tok::Closed;
                let rhs = self.binary(PREC_RANGE + 1)?;
                let span = lhs.span.to(rhs.span);
                let name = if closed { "__tsClosedRange" } else { "__tsRange" };
                let callee = Callee::Name(name.into(), span);
                let args = vec![Arg { label: None, value: lhs }, Arg { label: None, value: rhs }];
                lhs = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span);
                continue;
            }
            // `??` is right-associative.
            if *self.peek() == Tok::QuestionQuestion && PREC_COALESCE >= min_prec {
                self.bump();
                let rhs = self.binary(PREC_COALESCE)?;
                let span = lhs.span.to(rhs.span);
                lhs = Expr::new(ExprKind::Coalesce(Box::new(lhs), Box::new(rhs)), span);
                continue;
            }
            let Some((op, prec)) = Self::binop_info(self.peek()) else { break };
            let group = operators::Table::standard(prec);
            self.beside(left, group)?;
            if prec < min_prec {
                break;
            }
            // `a/ b` and `a/` at the end of a line.
            let (op_at, next) = (self.tok(), &self.toks[(self.pos + 1).min(self.toks.len() - 1)]);
            if !op_at.space_before && !op_at.newline_before && (next.space_before || self.ends_range()) {
                let message = format!("'{}' is not a postfix unary operator", op.symbol());
                return Err(Diagnostic::error(op_at.span, message));
            }
            self.bump();
            self.left_group = Some(group);
            let rhs = self.binary(prec + 1)?;
            self.left_group = None;
            left = Some(group);
            if prec == PREC_CMP
                && let Some((_, p2)) = Self::binop_info(self.peek())
                && p2 == PREC_CMP
            {
                return Err(Diagnostic::error(
                    self.span(),
                    "adjacent operators are in non-associative precedence group 'ComparisonPrecedence'",
                )
                .with_note(format!("add parentheses around the '{}' comparison", op.symbol())));
            }
            let span = lhs.span.to(rhs.span);
            lhs = Expr::new(ExprKind::Binary(op, Box::new(lhs), Box::new(rhs)), span);
        }
        Ok(lhs)
    }

    /// Checks that an operator of `group` can follow one of the group `left`.
    fn beside(&self, left: Option<usize>, group: usize) -> Result<()> {
        let Some(left) = left else { return Ok(()) };
        let name = |g: usize| &self.operators.groups[g].name;
        if left == group {
            // Swift's own groups are looked at where they are parsed.
            if self.operators.groups[group].assoc == Assoc::None && matches!(self.peek(), Tok::Custom(..)) {
                return Err(Diagnostic::error(
                    self.span(),
                    format!("adjacent operators are in non-associative precedence group '{}'", name(group)),
                ));
            }
        } else if !self.operators.related(left, group) {
            return Err(Diagnostic::error(
                self.span(),
                format!("adjacent operators are in unordered precedence groups '{}' and '{}'", name(left), name(group)),
            ));
        }
        Ok(())
    }

    /// An operator as a function: `reduce(0, +)`, `sorted(by: >)`
    /// is `{ $0 op $1 }`.
    fn operator_value(&mut self) -> Option<Expr> {
        if !matches!(self.peek_at(1), Tok::RParen | Tok::Comma | Tok::RBracket) {
            return None;
        }
        let span = self.span();
        let param = |n: &str| Expr::new(ExprKind::Name(n.into()), span);
        let mut assignment = None;
        let body = match self.peek() {
            Tok::Custom(Fix::Infix, op) => operator_call(op.clone(), param("$0"), Some(param("$1"))),
            Tok::Custom(fix, op) => operator_call(fix.function(op), param("$0"), None),
            // (`-` can be of one value, too: see `negation` in sema.)
            Tok::Bang => Expr::new(ExprKind::Unary(UnOp::Not, Box::new(param("$0"))), span),
            Tok::Tilde => Expr::new(ExprKind::Unary(UnOp::BitNot, Box::new(param("$0"))), span),
            // `reduce(into: 0, +=)`
            _ if matches!(self.assign_op(), Some(AssignOp::Compound(_))) => {
                let op = self.assign_op()?;
                assignment = Some(StmtKind::Assign { target: param("$0"), op, value: param("$1") });
                param("$0")
            }
            t => {
                let (op, _) = Self::binop_info(t)?;
                Expr::new(ExprKind::Binary(op, Box::new(param("$0")), Box::new(param("$1"))), span)
            }
        };
        let one = matches!(self.peek(), Tok::Custom(Fix::Prefix | Fix::Postfix, _) | Tok::Bang | Tok::Tilde);
        let used_params = if one { 1 } else { 2 };
        self.bump();
        let c = Closure {
            params: Vec::new(),
            implicit_params: true,
            used_params,
            ret: None,
            is_async: false,
            throws: false,
            trailing: false,
            delays: false,
            body: Block { stmts: vec![Stmt { kind: assignment.unwrap_or(StmtKind::Expr(body)), span }] },
            symbol: String::new(),
            capture_list: Vec::new(),
            captures: Vec::new(),
            param_types: Vec::new(),
            ret_type: Type::Unknown,
            error: None,
        };
        Some(Expr::new(ExprKind::Closure(Box::new(c)), span))
    }

    fn unary(&mut self) -> Result<Expr> {
        let start = self.span();
        if let Some(e) = self.operator_value() {
            return Ok(e);
        }
        if let Tok::Custom(Fix::Prefix, op) = self.peek() {
            let name = Fix::Prefix.function(op);
            self.bump();
            let operand = self.unary()?;
            let mut e = operator_call(name, operand, None);
            e.span = start.to(e.span);
            return Ok(e);
        }
        let op = match self.peek() {
            Tok::Minus => UnOp::Neg,
            Tok::Bang => UnOp::Not,
            Tok::Tilde => UnOp::BitNot,
            Tok::Plus => {
                self.bump();
                return self.unary();
            }
            Tok::Amp | Tok::Op(BinOp::BitAnd) => {
                self.bump();
                let operand = self.unary()?;
                let span = start.to(operand.span);
                return Ok(Expr::new(ExprKind::InOut(Box::new(operand)), span));
            }
            // `copy x` is `x`: values are copied where they need to be.
            Tok::Ident(n)
                if n == "copy"
                    && matches!(self.peek_at(1), Tok::Ident(_) | Tok::SelfKw)
                    && !self.toks[self.pos + 1].newline_before =>
            {
                self.bump();
                return self.postfix();
            }
            Tok::Ident(n)
                if n == "consume"
                    && matches!(self.peek_at(1), Tok::Ident(_) | Tok::SelfKw)
                    && !self.toks[self.pos + 1].newline_before =>
            {
                self.bump();
                let operand = self.postfix()?;
                let span = start.to(operand.span);
                return Ok(Expr::new(ExprKind::Consume(Box::new(operand)), span));
            }
            _ => return self.postfix(),
        };
        self.bump();
        if matches!(self.peek(), Tok::Minus | Tok::Bang | Tok::Tilde | Tok::Plus) && !self.tok().space_before {
            return Err(Diagnostic::error(
                start,
                "unary operators must not be juxtaposed; parenthesize inner expression",
            ));
        }
        let operand = self.unary()?;
        // Fold negative literals so `-9223372036854775808` style edge cases stay sane.
        if op == UnOp::Neg {
            match operand.kind {
                ExprKind::Int(v) => {
                    return Ok(Expr::new(ExprKind::Int(-v), start.to(operand.span)));
                }
                ExprKind::Float(v) => {
                    return Ok(Expr::new(ExprKind::Float(-v), start.to(operand.span)));
                }
                _ => {}
            }
        }
        let span = start.to(operand.span);
        Ok(Expr::new(ExprKind::Unary(op, Box::new(operand)), span))
    }

    fn postfix(&mut self) -> Result<Expr> {
        if *self.peek() == Tok::Backslash {
            return self.key_path();
        }
        let e = self.primary()?;
        self.postfix_rest(e)
    }

    /// `\Person.name` or `\.name`: a call of `KEY_PATH` with the closure
    /// that reads what it leads to.
    fn key_path(&mut self) -> Result<Expr> {
        let start = self.bump().span;
        let mut params = Vec::new();
        let mut name = "$0";
        if *self.peek() != Tok::Dot {
            let t = self.type_ref()?;
            name = "$root";
            params.push((name.to_string(), Some(t.clone()), t.span));
        }
        if *self.peek() != Tok::Dot {
            return Err(Diagnostic::error(
                start.to(self.prev_span()),
                "expected key path expression to have a component",
            ));
        }
        // `\.[0]`
        if matches!(self.peek_at(1), Tok::LBracket | Tok::Question | Tok::Bang) {
            self.bump();
        }
        let mut body = self.trailing(false, |p| p.postfix_rest(Expr::new(ExprKind::Name(name.into()), start)))?;
        // `\.self`
        if let ExprKind::Member(base, m, _) = &body.kind
            && m == "self"
        {
            body = (**base).clone();
        }
        let span = start.to(self.prev_span());
        // An index has the value of when the key path is made.
        let mut captures = Vec::new();
        let mut at = &mut body;
        loop {
            at = match &mut at.kind {
                ExprKind::Subscript(x, index) => {
                    match &mut index.kind {
                        ExprKind::Tuple(all) => all.iter_mut().try_for_each(|(_, i)| hold(i, &mut captures))?,
                        _ => hold(index, &mut captures)?,
                    }
                    x
                }
                ExprKind::DictDefault(x, index, default) => {
                    hold(index, &mut captures)?;
                    hold(default, &mut captures)?;
                    x
                }
                ExprKind::Member(x, ..)
                | ExprKind::TupleField(x, _)
                | ExprKind::ForceUnwrap(x)
                | ExprKind::BindOptional(x)
                | ExprKind::OptionalEval(x) => x,
                ExprKind::Call { .. } => {
                    return Err(Diagnostic::error(at.span, "key paths to methods are not supported yet"));
                }
                _ => break,
            };
        }
        let mut c = Closure::of(body);
        c.capture_list = captures;
        (c.implicit_params, c.used_params, c.params) = (params.is_empty(), 1, params);
        let args = vec![Arg { label: None, value: Expr::new(ExprKind::Closure(Box::new(c)), span) }];
        let callee = Callee::Name(KEY_PATH.into(), span);
        Ok(Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span))
    }

    /// After the type `e`: `Int?.none`, `Int?(1)` and `Optional<Int>.some(1)`,
    /// which are `nil as Int?` and `1 as Int?`.
    fn optional_case(&mut self, e: &Expr) -> Result<Option<Expr>> {
        let (ty, dot) = match &e.kind {
            ExprKind::Name(n)
                if *self.peek() == Tok::Question
                    && !self.tok().space_before
                    && n.starts_with(|c: char| c.is_ascii_uppercase()) =>
            {
                let of = Box::new(named_type(n, e.span));
                (TypeRef { kind: TypeRefKind::Optional(of, false), span: e.span }, 1)
            }
            ExprKind::TypeExpr(t) if matches!(t.kind, TypeRefKind::Optional(..)) => (t.clone(), 0),
            ExprKind::TypeExpr(t) => match &t.kind {
                TypeRefKind::Generic(n, args) if n == "Optional" && args.len() == 1 => {
                    let of = Box::new(args[0].clone());
                    (TypeRef { kind: TypeRefKind::Optional(of, false), span: t.span }, 0)
                }
                _ => return Ok(None),
            },
            _ => return Ok(None),
        };
        let labeled = matches!(self.peek_at(dot + 1), Tok::Ident(_)) && *self.peek_at(dot + 2) == Tok::Colon;
        let tight = self.toks.get(self.pos + dot).is_some_and(|t| !t.space_before);
        let made = tight && *self.peek_at(dot) == Tok::LParen && *self.peek_at(dot + 1) != Tok::RParen && !labeled;
        let case = match self.peek_at(dot + 1) {
            _ if made => "some".to_string(),
            Tok::Ident(n) if *self.peek_at(dot) == Tok::Dot => n.clone(),
            _ => return Ok(None),
        };
        let some = made || case == "some" && *self.peek_at(dot + 2) == Tok::LParen;
        if case != "none" && !some {
            return Ok(None);
        }
        for _ in 0..if made { dot } else { dot + 2 } {
            self.bump();
        }
        let mut value = Expr::new(ExprKind::Nil, self.prev_span());
        if some {
            self.bump();
            value = self.trailing(true, Self::expr)?;
            self.expect(&Tok::RParen, "to end argument list")?;
        }
        let span = e.span.to(self.prev_span());
        let kind = ExprKind::Cast { value: Box::new(value), kind: CastKind::As, ty, target: Type::Unknown };
        Ok(Some(Expr::new(kind, span)))
    }

    /// What follows `e`: members, calls, subscripts, `!` and `?`.
    fn postfix_rest(&mut self, mut e: Expr) -> Result<Expr> {
        let mut chained = false;
        loop {
            // Postfix `!` and `?` must directly follow their operand.
            let tight = !self.tok().space_before;
            if let Some(made) = self.optional_case(&e)? {
                e = made;
                continue;
            }
            match self.peek() {
                Tok::Custom(Fix::Postfix, op) => {
                    let name = Fix::Postfix.function(op);
                    let end = self.bump().span;
                    e = operator_call(name, e, None);
                    e.span = e.span.to(end);
                    continue;
                }
                Tok::Bang if tight => {
                    let end = self.bump().span;
                    let span = e.span.to(end);
                    e = Expr::new(ExprKind::ForceUnwrap(Box::new(e)), span);
                    continue;
                }
                Tok::Question
                    if tight
                        && self.in_pattern
                        && matches!(self.peek_at(1), Tok::Colon | Tok::Comma | Tok::RParen | Tok::Where) =>
                {
                    break;
                }
                // `a??.b`, where `a` is an optional optional.
                Tok::QuestionQuestion
                    if tight
                        && matches!(self.peek_at(1), Tok::Dot | Tok::LBracket)
                        && !self.toks[self.pos + 1].space_before =>
                {
                    let end = self.bump().span;
                    let span = e.span.to(end);
                    let inner = Expr::new(ExprKind::BindOptional(Box::new(e)), span);
                    e = Expr::new(ExprKind::BindOptional(Box::new(inner)), span);
                    chained = true;
                    continue;
                }
                Tok::Question if tight => {
                    let end = self.bump().span;
                    let span = e.span.to(end);
                    e = Expr::new(ExprKind::BindOptional(Box::new(e)), span);
                    chained = true;
                    // `a?.b` or `a?[i]`.
                    let tight_open = matches!(self.peek(), Tok::LBracket | Tok::LParen) && !self.tok().space_before;
                    // `a? += b` changes what `a` holds, when it holds something.
                    if self.assign_op().is_some() {
                        continue;
                    }
                    if *self.peek() != Tok::Dot && !tight_open {
                        return Err(Diagnostic::error(
                            self.span(),
                            "expected '.', '[' or '(' after '?' in optional chain",
                        ));
                    }
                    continue;
                }
                Tok::LBracket if !self.tok().newline_before => {
                    let open = self.bump().span;
                    // `a[i]`, or `g[x, y]` / `m[row: 1]` (a user subscript's
                    // arguments, as a tuple).
                    let mut label = None;
                    if let (Tok::Ident(l), Tok::Colon) = (self.peek().clone(), self.peek_at(1)) {
                        self.bump();
                        self.bump();
                        label = Some(l);
                    }
                    // (A range among several is a value like any other.)
                    let start = self.pos;
                    let mut index = if label.is_some() { self.expr()? } else { self.subscript_index()? };
                    if label.is_none() && *self.peek() == Tok::Comma && *self.peek_at(1) != Tok::Default {
                        self.pos = start;
                        index = self.expr()?;
                    }
                    if label.is_some() || (*self.peek() == Tok::Comma && *self.peek_at(1) != Tok::Default) {
                        let mut elems = vec![(label, index)];
                        while self.eat(&Tok::Comma) {
                            let mut l = None;
                            if let (Tok::Ident(n), Tok::Colon) = (self.peek().clone(), self.peek_at(1)) {
                                self.bump();
                                self.bump();
                                l = Some(n);
                            }
                            elems.push((l, self.expr()?));
                        }
                        index = Expr::new(ExprKind::Tuple(elems), open.to(self.prev_span()));
                    }
                    if self.eat(&Tok::Comma) {
                        match self.bump() {
                            Token { tok: Tok::Default, .. } => {}
                            t => {
                                return Err(Diagnostic::error(
                                    t.span,
                                    format!("expected 'default:' in subscript, found {}", t.tok.describe()),
                                ));
                            }
                        }
                        self.expect(&Tok::Colon, "after 'default'")?;
                        let dflt = self.expr()?;
                        let end = self.expect(&Tok::RBracket, "to end subscript")?;
                        let span = e.span.to(end);
                        e = Expr::new(ExprKind::DictDefault(Box::new(e), Box::new(index), Box::new(dflt)), span);
                        continue;
                    }
                    let end = self.expect(&Tok::RBracket, "to end subscript")?;
                    let span = e.span.to(end);
                    e = Expr::new(ExprKind::Subscript(Box::new(e), Box::new(index)), span);
                    continue;
                }
                // `f(1)(2)`: calling the value of an expression.
                Tok::LParen if !self.tok().newline_before && !matches!(e.kind, ExprKind::Name(_)) => {
                    self.bump();
                    let args = self.call_args()?;
                    let end = self.expect(&Tok::RParen, "to end argument list")?;
                    let span = e.span.to(end);
                    e = Expr::new(
                        ExprKind::Call { callee: Callee::Value(Box::new(e)), args, target: CallTarget::Unresolved },
                        span,
                    );
                    continue;
                }
                // A trailing closure: `xs.map { $0 * 2 }`, `run { ... }`.
                Tok::LBrace
                    if !self.no_trailing
                        && !self.tok().newline_before
                        && !self.observed()
                        && matches!(
                            e.kind,
                            ExprKind::Call { .. }
                                | ExprKind::Member(..)
                                | ExprKind::Name(_)
                                | ExprKind::ImplicitMember(..)
                                | ExprKind::Subscript(..)
                                | ExprKind::Paren(_)
                        ) =>
                {
                    let start = self.bump().span;
                    let mut closure = self.trailing(true, |p| p.closure(start))?;
                    if let ExprKind::Closure(c) = &mut closure.kind {
                        c.trailing = true;
                    }
                    let span = e.span.to(closure.span);
                    let arg = Arg { label: None, value: closure };
                    e = match e.kind {
                        ExprKind::Call { callee, mut args, target } => {
                            args.push(arg);
                            Expr::new(ExprKind::Call { callee, args, target }, span)
                        }
                        ExprKind::Member(base, name, nspan) => Expr::new(
                            ExprKind::Call {
                                callee: Callee::Method(base, name, nspan),
                                args: vec![arg],
                                target: CallTarget::Unresolved,
                            },
                            span,
                        ),
                        ExprKind::ImplicitMember(name, nspan) => Expr::new(
                            ExprKind::Call {
                                callee: Callee::ImplicitMember(name, nspan),
                                args: vec![arg],
                                target: CallTarget::Unresolved,
                            },
                            span,
                        ),
                        ExprKind::Name(name) => Expr::new(
                            ExprKind::Call {
                                callee: Callee::Name(name, e.span),
                                args: vec![arg],
                                target: CallTarget::Unresolved,
                            },
                            span,
                        ),
                        // `(tag.class("x")) { ... }`: of what is in there.
                        ExprKind::Paren(_) => Expr::new(
                            ExprKind::Call {
                                callee: Callee::Value(Box::new(e)),
                                args: vec![arg],
                                target: CallTarget::Unresolved,
                            },
                            span,
                        ),
                        // `grid[2] { ... }`: the last argument of it.
                        ExprKind::Subscript(base, index) => {
                            let place = index.span;
                            let mut all = match index.kind {
                                ExprKind::Tuple(elems) => elems,
                                _ => vec![(None, *index)],
                            };
                            all.push((None, arg.value));
                            let index = Box::new(Expr::new(ExprKind::Tuple(all), place));
                            Expr::new(ExprKind::Subscript(base, index), span)
                        }
                        _ => unreachable!(),
                    };
                    // More of them, with labels: `f { ... } onCancel: { ... }`.
                    while let ExprKind::Call { args, .. } = &mut e.kind
                        && matches!(self.peek(), Tok::Ident(_) | Tok::Underscore)
                        && *self.peek_at(1) == Tok::Colon
                        && *self.peek_at(2) == Tok::LBrace
                    {
                        let label = match self.bump().tok {
                            Tok::Ident(n) => Some(n),
                            _ => None,
                        };
                        self.bump();
                        let start = self.bump().span;
                        let mut closure = self.trailing(true, |p| p.closure(start))?;
                        if let ExprKind::Closure(c) = &mut closure.kind {
                            c.trailing = true;
                        }
                        e.span = e.span.to(closure.span);
                        args.push(Arg { label, value: closure });
                    }
                    continue;
                }
                Tok::Dot => {}
                _ => break,
            }
            self.bump();
            let (name, name_span) = match self.peek().clone() {
                Tok::Int(i) => {
                    let sp = self.bump().span;
                    let span = e.span.to(sp);
                    e = Expr::new(ExprKind::TupleField(Box::new(e), i as usize), span);
                    continue;
                }
                Tok::Ident(n) => (n, self.bump().span),
                Tok::Init => (String::from("init"), self.bump().span),
                // `FileManager.default`
                Tok::Default => (String::from("default"), self.bump().span),
                // `T.self` (as in `JSONDecoder().decode(T.self, from: data)`)
                Tok::SelfKw => (String::from("self"), self.bump().span),
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!("expected member name following '.', found {}", other.describe()),
                    ));
                }
            };
            let name = self.with_labels(name);
            if *self.peek() == Tok::LParen && !self.tok().newline_before {
                self.bump();
                let args = self.call_args()?;
                let end = self.expect(&Tok::RParen, "to end argument list")?;
                let span = e.span.to(end);
                e = Expr::new(
                    ExprKind::Call {
                        callee: Callee::Method(Box::new(e), name, name_span),
                        args,
                        target: CallTarget::Unresolved,
                    },
                    span,
                );
            } else {
                let span = e.span.to(name_span);
                e = Expr::new(ExprKind::Member(Box::new(e), name, name_span), span);
            }
        }
        if chained {
            let span = e.span;
            e = Expr::new(ExprKind::OptionalEval(Box::new(e)), span);
        }
        Ok(e)
    }

    fn primary(&mut self) -> Result<Expr> {
        self.optional_some();
        // Inside brackets and parentheses, `{` is a closure again.
        if matches!(self.peek(), Tok::LParen | Tok::LBracket | Tok::LBrace) {
            return self.trailing(true, Self::primary_inner);
        }
        self.primary_inner()
    }

    /// `{ params in body }`, after the `{`.
    /// `for [try] await x in seq { body }` is
    /// `{ var it = seq.makeAsyncIterator(); while let x = [try] await it.next() { body } }`.
    #[allow(clippy::too_many_arguments)]
    fn for_await(
        &mut self,
        start: Span,
        try_span: Span,
        tried: bool,
        mut vars: Vec<Option<(String, Span)>>,
        tuple: bool,
        seq: Expr,
        mut body: Block,
    ) -> Result<Stmt> {
        let span = start.to(self.prev_span());
        if tuple {
            // `for await (k, v) in g { ... }`: `let (k, v) = x` comes first.
            let element = "$asyncElement".to_string();
            let init = Expr::new(ExprKind::Name(element.clone()), seq.span);
            let names = std::mem::replace(&mut vars, vec![Some((element, seq.span))]);
            let kind = StmtKind::TupleDecl { mutable: false, names, init, types: Vec::new() };
            body.stmts.insert(0, Stmt { kind, span: seq.span });
        }
        let it = "$asyncIterator".to_string();
        let sspan = seq.span;
        let make = Expr::new(
            ExprKind::Call {
                callee: Callee::Method(Box::new(seq), "makeAsyncIterator".into(), sspan),
                args: Vec::new(),
                target: CallTarget::Unresolved,
            },
            sspan,
        );
        let decl = Stmt {
            kind: StmtKind::VarDecl {
                mutable: true,
                name: it.clone(),
                name_span: sspan,
                ty: None,
                init: Some(make),
                resolved: Type::Unknown,
            },
            span: sspan,
        };
        let next = Expr::new(
            ExprKind::Call {
                callee: Callee::Method(Box::new(Expr::new(ExprKind::Name(it), sspan)), "next".into(), sspan),
                args: Vec::new(),
                target: CallTarget::Unresolved,
            },
            sspan,
        );
        let mut value = Expr::new(ExprKind::Await(Box::new(next)), sspan);
        if tried {
            value = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(value)), try_span.to(sspan));
        }
        let (name, name_span) = match vars.into_iter().next().flatten() {
            Some(v) => v,
            None => ("$asyncElement".to_string(), sspan),
        };
        let cond = Cond::Let { mutable: false, name, name_span, value, ty: Type::Unknown };
        // `try` is not allowed in a `while` condition (yet), but in a `guard`:
        // `while true { guard let x = try await it.next() else { break } ... }`.
        let lp = if tried {
            let brk = Block { stmts: vec![Stmt { kind: StmtKind::Break(None), span }] };
            let mut stmts = vec![Stmt { kind: StmtKind::Guard { conds: vec![cond], els: brk }, span }];
            stmts.extend(body.stmts);
            let yes = Cond::Expr(Expr::new(ExprKind::Bool(true), span));
            Stmt { kind: StmtKind::While { conds: vec![yes], body: Block { stmts } }, span }
        } else {
            Stmt { kind: StmtKind::While { conds: vec![cond], body }, span }
        };
        Ok(Stmt { kind: StmtKind::Block(Block { stmts: vec![decl, lp] }), span })
    }

    fn closure(&mut self, start: Span) -> Result<Expr> {
        let mut capture_list = Vec::new();
        let listed = *self.peek() == Tok::LBracket && self.is_capture_list();
        if listed {
            capture_list = self.capture_list()?;
        }
        self.group_variable();
        let save = self.pos;
        let header =
            if listed && self.eat(&Tok::In) { Some((Vec::new(), None, None, false)) } else { self.closure_header() };
        let (params, ret, throws, is_async, implicit_params) = match header {
            Some((params, ret, throws, is_async)) => (params, ret, throws, is_async, false),
            None => {
                self.pos = save;
                (Vec::new(), None, None, false, true)
            }
        };
        let (throws, error) = (throws.is_some(), throws.flatten());
        let saved = (self.loop_depth, self.switch_depth, std::mem::take(&mut self.labels), self.in_defer);
        (self.loop_depth, self.switch_depth, self.in_defer) = (0, 0, false);
        let outer_params = std::mem::take(&mut self.used_params);
        let body = self.trailing(true, Self::block_rest).and_then(|b| self.built_body(start, b));
        let used_params = std::mem::replace(&mut self.used_params, outer_params);
        (self.loop_depth, self.switch_depth, self.labels, self.in_defer) = saved;
        let body = body?;
        let c = Closure {
            // (`{ [x] in $0 + x }` is written with `in` too.)
            implicit_params: implicit_params || (params.is_empty() && used_params > 0 && listed && ret.is_none()),
            params,
            used_params,
            ret,
            throws,
            is_async,
            trailing: false,
            delays: false,
            body,
            symbol: String::new(),
            capture_list,
            captures: Vec::new(),
            param_types: Vec::new(),
            ret_type: Type::Unknown,
            error,
        };
        Ok(Expr::new(ExprKind::Closure(Box::new(c)), start.to(self.prev_span())))
    }

    /// `Optional.some(x)` is `Optional(x)`, and `Optional.some` by itself is
    /// `{ Optional($0) }`, as `Result.success` is `{ Result.success($0) }`.
    fn optional_some(&mut self) {
        let is = |t: &Tok, n: &str| matches!(t, Tok::Ident(m) if m == n);
        if *self.peek_at(1) != Tok::Dot {
            return;
        }
        let of_result = is(self.peek(), "Result") && (is(self.peek_at(2), "success") || is(self.peek_at(2), "failure"));
        if !of_result && !(is(self.peek(), "Optional") && is(self.peek_at(2), "some")) {
            return;
        }
        let (from, next) = (self.pos, self.pos + 3);
        if *self.peek_at(3) == Tok::LParen {
            if !of_result && !matches!(self.peek_at(4), Tok::Let | Tok::Var) {
                self.toks.drain(from + 1..next);
            }
        } else if matches!(self.peek_at(3), Tok::RParen | Tok::Comma)
            && from > 0
            && matches!(self.toks[from - 1].tok, Tok::LParen | Tok::Comma | Tok::Colon)
        {
            let mut all = Vec::new();
            // (The closure, the call and its argument have places of their own.)
            let mut made = vec![(Tok::LBrace, from - 1), (self.peek().clone(), from)];
            if of_result {
                made.extend([(Tok::Dot, from + 1), (self.peek_at(2).clone(), from + 2), (Tok::LParen, from + 2)]);
            } else {
                made.push((Tok::LParen, from + 1));
            }
            made.extend([(Tok::Ident("$0".into()), from + 1), (Tok::RParen, from + 2), (Tok::RBrace, from + 2)]);
            for (tok, at) in made {
                all.push(Token { tok, newline_before: false, ..self.toks[at].clone() });
            }
            self.toks.splice(from..next, all);
        }
    }

    /// `withTaskGroup(of: Int.self) { group in add(&group) }`: the group is a
    /// reference, which a variable of the closure holds then.
    fn group_variable(&mut self) {
        let Tok::Ident(name) = self.peek().clone() else { return };
        if *self.peek_at(1) != Tok::In || self.pos == 0 {
            return;
        }
        let mut at = self.pos - 1;
        if at > 0 && self.toks[at - 1].tok == Tok::RParen {
            let mut depth = 0;
            loop {
                at -= 1;
                match self.toks[at].tok {
                    Tok::RParen => depth += 1,
                    Tok::LParen => depth -= 1,
                    _ => {}
                }
                if depth == 0 || at == 0 {
                    break;
                }
            }
        }
        let makes_group = |t: &Tok| matches!(t, Tok::Ident(n) if n.starts_with("with") && n.ends_with("TaskGroup"));
        if at == 0 || !makes_group(&self.toks[at - 1].tok) {
            return;
        }
        let (mut depth, mut end) = (0, self.pos);
        while depth >= 0 && self.toks[end].tok != Tok::Eof {
            match self.toks[end].tok {
                Tok::LBrace => depth += 1,
                Tok::RBrace => depth -= 1,
                _ => {}
            }
            end += 1;
        }
        let passed =
            |w: &[Token]| matches!(w[0].tok, Tok::Amp | Tok::Op(BinOp::BitAnd)) && w[1].tok == Tok::Ident(name.clone());
        if !self.toks[self.pos..end].windows(2).any(passed) {
            return;
        }
        let first = self.toks[self.pos + 1].clone();
        let made = |tok: Tok| Token { tok, newline_before: false, ..first.clone() };
        let hidden = Tok::Ident("__group".into());
        let mut stmt = vec![made(Tok::Var), made(Tok::Ident(name.clone())), made(Tok::Assign)];
        // (Each at a place of its own.)
        stmt.push(Token { span: self.toks[self.pos].span, ..made(hidden.clone()) });
        stmt.push(made(Tok::Semi));
        self.toks[self.pos].tok = hidden;
        self.toks.splice(self.pos + 2..self.pos + 2, stmt);
    }

    /// `[x, y = e, self]`: the values a closure copies when it is made.
    fn capture_list(&mut self) -> Result<Vec<(String, Expr)>> {
        self.bump();
        let mut list = Vec::new();
        loop {
            // `[weak x]` and `[unowned x]` wrap the value in a marker call
            // that the type checker lowers to a box holding the reference.
            let mut ownership = None;
            if let Tok::Ident(w) = self.peek()
                && (w == "weak" || w == "unowned")
            {
                ownership = Some(if w == "weak" { "__tsWeakCapture" } else { "__tsUnownedCapture" });
                self.bump();
                if *self.peek() == Tok::LParen {
                    return Err(Diagnostic::error(
                        self.span(),
                        "'unowned(safe)' and 'unowned(unsafe)' are not supported yet",
                    ));
                }
            }
            if let Some(marker) = ownership {
                let (name, span) = if *self.peek() == Tok::SelfKw {
                    ("self".to_string(), self.bump().span)
                } else {
                    self.ident("captured variable name")?
                };
                let value = if self.eat(&Tok::Assign) {
                    self.expr()?
                } else if name == "self" {
                    Expr::new(ExprKind::SelfRef, span)
                } else {
                    Expr::new(ExprKind::Name(name.clone()), span)
                };
                if list.iter().any(|(n, _)| *n == name) {
                    return Err(Diagnostic::error(span, format!("invalid redeclaration of '{name}'")));
                }
                let vspan = value.span;
                let call = Expr::new(
                    ExprKind::Call {
                        callee: Callee::Name(marker.to_string(), span),
                        args: vec![Arg { label: None, value }],
                        target: CallTarget::Unresolved,
                    },
                    span.to(vspan),
                );
                list.push((name, call));
            } else if *self.peek() == Tok::SelfKw {
                // `[self]` only allows implicit `self` in the body, except in a
                // method that may change `self` later.
                let span = self.bump().span;
                if self.in_mutating {
                    list.push(("self".into(), Expr::new(ExprKind::SelfRef, span)));
                }
            } else {
                let (name, span) = self.ident("captured variable name")?;
                let value =
                    if self.eat(&Tok::Assign) { self.expr()? } else { Expr::new(ExprKind::Name(name.clone()), span) };
                if list.iter().any(|(n, _)| *n == name) {
                    return Err(Diagnostic::error(span, format!("invalid redeclaration of '{name}'")));
                }
                list.push((name, value));
            }
            if !self.eat(&Tok::Comma) {
                break;
            }
        }
        self.expect(&Tok::RBracket, "to end the capture list")?;
        Ok(list)
    }

    /// Whether the `[` at the start of a closure begins a capture list
    /// (`[weak self] in`) rather than an array literal.
    fn is_capture_list(&self) -> bool {
        if matches!(self.peek_at(1), Tok::Ident(w) if w == "weak" || w == "unowned") {
            return true;
        }
        let mut depth = 0;
        let mut i = 0;
        loop {
            match self.peek_at(i) {
                Tok::LBracket => depth += 1,
                Tok::RBracket => {
                    depth -= 1;
                    if depth == 0 {
                        let next = (self.pos + i + 1).min(self.toks.len() - 1);
                        return match &self.toks[next].tok {
                            Tok::In | Tok::LParen | Tok::Underscore => true,
                            Tok::Ident(_) => !self.toks[next].newline_before,
                            _ => false,
                        };
                    }
                }
                Tok::Eof => return false,
                _ => {}
            }
            i += 1;
        }
    }

    /// `(a: Int, b) -> R in` or `a, b in`; `None` if there is no header.
    fn closure_header(&mut self) -> Option<ClosureHeader> {
        let mut params = Vec::new();
        let name = |p: &mut Self| -> Option<(String, Span)> {
            match p.peek().clone() {
                Tok::Ident(n) if !n.starts_with('$') => Some((n, p.bump().span)),
                Tok::Underscore => Some(("_".into(), p.bump().span)),
                _ => None,
            }
        };
        if self.eat(&Tok::LParen) {
            while *self.peek() != Tok::RParen {
                let (n, sp) = name(self)?;
                let ty = if self.eat(&Tok::Colon) { Some(self.parameter_type().ok()?) } else { None };
                params.push((n, ty, sp));
                if !self.eat(&Tok::Comma) {
                    break;
                }
            }
            if !self.eat(&Tok::RParen) {
                return None;
            }
        } else {
            loop {
                let (n, sp) = name(self)?;
                params.push((n, None, sp));
                if !self.eat(&Tok::Comma) {
                    break;
                }
            }
        }
        let is_async = matches!(self.peek(), Tok::Ident(n) if n == "async")
            && (matches!(self.peek_at(1), Tok::Arrow | Tok::In)
                || matches!(self.peek_at(1), Tok::Ident(n) if n == "throws"));
        if is_async {
            self.bump();
        }
        let word = matches!(self.peek(), Tok::Ident(n) if n == "throws");
        let throws = if word && matches!(self.peek_at(1), Tok::Arrow | Tok::In | Tok::LParen) {
            self.throws_clause().ok()?
        } else {
            None
        };
        let ret = if self.eat(&Tok::Arrow) { Some(self.type_ref().ok()?) } else { None };
        self.eat(&Tok::In).then_some((params, ret, throws, is_async))
    }

    fn primary_inner(&mut self) -> Result<Expr> {
        let t = self.bump();
        let kind = match t.tok {
            Tok::Int(v) => ExprKind::Int(v),
            Tok::Float(v) => ExprKind::Float(v),
            Tok::True => ExprKind::Bool(true),
            Tok::SelfKw => ExprKind::SelfRef,
            Tok::Dot => {
                let (name, nspan) = match self.peek().clone() {
                    Tok::Ident(n) => (n, self.bump().span),
                    // `.init(x)`, of the type that is expected here.
                    Tok::Init if matches!(self.peek_at(1), Tok::LParen | Tok::LBrace) => {
                        (String::from("init"), self.bump().span)
                    }
                    other => {
                        return Err(Diagnostic::error(
                            self.span(),
                            format!("expected member name following '.', found {}", other.describe()),
                        ));
                    }
                };
                if *self.peek() == Tok::LParen && !self.tok().newline_before {
                    self.bump();
                    let args = self.call_args()?;
                    let end = self.expect(&Tok::RParen, "to end argument list")?;
                    return Ok(Expr::new(
                        ExprKind::Call {
                            callee: Callee::ImplicitMember(name, nspan),
                            args,
                            target: CallTarget::Unresolved,
                        },
                        t.span.to(end),
                    ));
                }
                return Ok(Expr::new(ExprKind::ImplicitMember(name, nspan), t.span.to(nspan)));
            }
            Tok::False => ExprKind::Bool(false),
            Tok::Str(parts) => {
                let mut out = Vec::new();
                for p in parts {
                    match p {
                        StrPart::Lit(s) => out.push(InterpPart::Lit(s)),
                        StrPart::Interp(toks) => {
                            let mut sub = Parser {
                                pending_extern: None,
                                in_mutating: self.in_mutating,
                                source: self.source.clone(),
                                toks,
                                pos: 0,
                                vars_from: None,
                                at_top: false,
                                observed_globals: TypeBody::default(),
                                wrappers: self.wrappers.clone(),
                                builders: self.builders.clone(),
                                built: 0,
                                wrapped: Vec::new(),
                                assigned_branch: None,
                                same_access: Vec::new(),
                                operators: self.operators.clone(),
                                primaries: self.primaries.clone(),
                                type_macros: self.type_macros.clone(),
                                expanding: 0,
                                left_group: None,
                                loop_depth: 0,
                                type_depth: 0,
                                switch_depth: 0,
                                labels: Vec::new(),
                                no_trailing: false,
                                in_pattern: false,
                                in_defer: false,
                                yielding: None,
                                saw_discard: false,
                                saw_replaced_self: false,
                                alias_owner: None,
                                nested_aliases: Vec::new(),
                                in_expr: false,
                                unsafe_spans: Vec::new(),
                                unchecked: false,
                                unchecked_sendable: Vec::new(),
                                final_classes: Vec::new(),
                                async_lets: Vec::new(),
                                branch_vars: Vec::new(),
                                after: Vec::new(),
                                block_ends: HashMap::new(),
                                nonisolated: Vec::new(),
                                required_inits: Vec::new(),
                                final_members: Vec::new(),
                                class_members: Vec::new(),
                                convenience_inits: Vec::new(),
                                used_params: 0,
                                nest_prefix: String::new(),
                                interpolated: true,
                                imports: Vec::new(),
                                module_imports: Vec::new(),
                                mains: Vec::new(),
                            };
                            if *sub.peek() == Tok::Eof {
                                return Err(Diagnostic::error(sub.span(), "expected expression in interpolation"));
                            }
                            let at = sub.span();
                            let mut args = sub.call_args()?;
                            if *sub.peek() != Tok::Eof {
                                return Err(Diagnostic::error(
                                    sub.span(),
                                    format!("expected ')' in interpolation, found {}", sub.peek().describe()),
                                ));
                            }
                            self.used_params = self.used_params.max(sub.used_params);
                            // `\(x, label: y)`
                            let e = if args.len() == 1 && args[0].label.is_none() {
                                args.remove(0).value
                            } else {
                                let callee = Callee::Name(crate::sema::interpolation::INTERPOLATE.into(), at);
                                let kind = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
                                Expr::new(kind, at.to(sub.prev_span()))
                            };
                            out.push(InterpPart::Expr(e));
                        }
                    }
                }
                ExprKind::Str(out)
            }
            Tok::Nil => ExprKind::Nil,
            Tok::LBrace => return self.closure(t.span),
            Tok::LBracket => {
                // `[T](...)` calls an array type's initializer.
                let save = self.pos;
                self.pos -= 1;
                if let Ok(ty) = self.type_ref()
                    && *self.peek() == Tok::LParen
                    && !self.tok().space_before
                {
                    self.bump();
                    let args = self.call_args()?;
                    let end = self.expect(&Tok::RParen, "to end argument list")?;
                    return Ok(Expr::new(
                        ExprKind::Call { callee: callee_of(ty), args, target: CallTarget::Unresolved },
                        t.span.to(end),
                    ));
                }
                // `[T?].self`
                self.pos = save - 1;
                let named = (save..).map(|i| &self.toks[i].tok).find(|t| !matches!(t, Tok::LBracket | Tok::LParen));
                if matches!(named, Some(Tok::Ident(n)) if n.starts_with(char::is_uppercase))
                    && let Ok(ty) = self.type_ref()
                    && *self.peek() == Tok::Dot
                    && *self.peek_at(1) == Tok::SelfKw
                {
                    let span = ty.span;
                    return Ok(Expr::new(ExprKind::TypeExpr(ty), span));
                }
                self.pos = save;
                if *self.peek() == Tok::Colon && *self.peek_at(1) == Tok::RBracket {
                    self.bump();
                    let end = self.bump().span;
                    return Ok(Expr::new(ExprKind::DictLit(Vec::new()), t.span.to(end)));
                }
                let mut elems = Vec::new();
                let mut pairs = Vec::new();
                while *self.peek() != Tok::RBracket {
                    let mut x = self.expr()?;
                    // `a...` in front of the bracket, which a subscript takes
                    // as it is.
                    if *self.peek() == Tok::Closed && *self.peek_at(1) == Tok::RBracket {
                        let span = x.span.to(self.bump().span);
                        x = Self::one_sided("PartialRangeFrom", x, span);
                    }
                    if pairs.is_empty() && elems.is_empty() && *self.peek() == Tok::Colon || !pairs.is_empty() {
                        self.expect(&Tok::Colon, "between dictionary key and value")?;
                        pairs.push((x, self.expr()?));
                    } else {
                        elems.push(x);
                    }
                    if !self.eat(&Tok::Comma) {
                        break;
                    }
                }
                let end = self.expect(&Tok::RBracket, "to end collection literal")?;
                if !pairs.is_empty() {
                    return Ok(Expr::new(ExprKind::DictLit(pairs), t.span.to(end)));
                }
                return Ok(Expr::new(ExprKind::ArrayLit(elems), t.span.to(end)));
            }
            Tok::LParen => {
                let mut elems = Vec::new();
                if *self.peek() == Tok::RParen {
                    let end = self.bump().span;
                    return Ok(Expr::new(ExprKind::Tuple(elems), t.span.to(end)));
                }
                loop {
                    let label = match (self.peek().clone(), self.peek_at(1)) {
                        (Tok::Ident(l), Tok::Colon) => {
                            self.bump();
                            self.bump();
                            Some(l)
                        }
                        _ => None,
                    };
                    // `(a, _) = f()` (see `places::apart`).
                    if *self.peek() == Tok::Underscore && matches!(self.peek_at(1), Tok::Comma | Tok::RParen) {
                        elems.push((label, Expr::new(ExprKind::Name("_".into()), self.bump().span)));
                    } else {
                        elems.push((label, self.expr()?));
                    }
                    if !self.eat(&Tok::Comma) {
                        break;
                    }
                }
                let end = self.expect(&Tok::RParen, "to match '('")?;
                if elems.len() == 1 && elems[0].0.is_none() {
                    let inner = elems.pop().unwrap().1;
                    return Ok(Expr::new(ExprKind::Paren(Box::new(inner)), t.span.to(end)));
                }
                if elems.len() == 1 {
                    return Err(Diagnostic::error(
                        t.span.to(end),
                        "cannot create a single-element tuple with an element label",
                    ));
                }
                distinct_labels(&elems, t.span.to(end))?;
                return Ok(Expr::new(ExprKind::Tuple(elems), t.span.to(end)));
            }
            Tok::Ident(name) if name == "#line" && (t.newline_before || self.pos == 1 && !self.interpolated) => {
                return Err(Diagnostic::error(t.span, "#line directive was renamed to #sourceLocation"));
            }
            Tok::Ident(name) => {
                // `Stack<Int>(...)` calls a generic type's initializer.
                let mut last = 0;
                while *self.peek_at(last) == Tok::Dot
                    && matches!(self.peek_at(last + 1), Tok::Ident(n) if n.starts_with(char::is_uppercase))
                {
                    last += 2;
                }
                if *self.peek_at(last) == Tok::Lt
                    && !self.toks[(self.pos + last).min(self.toks.len() - 1)].space_before
                    && name.trim_start_matches('_').starts_with(char::is_uppercase)
                {
                    let save = self.pos;
                    self.pos -= 1;
                    if let Ok(ty) = self.type_ref()
                        && *self.peek() == Tok::LBrace
                        && !self.no_trailing
                        && !self.tok().newline_before
                    {
                        // `Stack<Int> { ... }`: the trailing closure is
                        // added by the caller.
                        let span = ty.span;
                        return Ok(Expr::new(
                            ExprKind::Call { callee: callee_of(ty), args: Vec::new(), target: CallTarget::Unresolved },
                            span,
                        ));
                    }
                    let in_expr = std::mem::replace(&mut self.in_expr, true);
                    let ty = self.reparse_type(save);
                    self.in_expr = in_expr;
                    if let Ok(ty) = ty
                        && *self.peek() == Tok::LParen
                        && !self.tok().space_before
                    {
                        self.bump();
                        let args = self.call_args()?;
                        let end = self.expect(&Tok::RParen, "to end argument list")?;
                        return Ok(Expr::new(
                            ExprKind::Call { callee: callee_of(ty), args, target: CallTarget::Unresolved },
                            t.span.to(end),
                        ));
                    }
                    let in_expr = std::mem::replace(&mut self.in_expr, true);
                    let ty = self.reparse_type(save);
                    self.in_expr = in_expr;
                    // (`(Int, Set<Int>).self`)
                    if let Ok(ty) = &ty
                        && matches!(self.peek(), Tok::Dot | Tok::RParen | Tok::RBracket | Tok::Comma)
                    {
                        let span = ty.span;
                        return Ok(Expr::new(ExprKind::TypeExpr(ty.clone()), span));
                    }
                    self.pos = save;
                }
                // `(any P).self`
                if name == "any" && matches!(self.peek(), Tok::Ident(_)) && !self.tok().newline_before {
                    let save = self.pos;
                    self.pos -= 1;
                    if let Ok(ty) = self.type_ref()
                        && *self.peek() == Tok::RParen
                    {
                        let span = ty.span;
                        return Ok(Expr::new(ExprKind::TypeExpr(ty), span));
                    }
                    self.pos = save;
                }
                let name = self.with_labels(name);
                // `typealias Id = Int`, `Id(5)` and `Id.max`.
                let (name, alias) = if matches!(self.peek(), Tok::Dot | Tok::LParen | Tok::LBracket) {
                    self.plain_type(name)
                } else {
                    (name, false)
                };
                if alias && matches!(self.peek(), Tok::Dot | Tok::LBracket) {
                    let ty = TypeRef { kind: TypeRefKind::Name(name), span: t.span };
                    return Ok(Expr::new(ExprKind::TypeExpr(ty), t.span));
                }
                if *self.peek() == Tok::LParen && !self.tok().newline_before {
                    self.bump();
                    let args = self.call_args()?;
                    let end = self.expect(&Tok::RParen, "to end argument list")?;
                    if alias {
                        let ty = TypeRef { kind: TypeRefKind::Name(name), span: t.span };
                        return Ok(Expr::new(
                            ExprKind::Call { callee: callee_of(ty), args, target: CallTarget::Unresolved },
                            t.span.to(end),
                        ));
                    }
                    return Ok(Expr::new(
                        ExprKind::Call { callee: Callee::Name(name, t.span), args, target: CallTarget::Unresolved },
                        t.span.to(end),
                    ));
                }
                ExprKind::Name(name)
            }
            Tok::If => return Err(misplaced_branches("if", t.span)),
            Tok::Switch => return Err(misplaced_branches("switch", t.span)),
            other => {
                return Err(Diagnostic::error(t.span, format!("expected expression, found {}", other.describe())));
            }
        };
        Ok(Expr::new(kind, t.span))
    }

    /// `f(x:_:)` names a function with its labels.
    fn with_labels(&mut self, name: String) -> String {
        if *self.peek() != Tok::LParen || self.tok().space_before || *self.peek_at(1) == Tok::RParen {
            return name;
        }
        let mut labels = String::new();
        let mut k = 1;
        while *self.peek_at(k) != Tok::RParen {
            let label = match self.peek_at(k) {
                Tok::Ident(n) => n.clone(),
                Tok::Underscore => "_".into(),
                t => match keyword_label(t) {
                    Some(l) => l,
                    None => return name,
                },
            };
            if *self.peek_at(k + 1) != Tok::Colon {
                return name;
            }
            labels += &format!("{label}:");
            k += 2;
        }
        self.pos += k + 1;
        format!("{name}({labels})")
    }

    fn call_args(&mut self) -> Result<Vec<Arg>> {
        self.trailing(true, Self::call_args_inner)
    }

    fn call_args_inner(&mut self) -> Result<Vec<Arg>> {
        let mut args = Vec::new();
        while *self.peek() != Tok::RParen {
            let label = match (self.peek().clone(), self.peek_at(1)) {
                (Tok::Ident(n), Tok::Colon) => {
                    self.bump();
                    self.bump();
                    Some(n)
                }
                // Keywords work as argument labels: `contains(where:)`.
                (t, Tok::Colon) if keyword_label(&t).is_some() => {
                    self.bump();
                    self.bump();
                    keyword_label(&t)
                }
                _ => None,
            };
            let value = self.expr()?;
            args.push(Arg { label, value });
            if !self.eat(&Tok::Comma) {
                break;
            }
        }
        Ok(args)
    }
}

/// A keyword used as an argument label (`for:`, `in:`, `where:`), which
/// Swift allows for every keyword but `inout`, `var` and `let`.
fn keyword_label(t: &Tok) -> Option<String> {
    if matches!(t, Tok::Ident(_) | Tok::Underscore) {
        return None;
    }
    let d = t.describe();
    let w = d.strip_prefix('\'')?.strip_suffix('\'')?;
    let word = !w.is_empty() && w.chars().all(|c| c.is_ascii_alphabetic());
    (word && !matches!(w, "inout" | "var" | "let")).then(|| w.to_string())
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind {
    Struct,
    Enum,
    Class,
    Extension,
}

const LET_OBSERVED: &str = "'let' declarations cannot be observing properties";

#[derive(Clone, Default)]
struct TypeBody {
    fields: Vec<FieldDecl>,
    cases: Vec<EnumCaseDecl>,
    methods: Vec<FuncDecl>,
    statics: Vec<StaticDecl>,
}

const PREC_OR: u32 = 3 * STEP;
const PREC_AND: u32 = 4 * STEP;
const PREC_CMP: u32 = 5 * STEP;
const PREC_COALESCE: u32 = 6 * STEP;
const PREC_RANGE: u32 = 8 * STEP;
const PREC_ADD: u32 = 9 * STEP;
const PREC_MUL: u32 = 10 * STEP;
const PREC_SHIFT: u32 = 11 * STEP;

/// The static function that sets the static property (or computed global)
/// whose name follows.
pub const STATIC_SETTER: &str = "$set_";

/// Makes the index `i` of a key path a captured value, unless it is a
/// literal.
fn hold(i: &mut Expr, captures: &mut Vec<(String, Expr)>) -> Result<()> {
    if matches!(i.kind, ExprKind::Int(_) | ExprKind::Str(_)) {
        return Ok(());
    }
    if !is_steady(i) {
        return Err(Diagnostic::error(i.span, "calls in the subscript of a key path are not supported yet"));
    }
    let name = format!("$k{}", captures.len());
    let value = std::mem::replace(i, Expr::new(ExprKind::Name(name.clone()), i.span));
    captures.push((name, value));
    Ok(())
}

/// Whether `e` has the same value, and does nothing else, when evaluated
/// twice in a row.
fn is_steady(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Int(_) | ExprKind::Str(_) | ExprKind::Bool(_) | ExprKind::Name(_) | ExprKind::SelfRef => true,
        ExprKind::ImplicitMember(..) => true,
        ExprKind::Member(x, ..) | ExprKind::Paren(x) | ExprKind::Unary(_, x) => is_steady(x),
        ExprKind::Binary(_, a, b) => is_steady(a) && is_steady(b),
        _ => false,
    }
}

/// `case pattern = value`; for `case let s as any P = value`, the condition
/// `let s = value as? any P`.
fn asked(pattern: Pattern, value: Expr) -> Cond {
    if let PatternKind::Cast(inner, ty, _) = &pattern.kind
        && match &ty.kind {
            TypeRefKind::Existential(all, _) => !all.is_empty(),
            // (An `Any` that holds a `[Int]` matches `[Any]`, too.)
            TypeRefKind::Array(_) | TypeRefKind::Dict(..) => true,
            _ => false,
        }
    {
        let span = value.span;
        let cast = |kind| {
            let kind = ExprKind::Cast { value: Box::new(value.clone()), kind, ty: ty.clone(), target: Type::Unknown };
            Expr::new(kind, span)
        };
        match &inner.kind {
            PatternKind::Wildcard => return Cond::Expr(cast(CastKind::Is)),
            PatternKind::Bind { name, mutable, .. } => {
                let value = cast(CastKind::AsOptional);
                let (name, name_span) = (name.clone(), inner.span);
                return Cond::Let { mutable: *mutable, name, name_span, value, ty: Type::Unknown };
            }
            _ => {}
        }
    }
    Cond::Case { pattern: Box::new(pattern), value }
}

/// What a key path is a call of (see `sema/key_paths.rs`).
pub const KEY_PATH: &str = "__tsKeyPath";

/// The function that sets a subscript which is not just a computed property
/// (see `sema/subscripts.rs`).
pub const SUBSCRIPT_SETTER: &str = "$set_subscript";

/// Makes the accessor `f` of a subscript a function.
/// What a getter does besides giving a value.
#[derive(Default)]
struct Effects {
    throws: Option<Option<TypeRef>>,
    is_async: bool,
    mutating: bool,
}

impl Effects {
    fn any(&self) -> bool {
        self.throws.is_some() || self.is_async || self.mutating
    }

    /// Reports a setter, at `at`, that a getter with these effects cannot
    /// have beside it in `what`.
    fn beside_setter(&self, at: Span, what: &str) -> Result<()> {
        if self.throws.is_some() || self.is_async {
            let text = "'set' accessor is not allowed on property with 'get' accessor that is 'async' or 'throws'";
            return Err(Diagnostic::error(at, text));
        }
        if self.mutating && what == "property" {
            return Err(Diagnostic::error(at, "a setter beside a 'mutating get' is not supported yet"));
        }
        Ok(())
    }

    /// Gives the getter `f` these effects. That of a property becomes a
    /// method, which uses of the property call (sema/effects.rs).
    fn put(self, f: &mut FuncDecl) {
        if !self.any() {
            return;
        }
        (f.throws, f.is_async, f.mutating) = (self.throws, self.is_async, self.mutating);
        if f.name != "subscript" {
            f.name = format!("{GETTER}{}", f.name);
            f.kind = if f.kind == FuncKind::StaticGetter { FuncKind::Static } else { FuncKind::Normal };
        }
    }
}

/// Starts the name of what stores a `lazy` property, as in Swift.
pub const LAZY: &str = "$__lazy_storage_$_";

/// Makes the accessor `f` of the property `x`, whose getter changes the value,
/// that of the subscript `[$get_x: 0]`, for which all of this works.
/// (`rewrite_getter` in sema/effects.rs makes `v.x` that.)
fn place_accessor(f: &mut FuncDecl) {
    let label = Some(format!("{GETTER}{}", f.name));
    let ty = TypeRef { kind: TypeRefKind::Name("Int".into()), span: f.name_span };
    f.params.insert(0, Param { label, ..new_value("_".into(), ty, f.name_span) });
    f.name = "subscript".into();
    subscript_function(f, false, false, &[]);
}

/// Starts the name of the method for a getter that throws, waits or changes
/// the value, and of the function for a local variable's.
pub const GETTER: &str = "$get_";
/// The same for a local variable's setter.
pub const LOCAL_SETTER: &str = "$set_";

/// A local function `$put_2_x` says that the computed local variable `x`
/// stands for `_x.wrappedValue.wrappedValue`.
pub const LOCAL_PLACE: &str = "$put_";

/// That function, for a variable `name` with the accessors `all`, if they
/// only read and set the value in its property wrapper.
fn wrapped_place(all: &[FuncDecl], name: &str) -> Option<FuncDecl> {
    fn layers(e: &Expr, name: &str) -> Option<usize> {
        match &e.kind {
            ExprKind::Name(n) => (n.strip_prefix('_') == Some(name)).then_some(0),
            ExprKind::Member(base, n, _) if n == "wrappedValue" => layers(base, name).map(|k| k + 1),
            _ => None,
        }
    }
    let [get, set] = all else { return None };
    let (
        [Stmt { kind: StmtKind::Return(Some(read)), .. }],
        [Stmt { kind: StmtKind::Assign { target, value, .. }, .. }],
    ) = (&get.body.stmts[..], &set.body.stmts[..])
    else {
        return None;
    };
    let count = layers(read, name).filter(|k| *k > 0 && layers(target, name) == Some(*k))?;
    matches!(&value.kind, ExprKind::Name(n) if n == "newValue").then(|| FuncDecl {
        name: format!("{LOCAL_PLACE}{count}_{name}"),
        kind: FuncKind::Normal,
        ret: None,
        mutating: false,
        body: Block { stmts: Vec::new() },
        ..get.clone()
    })
}

fn subscript_function(f: &mut FuncDecl, is_static: bool, in_class: bool, generics: &[GenericParam]) {
    if f.kind == FuncKind::Setter {
        f.name = SUBSCRIPT_SETTER.into();
        f.mutating &= !is_static && !in_class;
        f.params.last_mut().unwrap().label = Some("newValue".into());
    }
    f.kind = if is_static { FuncKind::Static } else { FuncKind::Normal };
    f.generics = generics.to_vec();
}

/// What `return nil` throws in an initializer `init?`.
pub const NO_VALUE: &str = "__NoValue";
/// The static function that stands for the calls of an `init?`.
pub const FAILABLE: &str = "$init";

/// `a op b` or, without a `right`, `op a` or `a op`: a call of the function
/// `name`, whose place is all of it.
fn operator_call(name: String, left: Expr, right: Option<Expr>) -> Expr {
    let span = right.as_ref().map_or(left.span, |r| left.span.to(r.span));
    let args = std::iter::once(left).chain(right).map(|value| Arg { label: None, value }).collect();
    Expr::new(ExprKind::Call { callee: Callee::Name(name, span), args, target: CallTarget::Unresolved }, span)
}

/// `x: some P` is shorthand for a generic parameter `<T: P>`, also in
/// `[some P]` and the like.
fn own_generics(generics: &mut Vec<GenericParam>, params: &mut [Param]) {
    fn replace(generics: &mut Vec<GenericParam>, t: &mut TypeRef) {
        match &mut t.kind {
            TypeRefKind::Optional(x, _) | TypeRefKind::Array(x) => return replace(generics, x),
            TypeRefKind::Dict(k, v) => {
                replace(generics, k);
                return replace(generics, v);
            }
            TypeRefKind::Tuple(ts) => return ts.iter_mut().for_each(|(_, t)| replace(generics, t)),
            TypeRefKind::Generic(_, ts) => return ts.iter_mut().for_each(|t| replace(generics, t)),
            _ => {}
        }
        if let TypeRefKind::Opaque(protos, same) = &t.kind {
            let mut name = format!("some {}", protos.iter().map(|p| p.0.as_str()).collect::<Vec<_>>().join(" & "));
            while generics.iter().any(|g| g.name == name) {
                name.push(' '); // distinct, but printed the same
            }
            generics.push(GenericParam {
                name: name.clone(),
                span: t.span,
                constraints: protos.clone(),
                assoc_reqs: same.clone(),
                noncopyable: false,
            });
            t.kind = TypeRefKind::Name(name);
        }
    }
    params.iter_mut().for_each(|p| replace(generics, &mut p.ty));
}

/// Adds the names that `p` declares.
fn bound_names(p: &Pattern, out: &mut Vec<String>) {
    match &p.kind {
        PatternKind::Bind { name, .. } => out.push(name.clone()),
        PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter().for_each(|(_, p)| bound_names(p, out)),
        PatternKind::OptionalSome(p) | PatternKind::Cast(p, ..) => bound_names(p, out),
        PatternKind::Tuple(ps) => ps.iter().for_each(|p| bound_names(p, out)),
        _ => {}
    }
}

/// Adds the names that `s` declares for the statements after it.
fn declared_names(s: &Stmt, out: &mut Vec<String>) {
    match &s.kind {
        StmtKind::VarDecl { name, .. } => out.push(name.clone()),
        StmtKind::TupleDecl { names, .. } => out.extend(names.iter().flatten().map(|n| n.0.clone())),
        StmtKind::Guard { conds, .. } => conds.iter().for_each(|c| match c {
            Cond::Let { name, .. } => out.push(name.clone()),
            Cond::Case { pattern, .. } => bound_names(pattern, out),
            Cond::Expr(_) => {}
        }),
        StmtKind::LocalFunc(f) => out.push(f.name.clone()),
        _ => {}
    }
}

/// `stmts`, in a scope of their own if they declare one of `names` anew:
/// `case .some(let x): let x = x + 1`.
fn apart(stmts: Vec<Stmt>, names: &[String]) -> Vec<Stmt> {
    let mut own = Vec::new();
    stmts.iter().for_each(|s| declared_names(s, &mut own));
    match (stmts.first(), stmts.last()) {
        (Some(a), Some(b)) if own.iter().any(|n| names.contains(n)) => {
            let span = a.span.to(b.span);
            vec![Stmt { kind: StmtKind::Block(Block { stmts }), span }]
        }
        _ => stmts,
    }
}

/// The operands of an operator function have no labels.
fn operator_labels(name: &str, params: &mut [Param]) -> Result<()> {
    if operators::is_operator(name) {
        for p in params {
            if p.label.take().is_some_and(|l| l != p.name) {
                return Err(Diagnostic::error(p.span, "operator cannot have keyword arguments"));
            }
        }
    }
    Ok(())
}

fn several_computed(at: Span) -> Diagnostic {
    Diagnostic::error(at, "'var' declarations with multiple variables cannot have explicit getters/setters")
}

fn named_type(name: &str, span: Span) -> TypeRef {
    TypeRef { kind: TypeRefKind::Name(name.into()), span }
}

/// What a call of another initializer, `e`, becomes: `try! self.init(x)!` is
/// `try! self.init(x)`, and in an `init?` (`failable`) `try? self.init(x)` is
/// `do { try self.init(x) } catch { return nil }`.
fn delegation(e: &mut Expr, failable: bool) -> Option<StmtKind> {
    let span = e.span;
    let is_init = |e: &Expr| {
        matches!(&e.kind, ExprKind::Call { callee: Callee::Method(r, n, _), .. } if n == "init"
            && (matches!(r.kind, ExprKind::SelfRef) || matches!(&r.kind, ExprKind::Name(s) if s == "super")))
    };
    let taken = |e: &mut Expr| std::mem::replace(e, Expr::new(ExprKind::Nil, span));
    let call = match &mut e.kind {
        ExprKind::Try(TryKind::Forced, inner) => {
            if let ExprKind::ForceUnwrap(call) = &mut inner.kind
                && is_init(call)
            {
                **inner = taken(call);
            }
            return None;
        }
        ExprKind::Try(TryKind::Optional, call) if failable && is_init(call) => taken(call),
        _ => return None,
    };
    let stmt = |kind| Stmt { kind, span };
    let call = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(call)), span);
    let callee = Callee::Name(NO_VALUE.into(), span);
    let none = ExprKind::Call { callee, args: Vec::new(), target: CallTarget::Unresolved };
    let none = stmt(StmtKind::Throw(Expr::new(none, span)));
    Some(StmtKind::DoCatch {
        throws: None,
        body: Block { stmts: vec![stmt(StmtKind::Expr(call))] },
        catches: vec![CatchClause {
            ty: None,
            pattern: None,
            guard: None,
            body: Block { stmts: vec![none] },
            span,
            cast: None,
        }],
        error_var: String::new(),
    })
}

/// Whether there is a `return nil` in `b`.
fn returns_nil(b: &mut Block) -> bool {
    b.stmts.iter_mut().any(|s| {
        let mut found = matches!(&s.kind, StmtKind::Return(Some(Expr { kind: ExprKind::Nil, .. })));
        if !matches!(s.kind, StmtKind::LocalFunc(_)) {
            crate::sema::holds::inner_blocks(s, &mut |b| found |= returns_nil(b));
        }
        found
    })
}

/// Makes `return nil` in the body of an initializer `init?` throw, which
/// already gives up `self` whatever properties it has. In another one it is
/// an error.
fn return_nil(b: &mut Block, failable: bool) -> Result<()> {
    let give_up = |span: Span| {
        let callee = Callee::Name(NO_VALUE.into(), span);
        let call = ExprKind::Call { callee, args: Vec::new(), target: CallTarget::Unresolved };
        StmtKind::Throw(Expr::new(call, span))
    };
    for s in &mut b.stmts {
        match &mut s.kind {
            StmtKind::Return(Some(Expr { kind: ExprKind::Nil, .. })) => {
                if !failable {
                    return Err(Diagnostic::error(s.span, "only a failable initializer can return 'nil'"));
                }
                s.kind = give_up(s.span);
            }
            StmtKind::LocalFunc(_) => continue,
            StmtKind::Expr(e) => {
                if let Some(kind) = delegation(e, failable) {
                    s.kind = kind;
                }
                continue;
            }
            StmtKind::DoCatch { body, catches, .. } => {
                let gives_up = returns_nil(body);
                return_nil(body, failable)?;
                for c in catches.iter_mut() {
                    return_nil(&mut c.body, failable)?;
                }
                // (None of the clauses is for that.)
                if gives_up && !catches.is_empty() {
                    let body = Block { stmts: vec![Stmt { kind: give_up(s.span), span: s.span }] };
                    let ty = Some(named_type(NO_VALUE, s.span));
                    catches.insert(0, CatchClause { ty, pattern: None, guard: None, body, span: s.span, cast: None });
                }
                continue;
            }
            _ => {}
        }
        let mut r = Ok(());
        crate::sema::holds::inner_blocks(s, &mut |b| {
            if r.is_ok() {
                r = return_nil(b, failable);
            }
        });
        r?;
    }
    Ok(())
}

/// How many wrappers are around `$value` in `e`, as in
/// `A(wrappedValue: B(wrappedValue: $value))`.
fn wrapper_layers(e: &Expr) -> usize {
    match &e.kind {
        ExprKind::Call { args, .. } => 1 + args.first().map_or(0, |a| wrapper_layers(&a.value)),
        _ => 0,
    }
}

/// Turns the first `self.name = v` on each way through `b` into
/// `self._name = value`, where `v` stands for `$value`, and the others into
/// `self._name.wrappedValue = v`. `name` alone means something else if
/// `hidden`. `done`: whether there was one before.
fn start_with(b: &mut Block, name: &str, value: &Expr, hidden: bool, done: &mut bool) {
    fn replace(e: &mut Expr, v: &Expr) {
        match &mut e.kind {
            ExprKind::Call { args, .. } => replace(&mut args[0].value, v),
            _ => *e = v.clone(),
        }
    }
    let mut hidden = hidden;
    for s in &mut b.stmts {
        match &mut s.kind {
            StmtKind::VarDecl { name: n, .. } => hidden |= n == name,
            StmtKind::Assign { target, op, value: v } => {
                let is_it = match &target.kind {
                    ExprKind::Member(x, n, _) => n == name && matches!(x.kind, ExprKind::SelfRef),
                    ExprKind::Name(n) => n == name && !hidden,
                    _ => false,
                };
                if !is_it {
                    continue;
                }
                let own = Expr::new(ExprKind::SelfRef, target.span);
                let kept = Expr::new(ExprKind::Member(Box::new(own), format!("_{name}"), target.span), target.span);
                if *done || *op != AssignOp::Assign {
                    // (Each has its own place: that says which one a change
                    // is for.)
                    let mut whole = kept;
                    for k in 0..wrapper_layers(value) {
                        let span = Span::new(target.span.start, target.span.end + k);
                        whole = Expr::new(ExprKind::Member(Box::new(whole), "wrappedValue".into(), span), span);
                    }
                    *target = whole;
                } else {
                    let mut new = value.clone();
                    replace(&mut new, v);
                    s.kind = StmtKind::Assign { target: kept, op: AssignOp::Assign, value: new };
                    *done = true;
                }
            }
            StmtKind::If { then, els, .. } => {
                let mut other = *done;
                start_with(then, name, value, hidden, done);
                if let Some(els) = els {
                    start_with(els, name, value, hidden, &mut other);
                }
                *done |= other;
            }
            StmtKind::Switch { cases, .. } => {
                let before = *done;
                for c in cases {
                    let mut one = before;
                    start_with(&mut c.body, name, value, hidden, &mut one);
                    *done |= one;
                }
            }
            StmtKind::Guard { els: b, .. }
            | StmtKind::Block(b)
            | StmtKind::While { body: b, .. }
            | StmtKind::RepeatWhile { body: b, .. }
            | StmtKind::ForRange { body: b, .. }
            | StmtKind::ForEach { body: b, .. } => start_with(b, name, value, hidden, done),
            StmtKind::DoCatch { body, catches, .. } => {
                let before = *done;
                start_with(body, name, value, hidden, done);
                for c in catches {
                    let mut one = before;
                    start_with(&mut c.body, name, value, hidden, &mut one);
                    *done |= one;
                }
            }
            _ => {}
        }
    }
}

/// `t` as tokens, if it is a name or made of arrays of one.
fn type_tokens(t: &TypeRef) -> Option<Vec<Token>> {
    let mut out = wrappers::quote("[ x ]", t.span);
    match &t.kind {
        TypeRefKind::Name(n) => {
            out[1].tok = Tok::Ident(n.clone());
            Some(vec![out.remove(1)])
        }
        TypeRefKind::Array(x) => {
            out.splice(1..2, type_tokens(x)?);
            Some(out)
        }
        _ => None,
    }
}

/// The function that stands for the calls of an initializer `init?`:
/// `static func $init(x: Int) -> Self? { do { return try Self(x: x) } catch { return nil } }`.
pub fn failable_factory(
    params: &[Param],
    throws: Option<&Option<TypeRef>>,
    forced: bool,
    is_async: bool,
    requires: &[Requirement],
    span: Span,
    end: Span,
) -> Result<FuncDecl> {
    let expr = |kind| Expr::new(kind, span);
    let mut args = Vec::new();
    for p in params {
        if p.variadic {
            return Err(Diagnostic::error(p.span, "variadic parameters of 'init?' are not supported yet"));
        }
        let name = expr(ExprKind::Name(p.name.clone()));
        let value = if p.inout {
            expr(ExprKind::InOut(Box::new(name)))
        } else if p.autoclosure {
            let callee = Callee::Name(p.name.clone(), span);
            expr(ExprKind::Call { callee, args: Vec::new(), target: CallTarget::Unresolved })
        } else {
            name
        };
        args.push(Arg { label: p.label.clone(), value });
    }
    let make = ExprKind::Call { callee: Callee::Name("Self".into(), span), args, target: CallTarget::Unresolved };
    let make = if is_async { ExprKind::Await(Box::new(expr(make))) } else { make };
    let made = expr(ExprKind::Try(TryKind::Plain, Box::new(expr(make))));
    let stmt = |kind| Stmt { kind, span };
    let catch = CatchClause {
        ty: throws.map(|_| named_type(NO_VALUE, span)),
        pattern: None,
        guard: None,
        body: Block { stmts: vec![stmt(StmtKind::Return(Some(expr(ExprKind::Nil))))] },
        span,
        cast: None,
    };
    let body = Block { stmts: vec![stmt(StmtKind::Return(Some(made)))] };
    let ret = TypeRef { kind: TypeRefKind::Optional(Box::new(named_type("Self", span)), forced), span };
    Ok(FuncDecl {
        body_end: None,
        is_override: false,
        consuming: false,
        throws: throws.cloned(),
        extern_c: None,
        is_async,
        mutating: false,
        kind: FuncKind::Static,
        symbol: String::new(),
        name: FAILABLE.into(),
        name_span: span,
        generics: Vec::new(),
        requires: requires.to_vec(),
        params: params.to_vec(),
        ret: Some(ret),
        body: Block {
            stmts: vec![stmt(StmtKind::DoCatch { throws: None, body, catches: vec![catch], error_var: String::new() })],
        },
        span: span.to(end),
    })
}

/// The parameters of the memberwise initializer of a struct with `fields`,
/// whose types are all written.
pub fn memberwise_params(fields: &[FieldDecl]) -> Vec<Param> {
    memberwise_init(fields, Span::default()).params
}

/// The memberwise initializer of a noncopyable struct, written out (the
/// type is represented like a class, which has none).
fn memberwise_init(fields: &[FieldDecl], span: Span) -> FuncDecl {
    let mut params = Vec::new();
    let mut stmts = Vec::new();
    for f in fields {
        if f.name == DISCARDED || (f.default.is_some() && !f.mutable) {
            continue;
        }
        let Some(ty) = f.ty.clone() else { continue };
        params.push(Param {
            label: Some(f.name.clone()),
            name: f.name.clone(),
            default: f.default.clone().or_else(|| {
                let starts_nil = f.mutable && matches!(ty.kind, TypeRefKind::Optional(_, _));
                starts_nil.then(|| Expr::new(ExprKind::Nil, f.span))
            }),
            ty,
            span: f.span,
            inout: false,
            convention: ParamConvention::Default,
            escaping: false,
            variadic: false,
            autoclosure: false,
        });
        let target =
            Expr::new(ExprKind::Member(Box::new(Expr::new(ExprKind::SelfRef, f.span)), f.name.clone(), f.span), f.span);
        let value = Expr::new(ExprKind::Name(f.name.clone()), f.span);
        stmts.push(Stmt { kind: StmtKind::Assign { target, op: AssignOp::Assign, value }, span: f.span });
    }
    FuncDecl {
        body_end: None,
        is_override: false,
        consuming: false,
        throws: None,
        extern_c: None,
        is_async: false,
        mutating: true,
        kind: FuncKind::Init,
        symbol: String::new(),
        name: "init".into(),
        name_span: span,
        generics: Vec::new(),
        requires: Vec::new(),
        params,
        ret: None,
        body: Block { stmts },
        span,
    }
}

/// Whether `p` binds a name of `first` with `var` that `first` binds with
/// `let` (`Some(true)`), or the other way round.
fn binds_otherwise(first: &Pattern, p: &Pattern) -> Option<bool> {
    fn kinds(p: &Pattern, out: &mut Vec<(String, bool)>) {
        match &p.kind {
            PatternKind::Bind { name, mutable, .. } => out.push((name.clone(), *mutable)),
            PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter().for_each(|(_, sp)| kinds(sp, out)),
            PatternKind::OptionalSome(sub) | PatternKind::Cast(sub, ..) => kinds(sub, out),
            PatternKind::Tuple(elems) => elems.iter().for_each(|x| kinds(x, out)),
            _ => {}
        }
    }
    let (mut before, mut now) = (Vec::new(), Vec::new());
    kinds(first, &mut before);
    kinds(p, &mut now);
    now.into_iter().find(|(n, var)| before.iter().any(|(m, other)| m == n && other != var)).map(|(_, var)| var)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lexer::lex;

    fn parse_src(s: &str) -> Result<Program> {
        parse(lex(s)?)
    }

    #[test]
    fn precedence() {
        let p = parse_src("let x = 1 + 2 * 3").unwrap();
        let Item::Stmt(Stmt { kind: StmtKind::VarDecl { init: Some(e), .. }, .. }) = &p.items[0] else { panic!() };
        assert!(
            matches!(&e.kind, ExprKind::Binary(BinOp::Add, _, r) if matches!(r.kind, ExprKind::Binary(BinOp::Mul, ..)))
        );
    }

    #[test]
    fn statements_need_separators() {
        assert!(parse_src("let x = 1 let y = 2").is_err());
        assert!(parse_src("let x = 1; let y = 2").is_ok());
    }

    #[test]
    fn non_associative_comparison() {
        assert!(parse_src("let b = 1 < 2 < 3").is_err());
    }
}
