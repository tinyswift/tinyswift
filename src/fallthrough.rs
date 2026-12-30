//! `fallthrough` in a `switch`: the statements of the next case take its
//! place, so nothing after the parser knows of it. They would see this
//! case's variables there, so a case that uses such names is refused. As
//! selfhost/fallthrough.swift.

use crate::ast::{Block, Cond, ExprKind, Pattern, PatternKind, Stmt, StmtKind, SwitchCase};
use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::Token;
use crate::observers::mentions;

/// Whether `s` is `fallthrough`: the parser takes it for a name.
fn is_fallthrough(s: &Stmt) -> bool {
    matches!(&s.kind, StmtKind::Expr(e) if matches!(&e.kind, ExprKind::Name(n) if n == "fallthrough"))
}

/// Takes `fallthrough` out of the cases of a `switch` with these tokens.
pub fn expand(cases: &mut [SwitchCase], tokens: &[Token]) -> Result<()> {
    for i in (0..cases.len()).rev() {
        let (these, rest) = cases.split_at_mut(i + 1);
        let mut names = Vec::new();
        these[i].patterns.iter().for_each(|p| bound(p, &mut names));
        let next = rest.first().map(|case| {
            let mut binds = Vec::new();
            case.patterns.iter().for_each(|p| bound(p, &mut binds));
            Next { case, missing: binds.iter().find(|b| !names.contains(b)).cloned(), binds, tokens }
        });
        if let Some(next) = &next {
            names.retain(|n| !next.binds.contains(n));
        }
        block(&mut these[i].body, next.as_ref(), names, true)?;
    }
    Ok(())
}

/// The case that follows.
struct Next<'a> {
    case: &'a SwitchCase,
    /// The variables it declares, and one that this case does not.
    binds: Vec<String>,
    missing: Option<String>,
    tokens: &'a [Token],
}

impl Next<'_> {
    /// What `fallthrough` at `at` does, where `names` are declared.
    fn stmts(&self, names: &[String], at: Span) -> Result<Vec<Stmt>> {
        if let Some(name) = &self.missing {
            let text = format!("'fallthrough' from a case which doesn't bind variable '{name}'");
            return Err(Diagnostic::error(at, text));
        }
        let from = self.tokens.iter().position(|t| t.span.start >= self.case.span.end).unwrap_or(self.tokens.len());
        match names.iter().find(|n| mentions(&self.tokens[from..], n)) {
            Some(name) => Err(Diagnostic::error(
                at,
                format!(
                    "'fallthrough' to a case that uses the name '{name}', which this one declares, is not supported yet"
                ),
            )),
            None => Ok(self.case.body.stmts.clone()),
        }
    }
}

/// `outer`: `b` is all that its case does. `names` are declared around it.
fn block(b: &mut Block, next: Option<&Next>, mut names: Vec<String>, outer: bool) -> Result<()> {
    for k in 0..b.stmts.len() {
        if !is_fallthrough(&b.stmts[k]) {
            inside(&mut b.stmts[k], next, &names)?;
            declared(&b.stmts[k], &mut names);
            continue;
        }
        let at = b.stmts[k].span;
        let Some(next) = next else {
            return Err(Diagnostic::error(at, "'fallthrough' without a following 'case' or 'default' block"));
        };
        b.stmts.truncate(k);
        b.stmts.extend(next.stmts(&names, at)?);
        // What follows an `if` that falls through is not for the next case.
        if !outer
            && !matches!(
                b.stmts.last().map(|s| &s.kind),
                Some(StmtKind::Return(_) | StmtKind::Throw(_) | StmtKind::Break(_) | StmtKind::Continue(_))
            )
        {
            b.stmts.push(Stmt { kind: StmtKind::Break(None), span: at });
        }
        return Ok(());
    }
    Ok(())
}

fn inside(s: &mut Stmt, next: Option<&Next>, names: &[String]) -> Result<()> {
    let mut names = names.to_vec();
    match &mut s.kind {
        StmtKind::If { conds, then, els } => {
            els.iter_mut().try_for_each(|b| block(b, next, names.clone(), false))?;
            bound_by(conds, &mut names);
            block(then, next, names, false)
        }
        StmtKind::Guard { els, .. } => block(els, next, names, false),
        StmtKind::Block(b) => block(b, next, names, false),
        StmtKind::DoCatch { body, catches, .. } => {
            block(body, next, names.clone(), false)?;
            catches.iter_mut().try_for_each(|c| {
                let mut names = names.clone();
                match &c.pattern {
                    Some(p) => bound(p, &mut names),
                    None => names.push("error".into()),
                }
                block(&mut c.body, next, names, false)
            })
        }
        _ => Ok(()),
    }
}

/// Adds the names that `s` declares for the statements after it.
fn declared(s: &Stmt, out: &mut Vec<String>) {
    match &s.kind {
        StmtKind::VarDecl { name, .. } => out.push(name.clone()),
        StmtKind::TupleDecl { names, .. } => out.extend(names.iter().flatten().map(|n| n.0.clone())),
        StmtKind::Guard { conds, .. } => bound_by(conds, out),
        StmtKind::LocalFunc(f) => out.push(f.name.clone()),
        _ => {}
    }
}

fn bound_by(conds: &[Cond], out: &mut Vec<String>) {
    for c in conds {
        match c {
            Cond::Expr(_) => {}
            Cond::Let { name, .. } => out.push(name.clone()),
            Cond::Case { pattern, .. } => bound(pattern, out),
        }
    }
}

/// Adds the names that `p` declares.
fn bound(p: &Pattern, out: &mut Vec<String>) {
    match &p.kind {
        PatternKind::Bind { name, .. } => out.push(name.clone()),
        PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter().for_each(|(_, p)| bound(p, out)),
        PatternKind::OptionalSome(p) | PatternKind::Cast(p, ..) => bound(p, out),
        PatternKind::Tuple(ps) => ps.iter().for_each(|p| bound(p, out)),
        _ => {}
    }
}
