use std::collections::HashMap;

use crate::hfs::{Expression, Operation, StackBlockExpression, VALID_STACK_KEYWORDS};

#[derive(Debug, PartialEq, Clone)]
pub enum Insertable {
    StackKeyword(String),
    Fresh,
}

#[derive(Debug, Clone)]
pub enum Correction {
    Insert { before: usize, with: Insertable },
    Replace { pos: usize, with: Insertable },
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Val {
    Pre(u16),
    Fresh(u32),
}

#[derive(Clone)]
enum Step {
    Effect { pops: usize, pushes: usize },
    Keyword(String),
}

pub struct StackRepair {
    pre: Vec<String>,
    post: Vec<String>,
    body: Vec<StackBlockExpression>,
}
impl StackRepair {
    pub fn new(pre: Vec<String>, post: Vec<String>, body: Vec<StackBlockExpression>) -> Self {
        Self { pre, post, body }
    }

    fn alphabet() -> impl Iterator<Item = Insertable> {
        VALID_STACK_KEYWORDS
            .iter()
            .map(|k| Insertable::StackKeyword(k.to_string()))
            .chain(std::iter::once(Insertable::Fresh))
    }

    fn dfs(&self, min_pos: usize, budget: usize, edits: &mut Vec<Correction>) -> Option<Vec<Correction>> {
        if budget == 0 {
            return self.check(edits).then(|| edits.clone());
        }
        let n = self.body.len();
        for pos in min_pos..=n {
            for with in Self::alphabet() {
                edits.push(Correction::Insert { before: pos, with: with.clone() });
                if let Some(r) = self.dfs(pos, budget - 1, edits) {
                    return Some(r);
                }
                edits.pop();

                if pos < n
                    && matches!(self.body[pos], StackBlockExpression::StackKeyword(..))
                    && matches!(with, Insertable::StackKeyword(_))
                {
                    edits.push(Correction::Replace { pos, with: with.clone() });
                    if let Some(r) = self.dfs(pos + 1, budget - 1, edits) {
                        return Some(r);
                    }
                    edits.pop();
                }
            }
        }
        None
    }

    fn lower(&self, edits: &[Correction]) -> Vec<Step> {
        let mut out = Vec::new();
        for i in 0..=self.body.len() {
            for e in edits {
                if let Correction::Insert { before, with } = e {
                    if *before == i {
                        out.push(match with {
                            Insertable::Fresh => Step::Effect { pops: 0, pushes: 1 },
                            Insertable::StackKeyword(k) => Step::Keyword(k.clone()),
                        });
                    }
                }
            }
            if i == self.body.len() {
                break;
            }
            let replaced = edits.iter().find_map(|e| match e {
                Correction::Replace { pos, with: Insertable::StackKeyword(k) } if *pos == i => Some(k.clone()),
                _ => None,
            });
            out.push(match (&self.body[i], replaced) {
                (StackBlockExpression::StackKeyword(..), Some(k)) => Step::Keyword(k),
                (StackBlockExpression::StackKeyword(k, _), None) => Step::Keyword(k.clone()),
                (StackBlockExpression::Expr(e, _), _) => {
                    let (pops, pushes) = expr_effect(e);
                    Step::Effect { pops, pushes }
                },
            });
        }
        out
    }

    fn check(&self, edits: &[Correction]) -> bool {
        let mut ids: HashMap<&str, u16> = HashMap::new();
        let mut stack: Vec<Val> = Vec::new();
        for s in &self.pre {
            let next = ids.len() as u16;
            let id = *ids.entry(s.as_str()).or_insert(next);
            stack.push(Val::Pre(id));
        }
        let mut fresh = 0u32;
        let mut new_fresh = || {
            fresh += 1;
            Val::Fresh(fresh)
        };

        for step in self.lower(edits) {
            match step {
                Step::Effect { pops, pushes } => {
                    if stack.len() < pops {
                        return false;
                    }
                    stack.truncate(stack.len() - pops);
                    for _ in 0..pushes {
                        stack.push(new_fresh())
                    }
                },
                Step::Keyword(k) => {
                    if apply_keyword(&k, &mut stack, &mut new_fresh).is_none() {
                        return false;
                    }
                },
            }
        }

        if stack.len() != self.post.len() {
            return false;
        }
        let mut bind: HashMap<&str, Val> = HashMap::new();
        for (sym, actual) in self.post.iter().zip(&stack) {
            if let Some(&id) = ids.get(sym.as_str()) {
                if *actual != Val::Pre(id) {
                    return false;
                }
            } else {
                if !matches!(actual, Val::Fresh(_)) {
                    return false;
                }
                if *bind.entry(sym.as_str()).or_insert(*actual) != *actual {
                    return false;
                }
            }
        }
        let mut vals: Vec<_> = bind.values().collect();
        let len = vals.len();
        vals.sort_by_key(|v| match v {
            Val::Fresh(n) => *n,
            _ => 0,
        });
        vals.dedup();
        vals.len() == len
    }

    pub fn search_for_correction(&self) -> Vec<Correction> {
        let mut edits = Vec::new();
        for budget in 0.. {
            if let Some(found) = self.dfs(0, budget, &mut edits) {
                return found;
            }
        }
        unreachable!()
    }
}

fn apply_keyword(kw: &str, st: &mut Vec<Val>, new_fresh: &mut impl FnMut() -> Val) -> Option<()> {
    let n = st.len();
    match kw {
        "@pop" => {
            st.pop()?;
        },
        "@dup" => st.push(*st.last()?),
        "@swap" => {
            if n < 2 {
                return None;
            }
            st.swap(n - 1, n - 2)
        },
        "@pop_all" => st.clear(),
        "@over" => {
            if n < 2 {
                return None;
            }
            st.push(st[n - 2])
        },
        "@rot" => {
            if n < 3 {
                return None;
            }
            st[n - 3..].rotate_left(1)
        },
        "@rrot" => {
            if n < 3 {
                return None;
            }
            st[n - 3..].rotate_right(1)
        },
        "@nip" => {
            if n < 2 {
                return None;
            }
            st.remove(n - 2);
        },
        "@tuck" => {
            if n < 2 {
                return None;
            }
            st.insert(n - 2, st[n - 1])
        },
        "@rev" => st.reverse(),
        "@depth" => st.push(new_fresh()),
        _ => return None,
    }
    Some(())
}

fn expr_effect(expr: &Expression) -> (usize, usize) {
    match expr {
        Expression::Operation(op) => match op {
            Operation::Not(_) | Operation::AddressOf(_) | Operation::Dereference(_) => (1, 1),
            _ => (2, 1),
        },
        Expression::Literal(_) => (0, 1),
        Expression::Identifier(_) => (0, 1),
        Expression::Tuple { .. } => (0, 1),
        Expression::ArrayLiteral { .. } => (0, 1),
        Expression::Parameter { .. } | Expression::ReturnValue(_) => {
            panic!("[internal error] found parameter and return value inside stack block in stack assistant")
        },
    }
}
