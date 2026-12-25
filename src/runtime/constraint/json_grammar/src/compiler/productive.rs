//! The checks that make a grammar usable for predicting tokens.

use super::Compiler;
use crate::error::{Result, empty, invalid};
use crate::grammar::{ARGUMENTS, Grammar, LEAF};
use crate::matcher;

impl Compiler<'_> {
    /// Completes the grammar with `root`. Native parameters need the same
    /// check as JSON: an impossible required field could otherwise admit its
    /// tag and then dead-end.
    pub(super) fn finish(self, root: u32, prompt: String) -> Result<Grammar> {
        let mut grammar = self.rules.into_grammar();
        grammar.root = root;
        grammar.prompt = prompt;
        let known = Known::new(&grammar);
        refuse_idle_cycles(&grammar, &known)?;
        // A recursive schema must have a finite witness.
        if !known.productive[root as usize] {
            return empty("schema has no finite value");
        }
        // Discard impossible alternatives before they can admit dead prefixes.
        let mut rules = std::mem::take(&mut grammar.rules);
        for rule in &mut rules {
            rule.retain(|sequence| sequence.iter().all(|&s| known.is_productive(&grammar, s)));
        }
        grammar.rules = rules;
        matcher::start(&grammar)?;
        Ok(grammar)
    }
}

/// Which rules have a finite value, and which admit the empty one.
struct Known {
    productive: Vec<bool>,
    nullable: Vec<bool>,
}

impl Known {
    fn new(grammar: &Grammar) -> Self {
        let count = grammar.rules.len();
        let mut known = Self { productive: vec![false; count], nullable: vec![false; count] };
        let mut changed = true;
        while changed {
            changed = false;
            for (id, rule) in grammar.rules.iter().enumerate() {
                for sequence in rule {
                    if !known.productive[id]
                        && sequence.iter().all(|&s| known.is_productive(grammar, s))
                    {
                        known.productive[id] = true;
                        changed = true;
                    }
                    if !known.nullable[id]
                        && sequence.iter().all(|&s| known.is_nullable(grammar, s))
                    {
                        known.nullable[id] = true;
                        changed = true;
                    }
                }
            }
        }
        known
    }

    fn is_productive(&self, grammar: &Grammar, symbol: u32) -> bool {
        if symbol & LEAF != 0 {
            return true;
        }
        if symbol & ARGUMENTS == 0 {
            return self.productive[symbol as usize];
        }
        let set = grammar.arguments(symbol);
        set.members.iter().enumerate().all(|(i, &member)| {
            set.required[i / 64] >> (i % 64) & 1 == 0 || self.productive[member as usize]
        })
    }

    fn is_nullable(&self, grammar: &Grammar, symbol: u32) -> bool {
        if symbol & LEAF != 0 {
            return false;
        }
        if symbol & ARGUMENTS == 0 {
            return self.nullable[symbol as usize];
        }
        // Every member starts with a nonempty native parameter tag.
        grammar.arguments(symbol).required.iter().all(|&word| word == 0)
    }
}

/// Refuses rules that recurse without first consuming input. The walk keeps
/// its own stack, since rules can chain as long as a schema is wide.
fn refuse_idle_cycles(grammar: &Grammar, known: &Known) -> Result<()> {
    #[derive(Clone, Copy, PartialEq)]
    enum Visit {
        New,
        Open,
        Done,
    }
    let first_rules = |id: u32| {
        let mut first = Vec::new();
        for sequence in &grammar.rules[id as usize] {
            for &symbol in sequence {
                if symbol & LEAF != 0 {
                    break;
                }
                if symbol & ARGUMENTS != 0 {
                    first.extend_from_slice(&grammar.arguments(symbol).members);
                } else {
                    first.push(symbol);
                }
                if !known.is_nullable(grammar, symbol) {
                    break;
                }
            }
        }
        first.into_iter()
    };
    let mut visits = vec![Visit::New; grammar.rules.len()];
    let mut open = Vec::new();
    for id in 0..grammar.rules.len() as u32 {
        if visits[id as usize] != Visit::New {
            continue;
        }
        visits[id as usize] = Visit::Open;
        open.push((id, first_rules(id)));
        while let Some((current, next)) = open.last_mut() {
            let Some(next) = next.next() else {
                visits[*current as usize] = Visit::Done;
                open.pop();
                continue;
            };
            match visits[next as usize] {
                Visit::Open => return invalid("reference cycle does not consume input"),
                Visit::Done => {}
                Visit::New => {
                    visits[next as usize] = Visit::Open;
                    open.push((next, first_rules(next)));
                }
            }
        }
    }
    Ok(())
}
