//! Exact structural rewrites; neither reduction nor a proof verdict.

use super::{Operation, PackedTerms, REWRITE_CACHE, Shape, TermKey};

const MAX_DEPTH: u32 = 100;

#[derive(Clone, Copy)]
struct Request {
    id: u32,
    cutoff: u32,
    operation: Operation,
    recursion: u32,
    limit: u32,
}

impl PackedTerms {
    /// Shift free variables at/above cutoff, paying one fuel unit per visit.
    pub fn lift(&mut self, id: u32, shift: [u32; 2], fuel: &mut u64) -> Result<u32, String> {
        let [cutoff, amount] = shift;
        self.lift_bounded(id, [cutoff, amount, MAX_DEPTH], fuel)
    }

    /// Shift with an explicit stricter recursion ceiling from the caller.
    pub fn lift_bounded(
        &mut self,
        id: u32,
        shift: [u32; 3],
        fuel: &mut u64,
    ) -> Result<u32, String> {
        let [cutoff, amount, limit] = shift;
        if amount == 0 {
            self.row(id)?;
            return Ok(id);
        }
        self.rewrite(
            Request {
                id,
                cutoff,
                operation: Operation::Lift(amount),
                recursion: 0,
                limit: limit.min(MAX_DEPTH),
            },
            fuel,
        )
    }

    /// Substitute a term for a binder, lowering higher free variable indices.
    pub fn substitute(&mut self, id: u32, replacement: u32, fuel: &mut u64) -> Result<u32, String> {
        self.substitute_bounded(id, [replacement, MAX_DEPTH], fuel)
    }

    /// Substitute with an explicit stricter recursion ceiling from the caller.
    pub fn substitute_bounded(
        &mut self,
        id: u32,
        replacement: [u32; 2],
        fuel: &mut u64,
    ) -> Result<u32, String> {
        let [replacement, limit] = replacement;
        self.row(replacement)?;
        self.rewrite(
            Request {
                id,
                cutoff: 0,
                operation: Operation::Substitute(replacement),
                recursion: 0,
                limit: limit.min(MAX_DEPTH),
            },
            fuel,
        )
    }

    fn rewrite(&mut self, request: Request, fuel: &mut u64) -> Result<u32, String> {
        *fuel = fuel.checked_sub(1).ok_or("structural fuel exhausted")?;
        if request.recursion >= request.limit {
            return Err(String::from("structural recursion limit exceeded"));
        }
        let term = self.row(request.id)?;
        if term.free_depth <= request.cutoff {
            return Ok(request.id);
        }
        if term.key.shape == Shape::Variable {
            return self.variable(term.key, request, fuel);
        }
        let cache = (request.id, request.operation, request.cutoff);
        if let Some(result) = self.rewrites.get(&cache) {
            return Ok(*result);
        }
        let key = self.children(term.key, request, fuel)?;
        let result = if key == term.key {
            request.id
        } else {
            self.intern(key)?
        };
        if self.rewrite_count() >= REWRITE_CACHE {
            self.clear_rewrites();
        }
        self.rewrites.insert(cache, result);
        Ok(result)
    }

    fn variable(
        &mut self,
        mut key: TermKey,
        request: Request,
        fuel: &mut u64,
    ) -> Result<u32, String> {
        let [index, _, _] = key.fields;
        let shifted = match request.operation {
            Operation::Lift(amount) => index.checked_add(amount).ok_or("binder shift overflow")?,
            Operation::Substitute(replacement) if index == request.cutoff => {
                if request.cutoff == 0 {
                    return Ok(replacement);
                }
                return self.rewrite(
                    Request {
                        id: replacement,
                        cutoff: 0,
                        operation: Operation::Lift(request.cutoff),
                        recursion: request.recursion + 1,
                        limit: request.limit,
                    },
                    fuel,
                );
            }
            Operation::Substitute(_) => index.checked_sub(1).ok_or("binder lower underflow")?,
        };
        key.fields = [shifted, 0, 0];
        self.intern(key)
    }

    fn children(
        &mut self,
        mut key: TermKey,
        request: Request,
        fuel: &mut u64,
    ) -> Result<TermKey, String> {
        let Shape::Composite { edges, binders } = key.shape else {
            return Err(String::from("invalid open opaque row"));
        };
        let [mut first, mut second, mut third] = key.fields;
        for (field, value) in [(0, &mut first), (2, &mut third), (1, &mut second)] {
            let bit = 1 << field;
            if edges & bit == 0 {
                continue;
            }
            let cutoff = request
                .cutoff
                .checked_add(u32::from(binders & bit != 0))
                .ok_or("cutoff overflow")?;
            *value = self.rewrite(
                Request {
                    id: *value,
                    cutoff,
                    operation: request.operation,
                    recursion: request.recursion + 1,
                    limit: request.limit,
                },
                fuel,
            )?;
        }
        key.fields = [first, second, third];
        Ok(key)
    }
}
