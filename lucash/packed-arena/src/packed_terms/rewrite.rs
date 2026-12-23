//! Exact structural rewrites; neither reduction nor a proof verdict.

use super::{MAX_DEPTH, Operation, PackedTerms, REWRITE_CACHE, Shape, TermKey};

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
    /// A limit above [`MAX_DEPTH`] is clamped to it.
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
        .map(|(id, _)| id)
    }

    /// Substitute a term for a binder, lowering higher free variable indices.
    pub fn substitute(&mut self, id: u32, replacement: u32, fuel: &mut u64) -> Result<u32, String> {
        self.substitute_bounded(id, [replacement, MAX_DEPTH], fuel)
    }

    /// Substitute with an explicit stricter recursion ceiling from the caller.
    /// A limit above [`MAX_DEPTH`] is clamped to it.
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
        .map(|(id, _)| id)
    }

    fn rewrite(&mut self, request: Request, fuel: &mut u64) -> Result<(u32, u32), String> {
        *fuel = fuel.checked_sub(1).ok_or("structural fuel exhausted")?;
        if request.recursion >= request.limit {
            return Err(String::from("structural recursion limit exceeded"));
        }
        let term = self.row(request.id)?;
        if term.free_depth <= request.cutoff {
            return Ok((request.id, 1));
        }
        if term.key.shape == Shape::Variable {
            return self.variable(term.key, request, fuel);
        }
        let cache = (request.id, request.operation, request.cutoff);
        if let Some(&(result, depth)) = self.rewrites.get(&cache) {
            if depth > request.limit - request.recursion {
                return Err(String::from("structural recursion limit exceeded"));
            }
            return Ok((result, depth));
        }
        let (key, depth) = self.children(term.key, request, fuel)?;
        let result = if key == term.key {
            request.id
        } else {
            self.intern(key)?
        };
        self.rewrites
            .try_reserve(1)
            .map_err(|_| "packed rewrite cache allocation failed")?;
        if self.rewrite_count() >= REWRITE_CACHE {
            self.clear_rewrites();
        }
        self.rewrites.insert(cache, (result, depth));
        Ok((result, depth))
    }

    fn variable(
        &mut self,
        mut key: TermKey,
        request: Request,
        fuel: &mut u64,
    ) -> Result<(u32, u32), String> {
        let [index, _, _] = key.fields;
        let shifted = match request.operation {
            Operation::Lift(amount) => index.checked_add(amount).ok_or("binder shift overflow")?,
            Operation::Substitute(replacement) if index == request.cutoff => {
                if request.cutoff == 0 {
                    return Ok((replacement, 1));
                }
                return self
                    .rewrite(
                        Request {
                            id: replacement,
                            cutoff: 0,
                            operation: Operation::Lift(request.cutoff),
                            recursion: request.recursion + 1,
                            limit: request.limit,
                        },
                        fuel,
                    )
                    .map(|(id, depth)| (id, depth + 1));
            }
            Operation::Substitute(_) => index.checked_sub(1).ok_or("binder lower underflow")?,
        };
        key.fields = [shifted, 0, 0];
        self.intern(key).map(|id| (id, 1))
    }

    fn children(
        &mut self,
        mut key: TermKey,
        request: Request,
        fuel: &mut u64,
    ) -> Result<(TermKey, u32), String> {
        let Shape::Composite { edges, binders } = key.shape else {
            return Err(String::from("invalid open opaque row"));
        };
        let [mut first, mut second, mut third] = key.fields;
        let mut depth = 1;
        for (field, value) in [(0, &mut first), (2, &mut third), (1, &mut second)] {
            let bit = 1 << field;
            if edges & bit == 0 {
                continue;
            }
            let cutoff = request
                .cutoff
                .checked_add(u32::from(binders & bit != 0))
                .ok_or("cutoff overflow")?;
            let (result, child_depth) = self.rewrite(
                Request {
                    id: *value,
                    cutoff,
                    operation: request.operation,
                    recursion: request.recursion + 1,
                    limit: request.limit,
                },
                fuel,
            )?;
            *value = result;
            depth = depth.max(child_depth + 1);
        }
        key.fields = [first, second, third];
        Ok((key, depth))
    }
}

mod iterative;
