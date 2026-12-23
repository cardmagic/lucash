//! Explicit, resource-bounded post-order traversal. The recursive 100-depth
//! API remains the default and provides an independent shallow reference.
use super::{Operation, PackedTerms, REWRITE_CACHE, Request, Shape, TermKey};
use crate::packed_terms::MAX_DEEP_DEPTH;

/// The most work entries that one step pushes: a finish step and three children.
const STEP_WORK: usize = 4;
type Completed = (u32, u32);
enum Step {
    Visit(Request),
    Finish(Request, TermKey),
    Replacement,
}

impl PackedTerms {
    /// Shift with an explicit, bounded iterative structural traversal.
    /// A limit above [`MAX_DEEP_DEPTH`] is clamped to it.
    pub fn lift_deep_bounded(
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
        self.iterative(
            Request {
                id,
                cutoff,
                operation: Operation::Lift(amount),
                recursion: 0,
                limit: limit.min(MAX_DEEP_DEPTH),
            },
            fuel,
        )
    }

    /// Substitute with an explicit, bounded iterative structural traversal.
    /// A limit above [`MAX_DEEP_DEPTH`] is clamped to it.
    pub fn substitute_deep_bounded(
        &mut self,
        id: u32,
        params: [u32; 2],
        fuel: &mut u64,
    ) -> Result<u32, String> {
        let [replacement, limit] = params;
        self.row(replacement)?;
        self.iterative(
            Request {
                id,
                cutoff: 0,
                operation: Operation::Substitute(replacement),
                recursion: 0,
                limit: limit.min(MAX_DEEP_DEPTH),
            },
            fuel,
        )
    }

    /// Bounded postorder traversal using explicit work and result stacks. The
    /// stacks grow with the visited structure, up to a bound from the clamped limit.
    fn iterative(&mut self, initial: Request, fuel: &mut u64) -> Result<u32, String> {
        let levels = usize::try_from(initial.limit).map_err(|_| "depth")?;
        let bound = (levels + 1) * STEP_WORK;
        let mut pending = Vec::new();
        let mut completed = Vec::new();
        reserve_step(&mut pending, &mut completed)?;
        pending.push(Step::Visit(initial));
        while let Some(step) = pending.pop() {
            reserve_step(&mut pending, &mut completed)?;
            match step {
                Step::Visit(request) => {
                    self.iterative_visit(request, fuel, (&mut pending, &mut completed))?;
                }
                Step::Finish(request, key) => {
                    let result = self.iterative_finish(request, key, &mut completed)?;
                    completed.push(result);
                }
                Step::Replacement => {
                    let (id, depth) = completed.pop().ok_or("missing replacement result")?;
                    completed.push((id, depth + 1));
                }
            }
            if pending.len() > bound || completed.len() > bound {
                return Err("rewrite stack bound exceeded".into());
            }
        }
        let [(id, _)] = completed.as_slice() else {
            return Err("invalid rewrite result stack".into());
        };
        Ok(*id)
    }

    fn iterative_visit(
        &mut self,
        request: Request,
        fuel: &mut u64,
        stacks: (&mut Vec<Step>, &mut Vec<Completed>),
    ) -> Result<(), String> {
        let (pending, completed) = stacks;
        *fuel = fuel.checked_sub(1).ok_or("structural fuel exhausted")?;
        if request.recursion >= request.limit {
            return Err("structural recursion limit exceeded".into());
        }
        let term = self.row(request.id)?;
        if term.free_depth <= request.cutoff {
            completed.push((request.id, 1));
            return Ok(());
        }
        if term.key.shape == Shape::Variable {
            if let Operation::Substitute(replacement) = request.operation
                && term.key.fields.first() == Some(&request.cutoff)
                && request.cutoff != 0
            {
                pending.push(Step::Replacement);
                pending.push(Step::Visit(Request {
                    id: replacement,
                    cutoff: 0,
                    operation: Operation::Lift(request.cutoff),
                    recursion: request.recursion + 1,
                    limit: request.limit,
                }));
            } else {
                completed.push(self.variable(term.key, request, fuel)?);
            }
            return Ok(());
        }
        let cache = (request.id, request.operation, request.cutoff);
        if let Some(&(result, depth)) = self.rewrites.get(&cache) {
            if depth > request.limit - request.recursion {
                return Err("structural recursion limit exceeded".into());
            }
            completed.push((result, depth));
            return Ok(());
        }
        enqueue_children(request, term.key, pending)
    }

    fn iterative_finish(
        &mut self,
        request: Request,
        mut key: TermKey,
        completed: &mut Vec<Completed>,
    ) -> Result<Completed, String> {
        let Shape::Composite { edges, .. } = key.shape else {
            return Err("invalid composite result".into());
        };
        let original = key;
        let mut depth = 1;
        let [first, second, third] = &mut key.fields;
        for (bit, field) in [(2, second), (4, third), (1, first)] {
            if edges & bit == 0 {
                continue;
            }
            let (result, child_depth) = completed.pop().ok_or("missing child rewrite result")?;
            *field = result;
            depth = depth.max(child_depth + 1);
        }
        let result = if key == original {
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
        self.rewrites.insert(
            (request.id, request.operation, request.cutoff),
            (result, depth),
        );
        Ok((result, depth))
    }
}

/// Reserves fallibly for everything that one step can push onto either stack.
fn reserve_step(pending: &mut Vec<Step>, completed: &mut Vec<Completed>) -> Result<(), String> {
    pending
        .try_reserve(STEP_WORK)
        .map_err(|_| "rewrite work stack allocation failed")?;
    completed
        .try_reserve(1)
        .map_err(|_| "rewrite result stack allocation failed")?;
    Ok(())
}

fn enqueue_children(request: Request, key: TermKey, pending: &mut Vec<Step>) -> Result<(), String> {
    let Shape::Composite { edges, binders } = key.shape else {
        return Err("invalid open opaque row".into());
    };
    pending.push(Step::Finish(request, key));
    let [first, second, third] = key.fields;
    for (bit, id) in [(2, second), (4, third), (1, first)] {
        if edges & bit == 0 {
            continue;
        }
        let cutoff = request
            .cutoff
            .checked_add(u32::from(binders & bit != 0))
            .ok_or("cutoff overflow")?;
        pending.push(Step::Visit(Request {
            id,
            cutoff,
            operation: request.operation,
            recursion: request.recursion + 1,
            limit: request.limit,
        }));
    }
    Ok(())
}

#[cfg(test)]
mod tests;
