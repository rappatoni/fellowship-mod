//! Persistent lists, newest first: the hypotheses, conclusions and variables of a goal share
//! their tails with the goal they were made from (kernel/PLAN.md section 8).

use std::sync::Arc;

pub struct List<T>(Option<Arc<Node<T>>>);

struct Node<T> {
    head: T,
    tail: List<T>,
    len: usize,
}

impl<T> Clone for List<T> {
    fn clone(&self) -> Self {
        List(self.0.clone())
    }
}

impl<T> Default for List<T> {
    fn default() -> Self {
        List(None)
    }
}

impl<T> List<T> {
    pub fn new() -> Self {
        List(None)
    }

    /// The list with `x` in front.
    pub fn push(&self, x: T) -> Self {
        let len = self.len().saturating_add(1);
        List(Some(Arc::new(Node { head: x, tail: self.clone(), len })))
    }

    pub fn len(&self) -> usize {
        self.0.as_ref().map_or(0, |n| n.len)
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_none()
    }

    /// Newest first.
    pub fn iter(&self) -> Iter<'_, T> {
        Iter(self.0.as_deref())
    }
}

/// Dropped one node at a time: a long list must not exhaust the stack.
impl<T> Drop for List<T> {
    fn drop(&mut self) {
        let mut next = self.0.take();
        while let Some(node) = next {
            match Arc::try_unwrap(node) {
                Ok(mut n) => next = n.tail.0.take(),
                Err(_) => break,
            }
        }
    }
}

pub struct Iter<'a, T>(Option<&'a Node<T>>);

impl<'a, T> Iterator for Iter<'a, T> {
    type Item = &'a T;

    fn next(&mut self) -> Option<&'a T> {
        let n = self.0?;
        self.0 = n.tail.0.as_deref();
        Some(&n.head)
    }
}
