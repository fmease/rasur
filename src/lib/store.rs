use crate::{
    error::Error,
    feature::{Feature, Protected},
    span::Span,
};
use Default::default;
use std::cell::RefCell;

#[derive(Default)]
pub struct Store {
    pub errors: Buffer<Error>,
    pub features: Buffer<(Feature, Span, Protected)>,
}

impl Store {
    pub const fn sealed() -> Self {
        Self { errors: Buffer::sealed(), features: Buffer::sealed() }
    }

    pub(crate) fn feature(&self, feature: Feature, span: Span) {
        self.features.add((feature, span, feature.protected_if_unspecified()));
    }
}

pub struct Buffer<T> {
    raw: RawBuffer<T>,
}

impl<T> Buffer<T> {
    pub const fn sealed() -> Self {
        Self { raw: RawBuffer::Seal }
    }

    pub(crate) fn add(&self, item: T) {
        match &self.raw {
            RawBuffer::Seal => {}
            RawBuffer::Hold(items) => items.borrow_mut().push(item),
        }
    }

    pub(crate) fn extend(&self, other: Self) {
        let RawBuffer::Hold(this) = &self.raw else { return };
        let RawBuffer::Hold(that) = &other.raw else { return };
        this.borrow_mut().append(&mut *that.borrow_mut());
    }

    pub fn into_inner(self) -> Vec<T> {
        match self.raw {
            RawBuffer::Seal => Vec::new(),
            RawBuffer::Hold(items) => items.into_inner(),
        }
    }
}

impl<T> Default for Buffer<T> {
    fn default() -> Self {
        Self { raw: RawBuffer::Hold(default()) }
    }
}

impl<T> IntoIterator for Buffer<T> {
    type Item = T;
    type IntoIter = std::vec::IntoIter<T>;

    fn into_iter(self) -> Self::IntoIter {
        self.into_inner().into_iter()
    }
}

enum RawBuffer<T> {
    Seal,
    // FIXME: Can we get rid of the `RefCell` again? It definitely used to be necessary once.
    Hold(RefCell<Vec<T>>),
}
