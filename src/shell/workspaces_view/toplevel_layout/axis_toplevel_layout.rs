use aliasable::vec::AliasableVec;
use cosmic::iced::advanced::layout::flex::Axis;
use smithay::utils::{Logical, Point, Rectangle, Size};

use super::{LayoutToplevel, ToplevelLayout};

#[derive(Debug, Copy, Clone)]
pub struct AxisPoint {
    pub main: f64,
    pub cross: f64,
}

impl AxisPoint {
    fn pack(self, axis: &Axis) -> Point<f64, Logical> {
        match axis {
            Axis::Horizontal => Point::new(self.main, self.cross),
            Axis::Vertical => Point::new(self.cross, self.main),
        }
    }
}

#[derive(Debug, Copy, Clone)]
pub struct AxisSize {
    pub main: f64,
    pub cross: f64,
}

impl AxisSize {
    fn unpack(axis: &Axis, size: Size<f64, Logical>) -> Self {
        match axis {
            Axis::Horizontal => AxisSize {
                main: size.w,
                cross: size.h,
            },
            Axis::Vertical => AxisSize {
                main: size.h,
                cross: size.w,
            },
        }
    }

    fn pack(self, axis: &Axis) -> Size<f64, Logical> {
        match axis {
            Axis::Horizontal => Size::new(self.main, self.cross),
            Axis::Vertical => Size::new(self.cross, self.main),
        }
    }
}

#[derive(Debug, Copy, Clone)]
pub struct AxisRectangle {
    pub origin: AxisPoint,
    pub size: AxisSize,
}

impl AxisRectangle {
    pub fn new(origin: AxisPoint, size: AxisSize) -> Self {
        Self { origin, size }
    }

    fn pack(self, axis: &Axis) -> Rectangle<f64, Logical> {
        Rectangle::new(self.origin.pack(axis), self.size.pack(axis))
    }
}

/// Helper to implement [`ToplevelLayout`] for layouts based on an `[Axis]`,
/// that care only about main vs cross, and not width/height.
pub trait AxisToplevelLayout {
    fn axis(&self) -> &Axis;
    fn layout(
        &self,
        max_limit: AxisSize,
        toplevels: &[LayoutToplevel<AxisSize>],
    ) -> impl Iterator<Item = AxisRectangle>;
}

impl<T: AxisToplevelLayout> ToplevelLayout for T {
    fn layout(
        &self,
        max_limit: Size<f64, Logical>,
        toplevels: &[LayoutToplevel],
    ) -> impl Iterator<Item = Rectangle<f64, Logical>> {
        let max_limit = AxisSize::unpack(self.axis(), max_limit);
        let toplevels = toplevels
            .iter()
            .map(|t| LayoutToplevel {
                preferred_size: AxisSize::unpack(self.axis(), t.preferred_size),
            })
            .collect::<Vec<_>>();
        let toplevels = AliasableVec::from_unique(toplevels);
        // Extend lifetime
        let toplevels_slice = unsafe {
            std::mem::transmute::<&[LayoutToplevel<AxisSize>], &[LayoutToplevel<AxisSize>]>(
                &*toplevels,
            )
        };

        let inner = self
            .layout(max_limit, toplevels_slice)
            .map(|rect| rect.pack(self.axis()));
        AxisLayoutIterator {
            inner,
            _toplevels: toplevels,
        }
    }
}

struct AxisLayoutIterator<I: Iterator<Item = Rectangle<f64, Logical>>> {
    inner: I,
    // After `inner` so it is dropped only after that is dropped
    _toplevels: AliasableVec<LayoutToplevel<AxisSize>>,
}

impl<I: Iterator<Item = Rectangle<f64, Logical>>> Iterator for AxisLayoutIterator<I> {
    type Item = Rectangle<f64, Logical>;

    fn next(&mut self) -> Option<Rectangle<f64, Logical>> {
        self.inner.next()
    }
}
