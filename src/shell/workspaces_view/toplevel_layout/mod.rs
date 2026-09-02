// TODO: More generic widget in libcosmic? Improve iced layout system?
// - preferred_size concept

use smithay::utils::{Logical, Rectangle, Size};

mod axis_toplevel_layout;
mod row_col_toplevel_layout;
#[allow(unused_imports)]
pub(crate) use row_col_toplevel_layout::RowColToplevelLayout;
mod two_row_col_toplevel_layout;
pub(crate) use two_row_col_toplevel_layout::TwoRowColToplevelLayout;

#[derive(Debug)]
pub(crate) struct LayoutToplevel<S = Size<f64, Logical>> {
    //toplevel: &'a crate::Toplevel,
    /// Preferred size of the child widget, if it fill the parent container
    pub preferred_size: S,
}

/// An implementor of this trait defines a layout for the [`Toplevels`] widget
/// as a pure function, without dealing with all the details of the iced layout
/// system.
pub(crate) trait ToplevelLayout {
    /// Decide size and location of each widget
    ///
    /// - `max_limit` is the total size available for all children
    /// - For each entry in `toplevels`, this should yield one `Rectangle`
    ///
    /// If a child doesn't use it's entire rectangle, it will be centered in that space.
    fn layout(
        &self,
        max_limit: Size<f64, Logical>,
        toplevels: &[LayoutToplevel],
    ) -> impl Iterator<Item = Rectangle<f64, Logical>>;
}
