// SPDX-License-Identifier: GPL-3.0-only

//! Mapping of absolute pointer devices onto the output layout.
//!
//! A libinput absolute pointer (a uinput device such as a remote-desktop
//! server creates, a QEMU tablet, ...) reports positions in its own device
//! coordinate space. Smithay/libinput normalize that space onto whatever
//! size the compositor asks for, so the compositor decides what the device
//! can address:
//!
//! - a device with an explicit `map_to_output` configuration addresses that
//!   one output, exactly as it did before this module existed;
//! - every other absolute pointer addresses the bounding box of the whole
//!   enabled output layout. Mapping it onto the seat's active output
//!   instead confines it to whichever output happens to be active, at the
//!   wrong scale, and makes the remaining outputs unreachable. This is the
//!   same global treatment the EI backend already gets (see the
//!   `PointerMotionAbsolute` handler), and matches KWin/mutter.

use crate::utils::geometry::{Global, PointExt, SizeExt};
use smithay::utils::{Logical, Point, Rectangle, Size};
use std::{
    collections::HashSet,
    sync::{LazyLock, Mutex},
};

/// Map an absolute pointer position onto the output layout.
///
/// `geometries` are the logical geometries of the enabled outputs, in a
/// deterministic order, all with a non-empty size. `active` and `mapped` are
/// indices into `geometries`: the seat's active output, and the output the
/// device is explicitly mapped to, if any. `position_transformed` is called
/// once with the size of the space the device addresses (the mapped output,
/// or the bounding box of the layout) and must return the device position
/// normalized onto that size, as
/// [`smithay::backend::input::AbsolutePositionEvent::position_transformed`]
/// does.
///
/// Returns the index of the output the pointer lands on and the global
/// position, or `None` if there are no geometries.
///
/// Positions that fall into a gap of an irregular layout (or onto the
/// exclusive far edge of the layout) are clamped into the nearest output,
/// so the pointer never rests in dead space. Ties go to the active output,
/// then to the earliest geometry. Where outputs overlap (mirroring), the
/// active output wins if it contains the position.
pub fn map_absolute_pointer(
    geometries: &[Rectangle<i32, Global>],
    active: Option<usize>,
    mapped: Option<usize>,
    position_transformed: impl FnOnce(Size<i32, Logical>) -> Point<f64, Logical>,
) -> Option<(usize, Point<f64, Global>)> {
    // A deliberately output-mapped device stays on its output.
    if let Some((index, geometry)) =
        mapped.and_then(|index| geometries.get(index).map(|geometry| (index, *geometry)))
    {
        let position =
            geometry.loc.to_f64() + position_transformed(geometry.size.as_logical()).as_global();
        return Some((index, position));
    }

    let bounds = geometries
        .iter()
        .copied()
        .reduce(|bounds, geometry| bounds.merge(geometry))?;
    let position = bounds.loc.to_f64() + position_transformed(bounds.size.as_logical()).as_global();

    // Overlapping outputs: keep the pointer on the active output if it is
    // already there, rather than jumping to an identical rectangle.
    if let Some(index) = active.filter(|index| {
        geometries
            .get(*index)
            .is_some_and(|geometry| geometry.to_f64().contains(position))
    }) {
        return Some((index, position));
    }
    if let Some(index) = geometries
        .iter()
        .position(|geometry| geometry.to_f64().contains(position))
    {
        return Some((index, position));
    }

    // A gap in the layout, or the exclusive far edge: clamp into the nearest
    // output. Distance is measured to the closed rectangle, so a position
    // halfway between two outputs is a real tie even though the clamped
    // position itself has to stay inside the half-open rectangle.
    let mut nearest: Option<(usize, f64, Point<f64, Global>)> = None;
    for (index, geometry) in geometries.iter().enumerate() {
        let geometry = geometry.to_f64();
        let dx = (geometry.loc.x - position.x)
            .max(position.x - (geometry.loc.x + geometry.size.w))
            .max(0.0);
        let dy = (geometry.loc.y - position.y)
            .max(position.y - (geometry.loc.y + geometry.size.h))
            .max(0.0);
        let distance = dx * dx + dy * dy;
        let clamped = Point::new(
            position.x.clamp(
                geometry.loc.x,
                (geometry.loc.x + geometry.size.w).next_down(),
            ),
            position.y.clamp(
                geometry.loc.y,
                (geometry.loc.y + geometry.size.h).next_down(),
            ),
        );
        let better = match nearest {
            None => true,
            Some((best, best_distance, _)) => {
                distance < best_distance
                    || (distance == best_distance && active == Some(index) && active != Some(best))
            }
        };
        if better {
            nearest = Some((index, distance, clamped));
        }
    }
    nearest.map(|(index, _, position)| (index, position))
}

/// Warn that a device's configured output does not exist, once per device
/// and output name. Pointer motion arrives far too often to log this per
/// event, and the device falls through to the whole layout meanwhile.
pub fn warn_unresolvable_mapped_output(device: &str, output: &str) {
    static WARNED: LazyLock<Mutex<HashSet<(String, String)>>> =
        LazyLock::new(|| Mutex::new(HashSet::new()));
    if WARNED
        .lock()
        .unwrap()
        .insert((device.to_string(), output.to_string()))
    {
        tracing::warn!(
            "Absolute pointer {device:?} is mapped to output {output:?}, which is not an \
             enabled output; mapping it to the whole output layout instead."
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn rect(x: i32, y: i32, w: i32, h: i32) -> Rectangle<i32, Global> {
        Rectangle::new((x, y).into(), (w, h).into())
    }

    /// A device position, given as a point in a device coordinate space of
    /// `range` units, normalized onto the size it is asked for. This is what
    /// libinput's `absolute_x_transformed`/`absolute_y_transformed` do.
    fn device(
        x: f64,
        y: f64,
        range: (f64, f64),
    ) -> impl FnOnce(Size<i32, Logical>) -> Point<f64, Logical> {
        move |size| Point::new(x / range.0 * size.w as f64, y / range.1 * size.h as f64)
    }

    fn assert_lands(result: Option<(usize, Point<f64, Global>)>, output: usize, x: f64, y: f64) {
        let (index, position) = result.expect("a position");
        assert_eq!(index, output, "output for {position:?}");
        assert!(
            (position.x - x).abs() < 1e-9 && (position.y - y).abs() < 1e-9,
            "expected ({x}, {y}), got {position:?}"
        );
    }

    /// 1920x1080 at x=0 and 1920x1080 at x=1920, with a device spanning the
    /// 3840x1080 desktop: the layout this bug was measured on.
    fn side_by_side() -> [Rectangle<i32, Global>; 2] {
        [rect(0, 0, 1920, 1080), rect(1920, 0, 1920, 1080)]
    }

    #[test]
    fn single_output_is_the_identity() {
        let geometries = [rect(0, 0, 2560, 1600)];
        for (x, y) in [
            (1280.0, 800.0),
            (200.0, 200.0),
            (2300.0, 1400.0),
            (640.0, 1200.0),
            (2000.0, 400.0),
            (0.0, 0.0),
        ] {
            assert_lands(
                map_absolute_pointer(&geometries, Some(0), None, device(x, y, (2560.0, 1600.0))),
                0,
                x,
                y,
            );
        }
    }

    #[test]
    fn side_by_side_outputs_are_both_addressable() {
        let geometries = side_by_side();
        let range = (3840.0, 1080.0);
        // Whichever output is active, the same device position lands in the
        // same place. Before this fix (2880, 540) landed at (1440, 540) on
        // the active output, and the other output was unreachable.
        for active in [Some(0), Some(1), None] {
            assert_lands(
                map_absolute_pointer(&geometries, active, None, device(2880.0, 540.0, range)),
                1,
                2880.0,
                540.0,
            );
            assert_lands(
                map_absolute_pointer(&geometries, active, None, device(960.0, 540.0, range)),
                0,
                960.0,
                540.0,
            );
            assert_lands(
                map_absolute_pointer(&geometries, active, None, device(200.0, 540.0, range)),
                0,
                200.0,
                540.0,
            );
            assert_lands(
                map_absolute_pointer(&geometries, active, None, device(2000.0, 540.0, range)),
                1,
                2000.0,
                540.0,
            );
            assert_lands(
                map_absolute_pointer(&geometries, active, None, device(3800.0, 540.0, range)),
                1,
                3800.0,
                540.0,
            );
        }
        // The seam belongs to the right-hand output: rectangles are half-open.
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(1920.0, 540.0, range)),
            1,
            1920.0,
            540.0,
        );
    }

    #[test]
    fn stacked_outputs() {
        let geometries = [rect(0, 0, 1920, 1080), rect(0, 1080, 1920, 1080)];
        let range = (1920.0, 2160.0);
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(960.0, 1620.0, range)),
            1,
            960.0,
            1620.0,
        );
        assert_lands(
            map_absolute_pointer(&geometries, Some(1), None, device(960.0, 540.0, range)),
            0,
            960.0,
            540.0,
        );
    }

    #[test]
    fn negative_origin() {
        // The primary output is on the right, so the layout starts at x=-1920.
        let geometries = [rect(-1920, -200, 1920, 1080), rect(0, 0, 1920, 1080)];
        let range = (3840.0, 1280.0);
        assert_lands(
            map_absolute_pointer(&geometries, Some(1), None, device(960.0, 540.0, range)),
            0,
            -960.0,
            340.0,
        );
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(2880.0, 740.0, range)),
            1,
            960.0,
            540.0,
        );
    }

    #[test]
    fn unequal_output_sizes() {
        let geometries = [rect(0, 0, 2560, 1440), rect(2560, 0, 1280, 720)];
        let range = (3840.0, 1440.0);
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(3200.0, 360.0, range)),
            1,
            3200.0,
            360.0,
        );
        assert_lands(
            map_absolute_pointer(&geometries, Some(1), None, device(1280.0, 1200.0, range)),
            0,
            1280.0,
            1200.0,
        );
        // Below the small output is a gap, and the small output is nearer
        // than the large one's right edge.
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(3200.0, 1000.0, range)),
            1,
            3200.0,
            720.0_f64.next_down(),
        );
    }

    #[test]
    fn gaps_clamp_to_the_nearest_output() {
        let geometries = [rect(0, 0, 1000, 1000), rect(2000, 0, 1000, 1000)];
        let range = (3000.0, 1000.0);
        assert_lands(
            map_absolute_pointer(&geometries, Some(1), None, device(1200.0, 500.0, range)),
            0,
            1000.0_f64.next_down(),
            500.0,
        );
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(1800.0, 500.0, range)),
            1,
            2000.0,
            500.0,
        );
        // Exactly halfway: the active output wins, else the earliest one.
        assert_lands(
            map_absolute_pointer(&geometries, Some(1), None, device(1500.0, 500.0, range)),
            1,
            2000.0,
            500.0,
        );
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(1500.0, 500.0, range)),
            0,
            1000.0_f64.next_down(),
            500.0,
        );
        assert_lands(
            map_absolute_pointer(&geometries, None, None, device(1500.0, 500.0, range)),
            0,
            1000.0_f64.next_down(),
            500.0,
        );
    }

    #[test]
    fn mirrored_and_overlapping_outputs_prefer_the_active_one() {
        let mirrored = [rect(0, 0, 1920, 1080), rect(0, 0, 1920, 1080)];
        for (active, output) in [(Some(0), 0), (Some(1), 1), (None, 0)] {
            assert_lands(
                map_absolute_pointer(
                    &mirrored,
                    active,
                    None,
                    device(960.0, 540.0, (1920.0, 1080.0)),
                ),
                output,
                960.0,
                540.0,
            );
        }

        let overlapping = [rect(0, 0, 1920, 1080), rect(1000, 0, 1920, 1080)];
        let range = (2920.0, 1080.0);
        assert_lands(
            map_absolute_pointer(&overlapping, Some(1), None, device(1500.0, 540.0, range)),
            1,
            1500.0,
            540.0,
        );
        assert_lands(
            map_absolute_pointer(&overlapping, Some(0), None, device(1500.0, 540.0, range)),
            0,
            1500.0,
            540.0,
        );
        // Outside the active output, the containing output takes it.
        assert_lands(
            map_absolute_pointer(&overlapping, Some(1), None, device(500.0, 540.0, range)),
            0,
            500.0,
            540.0,
        );
    }

    #[test]
    fn mapped_device_stays_on_its_output() {
        let geometries = side_by_side();
        // The full device range addresses the mapped output alone, whichever
        // output is active: a pen display keeps its binding.
        assert_lands(
            map_absolute_pointer(
                &geometries,
                Some(1),
                Some(0),
                device(2880.0, 540.0, (3840.0, 1080.0)),
            ),
            0,
            1440.0,
            540.0,
        );
        assert_lands(
            map_absolute_pointer(
                &geometries,
                Some(0),
                Some(1),
                device(960.0, 540.0, (3840.0, 1080.0)),
            ),
            1,
            2400.0,
            540.0,
        );
        assert_lands(
            map_absolute_pointer(
                &geometries,
                Some(0),
                Some(1),
                device(0.0, 0.0, (3840.0, 1080.0)),
            ),
            1,
            1920.0,
            0.0,
        );
    }

    #[test]
    fn corners_and_centres() {
        let geometries = side_by_side();
        let range = (3840.0, 1080.0);
        assert_lands(
            map_absolute_pointer(&geometries, Some(1), None, device(0.0, 0.0, range)),
            0,
            0.0,
            0.0,
        );
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(960.0, 540.0, range)),
            0,
            960.0,
            540.0,
        );
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(2880.0, 540.0, range)),
            1,
            2880.0,
            540.0,
        );
        // The device maximum normalizes onto the exclusive far edge of the
        // layout. That is in no output, so it clamps just inside the one it
        // belongs to instead of leaving the pointer in dead space.
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(3840.0, 1080.0, range)),
            1,
            3840.0_f64.next_down(),
            1080.0_f64.next_down(),
        );
        assert_lands(
            map_absolute_pointer(&geometries, Some(0), None, device(3840.0, 0.0, range)),
            1,
            3840.0_f64.next_down(),
            0.0,
        );
        assert_lands(
            map_absolute_pointer(&geometries, Some(1), None, device(0.0, 1080.0, range)),
            0,
            0.0,
            1080.0_f64.next_down(),
        );
    }

    #[test]
    fn the_device_is_normalized_onto_the_space_it_addresses() {
        let geometries = [rect(-100, 0, 1920, 1080), rect(1820, 200, 1280, 720)];
        // Unmapped: the bounding box of the layout, not any one output.
        map_absolute_pointer(&geometries, Some(0), None, |size| {
            assert_eq!(size, Size::from((3200, 1080)));
            Point::new(0.0, 0.0)
        });
        // Mapped: that output alone.
        map_absolute_pointer(&geometries, Some(0), Some(1), |size| {
            assert_eq!(size, Size::from((1280, 720)));
            Point::new(0.0, 0.0)
        });
    }

    #[test]
    fn no_outputs_and_unknown_mapped_output() {
        assert_eq!(
            map_absolute_pointer(&[], None, None, device(0.0, 0.0, (1.0, 1.0))),
            None
        );
        // An index that is not an enabled output falls through to the layout.
        assert_lands(
            map_absolute_pointer(
                &side_by_side(),
                Some(0),
                Some(2),
                device(2880.0, 540.0, (3840.0, 1080.0)),
            ),
            1,
            2880.0,
            540.0,
        );
    }
}
