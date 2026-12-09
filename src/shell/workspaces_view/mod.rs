use crate::backend::render::CursorMode;
use crate::backend::render::ElementFilter;
use crate::backend::render::IndicatorShader;
use crate::backend::render::Key;
use crate::backend::render::Usage;
use crate::backend::render::element::CosmicElement;
use crate::backend::render::{element::AsGlowRenderer, workspace_elements};
use crate::shell::CosmicMappedRenderElement;
use crate::shell::PointerFocusTarget;
use crate::shell::Shell;
use crate::shell::WorkspaceRenderElement;
use crate::utils::geometry::RectExt;
use crate::utils::geometry::SizeExt;
use crate::utils::iced::{IcedElement, IcedRenderElement, Program};
use crate::utils::prelude::OutputExt;
use crate::wayland::protocols::workspace::WorkspaceHandle;
use smithay::backend::drm::DrmNode;
use smithay::backend::renderer::damage::Error as RenderError;
use smithay::backend::renderer::element::Element;
use smithay::backend::renderer::element::Id;
use smithay::backend::renderer::element::Kind;
use smithay::backend::renderer::element::UnderlyingStorage;
use smithay::backend::renderer::element::utils::ConstrainAlign;
use smithay::backend::renderer::element::utils::ConstrainScaleBehavior;
use smithay::backend::renderer::element::utils::Relocate;
use smithay::backend::renderer::element::utils::{
    CropRenderElement, RelocateRenderElement, RescaleRenderElement, constrain_render_elements,
};
use smithay::backend::renderer::utils::CommitCounter;
use smithay::backend::renderer::utils::DamageSet;
use smithay::backend::renderer::utils::OpaqueRegions;
use smithay::backend::renderer::{
    Renderer,
    element::{AsRenderElements, RenderElement, surface::WaylandSurfaceRenderElement},
};
use smithay::desktop::WindowSurfaceType;
use smithay::desktop::space::SpaceElement;
use smithay::output::Output;
use smithay::utils::Logical;
use smithay::utils::Rectangle;
use smithay::utils::Size;
use smithay::utils::user_data::UserDataMap;
use smithay::utils::{Buffer as BufferCoords, Monotonic, Physical, Point, Scale, Time};

mod toplevel_layout;
use toplevel_layout::{LayoutToplevel, ToplevelLayout, TwoRowColToplevelLayout};

pub enum WorkspacesViewRenderElement<R>
where
    R: AsGlowRenderer,
    R::TextureId: Send + 'static,
    CosmicMappedRenderElement<R>: RenderElement<R>,
{
    Workspace(RelocateRenderElement<RescaleRenderElement<CosmicElement<R>>>),
    // TODO show windows or stacks?
    Mapped(RelocateRenderElement<RescaleRenderElement<CosmicMappedRenderElement<R>>>),
}

impl<R> WorkspacesViewRenderElement<R>
where
    R: AsGlowRenderer,
    R::TextureId: Send + 'static,
    CosmicMappedRenderElement<R>: RenderElement<R>,
{
    fn inner_element(&self) -> &dyn Element {
        match self {
            Self::Workspace(elem) => elem,
            Self::Mapped(elem) => elem,
        }
    }
}

impl<R> Element for WorkspacesViewRenderElement<R>
where
    R: AsGlowRenderer,
    R::TextureId: Send + 'static,
    CosmicMappedRenderElement<R>: RenderElement<R>,
{
    fn id(&self) -> &Id {
        self.inner_element().id()
    }

    fn current_commit(&self) -> CommitCounter {
        self.inner_element().current_commit()
    }

    fn src(&self) -> Rectangle<f64, smithay::utils::Buffer> {
        self.inner_element().src()
    }

    fn geometry(&self, scale: Scale<f64>) -> Rectangle<i32, Physical> {
        self.inner_element().geometry(scale)
    }

    fn location(&self, scale: Scale<f64>) -> Point<i32, Physical> {
        self.inner_element().location(scale)
    }

    fn transform(&self) -> smithay::utils::Transform {
        self.inner_element().transform()
    }

    fn damage_since(
        &self,
        scale: Scale<f64>,
        commit: Option<CommitCounter>,
    ) -> DamageSet<i32, Physical> {
        self.inner_element().damage_since(scale, commit)
    }

    fn opaque_regions(&self, scale: Scale<f64>) -> OpaqueRegions<i32, Physical> {
        self.inner_element().opaque_regions(scale)
    }

    fn alpha(&self) -> f32 {
        self.inner_element().alpha()
    }

    fn kind(&self) -> Kind {
        self.inner_element().kind()
    }

    fn is_framebuffer_effect(&self) -> bool {
        self.inner_element().is_framebuffer_effect()
    }
}

impl<R> RenderElement<R> for WorkspacesViewRenderElement<R>
where
    R: AsGlowRenderer,
    R::TextureId: Send + 'static,
    CosmicMappedRenderElement<R>: RenderElement<R>,
{
    fn draw(
        &self,
        frame: &mut R::Frame<'_, '_>,
        src: Rectangle<f64, BufferCoords>,
        dst: Rectangle<i32, Physical>,
        damage: &[Rectangle<i32, Physical>],
        opaque_regions: &[Rectangle<i32, Physical>],
        cache: Option<&UserDataMap>,
    ) -> Result<(), R::Error> {
        match self {
            Self::Workspace(elem) => elem.draw(frame, src, dst, damage, opaque_regions, cache),
            Self::Mapped(elem) => elem.draw(frame, src, dst, damage, opaque_regions, cache),
        }
    }

    fn underlying_storage(&self, renderer: &mut R) -> Option<UnderlyingStorage<'_>> {
        match self {
            Self::Workspace(elem) => elem.underlying_storage(renderer),
            Self::Mapped(elem) => elem.underlying_storage(renderer),
        }
    }

    fn capture_framebuffer(
        &self,
        frame: &mut <R>::Frame<'_, '_>,
        src: Rectangle<f64, BufferCoords>,
        dst: Rectangle<i32, Physical>,
        cache: &UserDataMap,
    ) -> Result<(), <R>::Error> {
        match self {
            Self::Workspace(elem) => elem.capture_framebuffer(frame, src, dst, cache),
            Self::Mapped(elem) => elem.capture_framebuffer(frame, src, dst, cache),
        }
    }
}

#[derive(Debug)]
pub struct WorkspacesViewState {}

impl WorkspacesViewState {
    pub fn new() -> Self {
        Self {}
    }

    pub fn render<R>(
        &self,
        gpu: Option<&DrmNode>,
        renderer: &mut R,
        shell: &Shell,
        now: Time<Monotonic>,
        output: &Output,
        scanout_node: Option<DrmNode>,
        indicator_thickness: u8,
        theme: &cosmic::theme::CosmicTheme,
    ) -> Result<Vec<WorkspacesViewRenderElement<R>>, RenderError<R::Error>>
    where
        R: AsGlowRenderer,
        R::TextureId: Send + Clone + 'static,
        CosmicElement<R>: RenderElement<R>,
        CosmicMappedRenderElement<R>: RenderElement<R>,
        WorkspaceRenderElement<R>: RenderElement<R>,
    {
        let mut workspaces_view_elements = Vec::new();

        let window_hint = crate::theme::active_window_hint(theme);

        let Some(workspace_set) = shell.workspaces.sets.get(output) else {
            // XXX?
            return Ok(Vec::new());
        };
        let workspace_handles: Vec<_> = workspace_set
            .workspaces
            .iter()
            .map(|w| w.handle.clone())
            .collect();
        let output_size: Size<i32, _> = output
            .geometry()
            .size
            .as_logical()
            .to_physical_precise_round(output.current_scale().fractional_scale());
        let num_workspaces = workspace_handles.len();
        for (i, workspace_handle) in workspace_handles.into_iter().enumerate() {
            let elements = workspace_elements(
                gpu,
                renderer,
                shell,
                None,
                now,
                output,
                None,
                (workspace_handle, i),
                CursorMode::None,
                ElementFilter::ExcludeWorkspaceOverview,
                scanout_node,
            )?;

            /*
            workspaces_view_elements.extend(
                constrain_render_elements(
                    elements,
                    Point::new(0, (output_size.h / num_workspaces as i32) * i as i32),
                    Rectangle::new(
                        Point::new(0, (output_size.h / num_workspaces as i32) * i as i32),
                        output_size / num_workspaces as i32,
                    ),
                    Rectangle::from_size(output_size),
                    ConstrainScaleBehavior::Fit,
                    ConstrainAlign::CENTER,
                    output.current_scale().fractional_scale(),
                )
                .map(WorkspacesViewRenderElement::Workspace),
            );
            */
            let offset = (output_size.h / num_workspaces as i32) * i as i32;
            workspaces_view_elements.extend(
                elements
                    .into_iter()
                    .map(move |e| {
                        RescaleRenderElement::from_element(
                            e,
                            (0, 0).into(),
                            1. / num_workspaces as f64,
                        )
                    })
                    .map(move |e| {
                        RelocateRenderElement::from_element(e, (0, offset), Relocate::Relative)
                    })
                    .map(WorkspacesViewRenderElement::Workspace),
            );
        }

        let output_size = output.geometry().size.as_logical();
        let output_scale = output.current_scale().fractional_scale();
        let toplevels_x_offset = output_size.w / num_workspaces as i32;
        if let Some(space) = shell.active_space(output) {
            // TODO should we handle minimized windows differently?
            let max_limit = output_size.to_f64() - Size::new(toplevels_x_offset as f64, 0.);
            let toplevels: Vec<_> = space
                .mapped()
                .map(|m| LayoutToplevel {
                    preferred_size: m.geometry().size.to_f64(),
                })
                .collect();
            // XXX axis, spacing
            use cosmic::iced::advanced::layout::flex::Axis;
            let layout = TwoRowColToplevelLayout::new(Axis::Horizontal, 8);
            let rects = layout.layout(max_limit, &toplevels);
            for (mapped, rect) in space.mapped().zip(rects) {
                let scale = output.current_scale().fractional_scale();
                let location = Point::new(toplevels_x_offset, 0)
                    + rect
                        .loc
                        .to_physical_precise_round(output.current_scale().fractional_scale());
                // XXX centering within space?
                let ratio = rect.size / mapped.geometry().size.to_f64();
                mapped.push_render_elements(
                    renderer,
                    (0, 0).into(),
                    None,
                    scale.into(),
                    1.0,
                    None,
                    None,
                    // push_above
                    &mut |element| {
                        let element = RescaleRenderElement::from_element(
                            element,
                            (0, 0).into(),
                            ratio.x.min(ratio.y).min(1.0),
                        );
                        let element = RelocateRenderElement::from_element(
                            element,
                            location,
                            Relocate::Relative,
                        );
                        workspaces_view_elements.push(WorkspacesViewRenderElement::Mapped(element));
                    },
                    // push_below
                    // TODO
                    &mut |_| {},
                );

                if mapped.is_activated(false) {
                    let radius = mapped
                        .corner_radius(mapped.geometry().size.as_logical(), indicator_thickness);
                    let element =
                        CosmicMappedRenderElement::FocusIndicator(IndicatorShader::focus_element(
                            renderer,
                            Key::Window(Usage::FocusIndicator, mapped.clone().key()),
                            mapped.geometry().as_local(),
                            indicator_thickness,
                            radius,
                            1.0, // alpha,
                            output_scale,
                            [window_hint.red, window_hint.green, window_hint.blue],
                        ));
                    let element = RescaleRenderElement::from_element(
                        element,
                        (0, 0).into(),
                        ratio.x.min(ratio.y).min(1.0),
                    );
                    let element =
                        RelocateRenderElement::from_element(element, location, Relocate::Relative);

                    workspaces_view_elements.push(WorkspacesViewRenderElement::Mapped(element));
                }
            }
        }

        /*
        pub fn push_render_elements<R>(
            &self,
            renderer: &mut R,
            location: smithay::utils::Point<i32, smithay::utils::Physical>,
            max_size: Option<smithay::utils::Size<i32, smithay::utils::Logical>>,
            scale: smithay::utils::Scale<f64>,
            alpha: f32,
            scanout_override: Option<bool>,
            scanout_node: Option<DrmNode>,
            push_above: &mut dyn FnMut(CosmicMappedRenderElement<R>),
            push_below: &mut dyn FnMut(CosmicMappedRenderElement<R>),
        ) where
            */

        // TODO
        // list of toplevels
        //
        Ok(workspaces_view_elements)
    }

    pub fn focus_under(
        &self,
        relative_pos: Point<f64, Logical>,
        surface_type: WindowSurfaceType,
    ) -> Option<(PointerFocusTarget, Point<f64, Logical>)> {
        None
    }
}

#[derive(Clone, Debug)]
enum WindowBarMsg {}

struct WindowBar(IcedElement<WindowBarInternal>);

struct WindowBarInternal;
impl Program for WindowBarInternal {
    type Message = WindowBarMsg;

    fn view(&self) -> cosmic::Element<'_, Self::Message> {
        cosmic::widget::button::standard("foo").into()
    }
}

/*
struct WorkspacesViewPointer;

impl PointerTarget for WorkspacesViewPointer {
}
*/

// TODO keyboard target
// TODO touch target
// TODO tablet tartget
//
//
// pointer target under()
