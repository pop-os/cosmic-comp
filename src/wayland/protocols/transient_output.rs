// SPDX-License-Identifier: GPL-3.0-only

//! ext-transient-output-v1: privileged clients create virtual outputs that live as long as
//! the client's handle (wayland-protocols MR 546, still a draft).
//!
//! The handle starts unconfigured. `set_*` requests are double-buffered and applied by
//! `commit`. The first accepted commit creates the output and answers `created` with the
//! `wl_output` global's registry name, or `denied`; every commit is answered `ack_commit`
//! or `nack_commit`. Destroying the handle, or the client disconnecting, removes the output.

mod generated {
    use smithay::reexports::wayland_server::{self};

    pub mod __interfaces {
        use wayland_backend;
        wayland_scanner::generate_interfaces!("resources/protocols/ext-transient-output-v1.xml");
    }
    use self::__interfaces::*;

    wayland_scanner::generate_server_code!("resources/protocols/ext-transient-output-v1.xml");
}

use generated::{ext_transient_output_manager_v1, ext_transient_output_v1};
pub use generated::{
    ext_transient_output_manager_v1::ExtTransientOutputManagerV1,
    ext_transient_output_v1::ExtTransientOutputV1,
};

use smithay::{
    output::{Output, WeakOutput},
    reexports::wayland_server::{
        Client, DataInit, Dispatch, DisplayHandle, GlobalDispatch, New, Resource,
        backend::{ClientId, GlobalId},
    },
};
use std::sync::Mutex;

/// What a client asked for in one commit sequence.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct TransientOutputRequest {
    pub app_id: Option<String>,
    pub sink_tag: Option<String>,
    pub description: Option<String>,
    pub size: Option<(i32, i32)>,
    pub scale120: Option<u32>,
}

pub trait TransientOutputHandler {
    fn transient_output_state(&mut self) -> &mut TransientOutputManagerState;

    /// Create the output for a first commit, or `None` to deny it.
    fn create_transient_output(&mut self, request: &TransientOutputRequest) -> Option<Output>;

    /// Apply a later commit to an existing output. `false` rejects it (`nack_commit`);
    /// the output keeps its previous configuration.
    fn reconfigure_transient_output(
        &mut self,
        output: &Output,
        current: &TransientOutputRequest,
        request: &TransientOutputRequest,
    ) -> bool;

    /// Remove an output created through this protocol (handle destroyed or client gone).
    fn destroy_transient_output(&mut self, output: &Output);

    /// The registry name of the output's `wl_output` global, once it is advertised.
    fn transient_output_global_name(&mut self, output: &Output) -> Option<u32>;
}

#[derive(Debug)]
pub struct TransientOutputManagerState {
    global: GlobalId,
}

impl TransientOutputManagerState {
    pub fn new<D, F>(dh: &DisplayHandle, client_filter: F) -> TransientOutputManagerState
    where
        D: GlobalDispatch<ExtTransientOutputManagerV1, TransientOutputGlobalData> + 'static,
        F: for<'a> Fn(&'a Client) -> bool + Clone + Send + Sync + 'static,
    {
        let global = dh.create_global::<D, ExtTransientOutputManagerV1, _>(
            1,
            TransientOutputGlobalData {
                filter: Box::new(client_filter),
            },
        );
        TransientOutputManagerState { global }
    }

    pub fn global_id(&self) -> GlobalId {
        self.global.clone()
    }
}

pub struct TransientOutputGlobalData {
    filter: Box<dyn for<'a> Fn(&'a Client) -> bool + Send + Sync>,
}

/// Per-handle state: the pending sequence, what was last applied, and the output.
#[derive(Default)]
pub struct TransientOutputData {
    inner: Mutex<TransientOutputInner>,
}

#[derive(Default)]
struct TransientOutputInner {
    pending: TransientOutputRequest,
    applied: TransientOutputRequest,
    /// The first commit has been answered with `created` or `denied`.
    answered: bool,
    output: Option<WeakOutput>,
}

impl<D> GlobalDispatch<ExtTransientOutputManagerV1, TransientOutputGlobalData, D>
    for TransientOutputManagerState
where
    D: GlobalDispatch<ExtTransientOutputManagerV1, TransientOutputGlobalData>
        + Dispatch<ExtTransientOutputManagerV1, ()>
        + 'static,
{
    fn bind(
        _state: &mut D,
        _dh: &DisplayHandle,
        _client: &Client,
        resource: New<ExtTransientOutputManagerV1>,
        _global_data: &TransientOutputGlobalData,
        data_init: &mut DataInit<'_, D>,
    ) {
        data_init.init(resource, ());
    }

    fn can_view(client: Client, global_data: &TransientOutputGlobalData) -> bool {
        (global_data.filter)(&client)
    }
}

impl<D> Dispatch<ExtTransientOutputManagerV1, (), D> for TransientOutputManagerState
where
    D: Dispatch<ExtTransientOutputManagerV1, ()>
        + Dispatch<ExtTransientOutputV1, TransientOutputData>
        + 'static,
{
    fn request(
        _state: &mut D,
        _client: &Client,
        _obj: &ExtTransientOutputManagerV1,
        request: ext_transient_output_manager_v1::Request,
        _data: &(),
        _dh: &DisplayHandle,
        data_init: &mut DataInit<'_, D>,
    ) {
        match request {
            ext_transient_output_manager_v1::Request::Create { transient_output } => {
                data_init.init(transient_output, TransientOutputData::default());
            }
            // Handles created by the manager stay valid on their own.
            ext_transient_output_manager_v1::Request::Destroy => {}
        }
    }
}

impl<D> Dispatch<ExtTransientOutputV1, TransientOutputData, D> for TransientOutputManagerState
where
    D: Dispatch<ExtTransientOutputV1, TransientOutputData> + TransientOutputHandler + 'static,
{
    fn request(
        state: &mut D,
        _client: &Client,
        obj: &ExtTransientOutputV1,
        request: ext_transient_output_v1::Request,
        data: &TransientOutputData,
        _dh: &DisplayHandle,
        _data_init: &mut DataInit<'_, D>,
    ) {
        use ext_transient_output_v1::Request;
        let mut inner = data.inner.lock().unwrap();
        match request {
            Request::SetAppId { app_id } => inner.pending.app_id = Some(app_id),
            Request::SetSinkTag { sink_tag } => inner.pending.sink_tag = Some(sink_tag),
            Request::SetDescription { description } => {
                inner.pending.description = Some(description)
            }
            Request::SetBufferSize { width, height } => {
                if width <= 0 || height <= 0 {
                    obj.post_error(
                        ext_transient_output_v1::Error::InvalidSize,
                        format!("buffer size must be positive, got {width}x{height}"),
                    );
                    return;
                }
                inner.pending.size = Some((width, height));
            }
            Request::SetScale120 { scale120 } => inner.pending.scale120 = Some(scale120),
            Request::Commit => {
                // The sequence is consumed either way: a rejected one is discarded.
                let pending = std::mem::take(&mut inner.pending);
                let mut next = inner.applied.clone();
                if pending.app_id.is_some() {
                    next.app_id = pending.app_id;
                }
                if pending.sink_tag.is_some() {
                    next.sink_tag = pending.sink_tag;
                }
                if pending.description.is_some() {
                    next.description = pending.description;
                }
                if pending.size.is_some() {
                    next.size = pending.size;
                }
                if pending.scale120.is_some() {
                    next.scale120 = pending.scale120;
                }

                if !inner.answered {
                    inner.answered = true;
                    // Unlock while the backend works: it may dispatch other events.
                    drop(inner);
                    let created =
                        state.create_transient_output(&next).and_then(|output| {
                            match state.transient_output_global_name(&output) {
                                Some(name) => Some((output, name)),
                                None => {
                                    state.destroy_transient_output(&output);
                                    None
                                }
                            }
                        });
                    let mut inner = data.inner.lock().unwrap();
                    match created {
                        Some((output, name)) => {
                            inner.output = Some(output.downgrade());
                            inner.applied = next;
                            obj.created(name);
                            obj.ack_commit();
                        }
                        None => {
                            obj.denied();
                            obj.nack_commit();
                        }
                    }
                    return;
                }

                // Later commits reconfigure. A denied or vanished output is inert.
                let output = inner.output.as_ref().and_then(|w| w.upgrade());
                let Some(output) = output else {
                    obj.nack_commit();
                    return;
                };
                let current = inner.applied.clone();
                drop(inner);
                let ok =
                    next == current || state.reconfigure_transient_output(&output, &current, &next);
                let mut inner = data.inner.lock().unwrap();
                if ok {
                    inner.applied = next;
                    obj.ack_commit();
                } else {
                    obj.nack_commit();
                }
            }
            // Removal happens in `destroyed`, which also covers a client that
            // disconnects without destroying the handle.
            Request::Destroy => {}
        }
    }

    fn destroyed(
        state: &mut D,
        _client: ClientId,
        _obj: &ExtTransientOutputV1,
        data: &TransientOutputData,
    ) {
        let output = data.inner.lock().unwrap().output.take();
        if let Some(output) = output.and_then(|weak| weak.upgrade()) {
            state.destroy_transient_output(&output);
        }
    }
}

macro_rules! delegate_transient_output {
    ($(@<$( $lt:tt $( : $clt:tt $(+ $dlt:tt )* )? ),+>)? $ty: ty) => {
        smithay::reexports::wayland_server::delegate_global_dispatch!($(@< $( $lt $( : $clt $(+ $dlt )* )? ),+ >)? $ty: [
            $crate::wayland::protocols::transient_output::ExtTransientOutputManagerV1: $crate::wayland::protocols::transient_output::TransientOutputGlobalData
        ] => $crate::wayland::protocols::transient_output::TransientOutputManagerState);
        smithay::reexports::wayland_server::delegate_dispatch!($(@< $( $lt $( : $clt $(+ $dlt )* )? ),+ >)? $ty: [
            $crate::wayland::protocols::transient_output::ExtTransientOutputManagerV1: ()
        ] => $crate::wayland::protocols::transient_output::TransientOutputManagerState);
        smithay::reexports::wayland_server::delegate_dispatch!($(@< $( $lt $( : $clt $(+ $dlt )* )? ),+ >)? $ty: [
            $crate::wayland::protocols::transient_output::ExtTransientOutputV1: $crate::wayland::protocols::transient_output::TransientOutputData
        ] => $crate::wayland::protocols::transient_output::TransientOutputManagerState);
    };
}
pub(crate) use delegate_transient_output;
