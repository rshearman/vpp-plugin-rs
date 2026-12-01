#![allow(missing_docs)]

//! VNET buffer flags

use bitflags::bitflags;

use crate::{
    bindings::{
        VNET_BUFFER_F_AVAIL1, VNET_BUFFER_F_AVAIL2, VNET_BUFFER_F_AVAIL3, VNET_BUFFER_F_AVAIL4,
        VNET_BUFFER_F_AVAIL5, VNET_BUFFER_F_AVAIL6, VNET_BUFFER_F_AVAIL7, VNET_BUFFER_F_AVAIL8,
        VNET_BUFFER_F_AVAIL9, VNET_BUFFER_F_FLOW_REPORT, VNET_BUFFER_F_GSO, VNET_BUFFER_F_IS_DVR,
        VNET_BUFFER_F_IS_IP4, VNET_BUFFER_F_IS_IP6, VNET_BUFFER_F_IS_NATED,
        VNET_BUFFER_F_L2_HDR_OFFSET_VALID, VNET_BUFFER_F_L3_HDR_OFFSET_VALID,
        VNET_BUFFER_F_L4_CHECKSUM_COMPUTED, VNET_BUFFER_F_L4_CHECKSUM_CORRECT,
        VNET_BUFFER_F_L4_HDR_OFFSET_VALID, VNET_BUFFER_F_LOCALLY_ORIGINATED,
        VNET_BUFFER_F_LOOP_COUNTER_VALID, VNET_BUFFER_F_OFFLOAD, VNET_BUFFER_F_QOS_DATA_VALID,
        VNET_BUFFER_F_SPAN_CLONE, VNET_BUFFER_F_VLAN_1_DEEP, VNET_BUFFER_F_VLAN_2_DEEP,
        feature_main, vlib_rx_or_tx_t_VLIB_RX, vlib_rx_or_tx_t_VLIB_TX, vnet_buffer_opaque_t,
    },
    opaque::Opaque,
    vnet::types::SwIfIndex,
};

bitflags! {
    /// VNET buffer flags
    pub struct BufferFlags: u32 {
        const L4_CHECKSUM_COMPUTED = VNET_BUFFER_F_L4_CHECKSUM_COMPUTED as u32;
        const L4_CHECKSUM_CORRECT = VNET_BUFFER_F_L4_CHECKSUM_CORRECT as u32;
        const VLAN_2_DEEP = VNET_BUFFER_F_VLAN_2_DEEP as u32;
        const VLAN_1_DEEP = VNET_BUFFER_F_VLAN_1_DEEP as u32;
        const SPAN_CLONE = VNET_BUFFER_F_SPAN_CLONE as u32;
        const LOOP_COUNTER_VALID = VNET_BUFFER_F_LOOP_COUNTER_VALID as u32;
        const LOCALLY_ORIGINATED = VNET_BUFFER_F_LOCALLY_ORIGINATED as u32;
        const IS_IP4 = VNET_BUFFER_F_IS_IP4 as u32;
        const IS_IP6 = VNET_BUFFER_F_IS_IP6 as u32;
        const OFFLOAD = VNET_BUFFER_F_OFFLOAD as u32;
        const IS_NATED = VNET_BUFFER_F_IS_NATED as u32;
        const L2_HDR_OFFSET_VALID = VNET_BUFFER_F_L2_HDR_OFFSET_VALID as u32;
        const L3_HDR_OFFSET_VALID = VNET_BUFFER_F_L3_HDR_OFFSET_VALID as u32;
        const L4_HDR_OFFSET_VALID = VNET_BUFFER_F_L4_HDR_OFFSET_VALID as u32;
        const FLOW_REPORT = VNET_BUFFER_F_FLOW_REPORT as u32;
        const IS_DVR = VNET_BUFFER_F_IS_DVR as u32;
        const QOS_DATA_VALID = VNET_BUFFER_F_QOS_DATA_VALID as u32;
        const GSO = VNET_BUFFER_F_GSO as u32;
        const AVAIL1 = VNET_BUFFER_F_AVAIL1 as u32;
        const AVAIL2 = VNET_BUFFER_F_AVAIL2 as u32;
        const AVAIL3 = VNET_BUFFER_F_AVAIL3 as u32;
        const AVAIL4 = VNET_BUFFER_F_AVAIL4 as u32;
        const AVAIL5 = VNET_BUFFER_F_AVAIL5 as u32;
        const AVAIL6 = VNET_BUFFER_F_AVAIL6 as u32;
        const AVAIL7 = VNET_BUFFER_F_AVAIL7 as u32;
        const AVAIL8 = VNET_BUFFER_F_AVAIL8 as u32;
        const AVAIL9 = VNET_BUFFER_F_AVAIL9 as u32;

        // vlib flags not represented here
        const _ = !0;
    }
}

impl BufferFlags {
    /// Get the VLIB buffer flags from the VNET buffer flags
    pub fn as_vlib_flags(&self) -> crate::vlib::buffer::BufferFlags {
        crate::vlib::buffer::BufferFlags::from_bits_retain(self.bits())
    }
}

impl crate::vlib::buffer::BufferFlags {
    /// Get the VNET buffer flags from the VLIB buffer flags
    pub fn vnet_flags(&self) -> BufferFlags {
        BufferFlags::from_bits_retain(self.bits())
    }
}

/// Reference to a VNET buffer
///
/// A `&mut BufferRef` is equivalent to a `vnet_buffer_opaque_t *` in C (a `*vnet_buffer_opaque_t`
/// in Rust).
#[repr(transparent)]
pub struct BufferRef(Opaque);

impl BufferRef {
    /// Create a `&BufferRef` from a raw pointer
    ///
    /// # Safety
    ///
    /// - The pointer must be a valid and properly initialised `vnet_buffer_opaque_t` (i.e. the
    ///   `opaque` field of a `vlib_buffer_t`), and must stay valid for the lifetime of the returned
    ///   object.
    /// - During that lifetime, the `vnet_buffer_opaque_t` must not be mutated other than through
    ///   the returned object (or references and pointers derived from it).
    #[inline(always)]
    pub unsafe fn from_ptr<'a>(ptr: *const vnet_buffer_opaque_t) -> &'a BufferRef {
        // SAFETY: The safety requirements are documented in the function's safety comment.
        unsafe { &*(ptr as *mut _) }
    }

    /// Create a `&mut BufferRef` from a raw pointer
    ///
    /// # Safety
    ///
    /// - The pointer must be a valid and properly initialised `vnet_buffer_opaque_t` (i.e. the
    ///   `opaque` field of a `vlib_buffer_t`), and must stay valid for the lifetime of the returned
    ///   object.
    /// - During that lifetime, the `vnet_buffer_opaque_t` must not be mutated other than through
    ///   the returned object (or references and pointers derived from it).
    #[inline(always)]
    pub unsafe fn from_ptr_mut<'a>(ptr: *mut vnet_buffer_opaque_t) -> &'a mut BufferRef {
        // SAFETY: The safety requirements are documented in the function's safety comment.
        unsafe { &mut *(ptr as *mut _) }
    }

    /// Returns the raw pointer to the underlying `vnet_buffer_opaque_t`
    #[inline(always)]
    pub fn as_ptr(&self) -> *mut vnet_buffer_opaque_t {
        self as *const _ as *mut _
    }

    /// Returns the index of the receive software interface
    pub fn rx_sw_if_index(&self) -> SwIfIndex {
        // SAFETY: since the reference to self is valid, so must be the pointer
        SwIfIndex::new(unsafe { (*self.as_ptr()).sw_if_index[vlib_rx_or_tx_t_VLIB_RX as usize] })
    }

    /// Set the index of the receive software interface
    pub fn set_rx_sw_if_index(&mut self, sw_if_index: SwIfIndex) {
        // SAFETY: since the reference to self is valid, so must be the pointer
        unsafe {
            (*self.as_ptr()).sw_if_index[vlib_rx_or_tx_t_VLIB_RX as usize] = sw_if_index.into()
        };
    }

    /// Returns the index of the transmit software interface
    pub fn tx_sw_if_index(&self) -> Option<SwIfIndex> {
        // SAFETY: since the reference to self is valid, so must be the pointer
        let sw_if_index = unsafe { (*self.as_ptr()).sw_if_index[vlib_rx_or_tx_t_VLIB_TX as usize] };
        if sw_if_index == u32::MAX {
            None
        } else {
            Some(sw_if_index.into())
        }
    }

    /// Set the index of the transmit software interface
    ///
    /// If `sw_if_index` is `None` then it will be set to [`u32::MAX`], which indicates to
    /// various nodes to use the interface from forwarding lookups.
    pub fn set_tx_sw_if_index(&mut self, sw_if_index: Option<SwIfIndex>) {
        let sw_if_index = sw_if_index.map(u32::from).unwrap_or(u32::MAX);
        // SAFETY: since the reference to self is valid, so must be the pointer
        unsafe { (*self.as_ptr()).sw_if_index[vlib_rx_or_tx_t_VLIB_TX as usize] = sw_if_index };
    }
}

impl<FeatureData> crate::vlib::BufferRef<FeatureData> {
    pub fn vnet_buffer(&self) -> &BufferRef {
        let ptr = &self.as_metadata().opaque as *const _;
        // SAFETY: ptr is valid since reference to self is valid, and the representation is a
        // valid `vnet_buffer_opaque_t`
        unsafe { BufferRef::from_ptr(ptr as *const vnet_buffer_opaque_t) }
    }

    pub fn vnet_buffer_mut(&mut self) -> &mut BufferRef {
        let ptr = &mut self.as_metadata_mut().opaque as *mut _;
        // SAFETY: ptr is valid since reference to self is valid, and the representation is a
        // valid `vnet_buffer_opaque_t`
        unsafe { BufferRef::from_ptr_mut(ptr as *mut vnet_buffer_opaque_t) }
    }
}

/// Returns VNET config data for the given config index
///
/// In the process, the config index is advanced to the next one.
///
/// # Safety
///
/// - `config_string_heap` must be a valid pointer to a contiguous heap of `u32` values.
/// - `*config_index` must be a valid index into the heap: `index + (size_of::<FeatureData>() /
///   size_of::<u32>()) + 1 <= heap_length` must be satisfied, where `heap_length` is the
///   number of `u32` elements in the heap. Additionally, the memory at
///   `(*cm).config_string_heap.add(index)` must be properly aligned for `FeatureData` and
///   contain valid data of that type, followed by a valid `u32` next-index value.
/// - `FeatureData` must exactly match the type that was stored at this config index during
///   configuration creation, including any alignment and representation requirements.
#[inline(always)]
unsafe fn vnet_get_config_data<FeatureData: Copy>(
    config_string_heap: *const u32,
    config_index: &mut u32,
) -> (u32, FeatureData) {
    const {
        assert!(
            std::mem::align_of::<FeatureData>() <= crate::vnet::feature::FEATURE_DATA_ALIGN,
            "Node::FeatureData alignment is too large"
        );
    }
    // SAFETY: function preconditions mean that this pointer arithmetic is valid and matches what
    // VPP expects, and the data is suitably aligned since the heap is u32-aligned and
    // FeatureData's alignment has been checked above to be no greater than that
    unsafe {
        let index = *config_index;

        let d = config_string_heap.add(index as usize);

        let n = std::mem::size_of::<FeatureData>().div_ceil(std::mem::size_of_val(&*d));

        // The last u32 is the next index
        let next = *d.add(n);

        // Advance config index to next config
        *config_index = index + n as u32 + 1;

        (next, *(d as *const FeatureData))
    }
}

impl<FeatureData: Copy> crate::vlib::BufferRef<FeatureData> {
    /// Get the next feature node and feature data for this buffer
    ///
    /// Used when continuing to the next feature node in a node invoked from a feature arc.
    ///
    /// # Safety
    ///
    /// Must only be used from nodes when invoked from a feature arc.
    #[inline(always)]
    pub unsafe fn vnet_feature_next(&mut self) -> (u32, FeatureData) {
        // SAFETY: method precondition means that `current_config_index` is a valid index into
        // `feature_main.shared_feature_config_heap`.
        // Access to `feature_main.shared_feature_config_heap` is safe without locking because VPP only
        // modifies this during init, before any buffers are allocated.
        unsafe {
            vnet_get_config_data(
                feature_main.shared_feature_config_heap,
                self.current_config_index_mut(),
            )
        }
    }

    /// The buffer's feature config index: its position in its arc's feature config string.
    ///
    /// Two buffers with equal indices on the same arc are at the same point of the same config
    /// string, so [`Self::vnet_feature_next`] yields the same next node and the same advanced
    /// index for both.
    #[inline(always)]
    pub fn current_config_index(&self) -> u32 {
        // SAFETY: plain u32 read of an initialised metadata field of a valid buffer
        unsafe { self.as_metadata().__bindgen_anon_1.current_config_index }
    }

    /// Get a mutable reference to the current config index.
    ///
    /// See [`Self::current_config_index`].
    #[inline(always)]
    pub fn current_config_index_mut(&mut self) -> &mut u32 {
        // SAFETY: reads through the reference are sound because it's from initialised metadata
        // field of a valid buffer. Writes through the reference are sound because both members
        // are u32 and so no value written to the reference can be invalid for the other member.
        unsafe { &mut self.as_metadata_mut().__bindgen_anon_1.current_config_index }
    }
}

#[cfg(test)]
mod tests {
    use crate::{bindings::vlib_buffer_t, vlib, vnet::types::SwIfIndex};

    #[test]
    fn sw_if_index() {
        let mut buffer = vlib_buffer_t::default();
        // SAFETY: the buffer is valid and initialised, and is only accessed through the returned
        // reference for its lifetime
        let b = unsafe { vlib::BufferRef::<()>::from_ptr_mut(&mut buffer) };

        b.vnet_buffer_mut().set_rx_sw_if_index(SwIfIndex::new(1));
        b.vnet_buffer_mut()
            .set_tx_sw_if_index(Some(SwIfIndex::new(2)));
        assert_eq!(b.vnet_buffer().rx_sw_if_index(), SwIfIndex::new(1));
        assert_eq!(b.vnet_buffer().tx_sw_if_index(), Some(SwIfIndex::new(2)));

        b.vnet_buffer_mut().set_tx_sw_if_index(None);
        assert_eq!(b.vnet_buffer().rx_sw_if_index(), SwIfIndex::new(1));
        assert_eq!(b.vnet_buffer().tx_sw_if_index(), None);
    }
}
