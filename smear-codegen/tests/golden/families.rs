/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
pub mod app {
    #[derive(Debug, Clone)]
    pub struct Inner {
        id: ::packvec::Utf8Bytes,
    }
    impl Inner {
        /// Creates a new `Inner`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(id: ::packvec::Utf8Bytes) -> Self {
            Self { id, }
        }
        /// Returns the pinned view of `id`.
        pub fn id(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.id)
        }
        /// Returns a mutable reference to `id`.
        pub const fn id_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.id
        }
        /// Returns a reference to `id`.
        pub const fn id_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.id
        }
        /// Returns a mutable reference to `id`.
        pub const fn id_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.id
        }
        /// Returns `id` by value, consuming `self`.
        pub fn into_id(self,) -> ::packvec::Utf8Bytes {
            self.id
        }
        /// Sets `id`.
        pub fn set_id(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.id = __vitrina_value;
            self
        }
        /// Sets `id` and returns `self`.
        #[must_use]
        pub fn with_id(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.id = __vitrina_value;
            self
        }
        /// Clears `id`.
        pub fn clear_id(&mut self,) -> &mut Self {
            self.id = ::core::default::Default::default();
            self
        }
        /// Updates `id` in place with `f`.
        pub fn update_id(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.id);
            self
        }
        /// Clears `id` and returns `self`.
        #[must_use]
        pub fn without_id(mut self,) -> Self {
            self.id = ::core::default::Default::default();
            self
        }
        /// Takes `id` out, leaving its default value.
        pub fn take_id(&mut self,) -> ::packvec::Utf8Bytes { ::core::mem::take(&mut self.id) }
    }
    impl ::vitrina::Viewable for Inner {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Inner {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Inner {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Inner {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Inner {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Inner {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    #[allow(clippy::mutable_key_type)]
    #[allow(clippy::too_many_arguments)]
    pub struct Families {
        count: ::core::primitive::i32,
        nz: ::core::num::NonZero< ::core::primitive::u32> ,
        inner: super::app::Inner,
        active: ::core::primitive::bool,
        opt_count: ::core::option::Option< ::core::primitive::i32> ,
        opt_text: ::core::option::Option< ::packvec::Utf8Bytes> ,
        opt_bool: ::core::option::Option< ::core::primitive::bool> ,
        tags: ::std::vec::Vec< ::packvec::Utf8Bytes> ,
        labels: ::std::vec::Vec< ::core::primitive::i32> ,
        boxed: ::std::boxed::Box<super::app::Inner> ,
        scores: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > ,
    }
    #[allow(clippy::mutable_key_type)]
    #[allow(clippy::too_many_arguments)]
    impl Families {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_count: ::core::primitive::i32,
            __vitrina_nz: ::core::num::NonZero< ::core::primitive::u32> ,
            __vitrina_inner: super::app::Inner,
            __vitrina_active: ::core::primitive::bool,
            __vitrina_tags: ::std::vec::Vec< ::packvec::Utf8Bytes> ,
            __vitrina_labels: ::std::vec::Vec< ::core::primitive::i32> ,
            __vitrina_boxed: ::std::boxed::Box<super::app::Inner> ,
            __vitrina_scores: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            Self {
                count: __vitrina_count,
                nz: __vitrina_nz,
                inner: __vitrina_inner,
                active: __vitrina_active,
                opt_count: ::core::option::Option::None,
                opt_text: ::core::option::Option::None,
                opt_bool: ::core::option::Option::None,
                tags: __vitrina_tags,
                labels: __vitrina_labels,
                boxed: __vitrina_boxed,
                scores: __vitrina_scores,
            }
        }
        /// Creates a new `Families`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            count: ::core::primitive::i32,
            nz: ::core::num::NonZero< ::core::primitive::u32> ,
            inner: super::app::Inner,
            active: ::core::primitive::bool,
            tags: ::std::vec::Vec< ::packvec::Utf8Bytes> ,
            labels: ::std::vec::Vec< ::core::primitive::i32> ,
            boxed: ::std::boxed::Box<super::app::Inner> ,
            scores: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            Self::__vitrina_ctor_0(count, nz, inner, active, tags, labels, boxed, scores)
        }
        /// Returns a copy of `count`.
        pub const fn count(&self,) -> ::core::primitive::i32 {
            self.count
        }
        /// Returns a mutable reference to `count`.
        pub const fn count_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.count
        }
        /// Returns a reference to `count`.
        pub const fn count_ref(&self,) -> & ::core::primitive::i32 {
            &self.count
        }
        /// Returns a mutable reference to `count`.
        pub const fn count_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.count
        }
        /// Returns `count` by value, consuming `self`.
        pub fn into_count(self,) -> ::core::primitive::i32 {
            self.count
        }
        /// Sets `count`.
        pub const fn set_count(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.count = __vitrina_value;
            self
        }
        /// Sets `count` and returns `self`.
        #[must_use]
        pub const fn with_count(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.count = __vitrina_value;
            self
        }
        /// Clears `count`.
        pub fn clear_count(&mut self,) -> &mut Self {
            self.count = ::core::default::Default::default();
            self
        }
        /// Updates `count` in place with `f`.
        pub fn update_count(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.count);
            self
        }
        /// Clears `count` and returns `self`.
        #[must_use]
        pub fn without_count(mut self,) -> Self {
            self.count = ::core::default::Default::default();
            self
        }
        /// Takes `count` out, leaving its default value.
        pub fn take_count(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.count)
        }
        /// Returns a copy of `nz`.
        pub const fn nz(&self,) -> ::core::num::NonZero< ::core::primitive::u32> {
            self.nz
        }
        /// Returns a mutable reference to `nz`.
        pub const fn nz_mut(&mut self,) -> &mut ::core::num::NonZero< ::core::primitive::u32> {
            &mut self.nz
        }
        /// Returns a reference to `nz`.
        pub const fn nz_ref(&self,) -> & ::core::num::NonZero< ::core::primitive::u32> {
            &self.nz
        }
        /// Returns a mutable reference to `nz`.
        pub const fn nz_ref_mut(&mut self,) -> &mut ::core::num::NonZero< ::core::primitive::u32> {
            &mut self.nz
        }
        /// Returns `nz` by value, consuming `self`.
        pub fn into_nz(self,) -> ::core::num::NonZero< ::core::primitive::u32> {
            self.nz
        }
        /// Sets `nz`.
        pub const fn set_nz(
            &mut self,
            __vitrina_value: ::core::num::NonZero< ::core::primitive::u32>
        ) -> &mut Self {
            self.nz = __vitrina_value;
            self
        }
        /// Sets `nz` and returns `self`.
        #[must_use]
        pub const fn with_nz(
            mut self,
            __vitrina_value: ::core::num::NonZero< ::core::primitive::u32>
        ) -> Self {
            self.nz = __vitrina_value;
            self
        }
        /// Updates `nz` in place with `f`.
        pub fn update_nz(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::num::NonZero< ::core::primitive::u32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.nz);
            self
        }
        /// Returns a reference to `inner`.
        pub const fn inner(&self,) -> &super::app::Inner {
            &self.inner
        }
        /// Returns a mutable reference to `inner`.
        pub const fn inner_mut(&mut self,) -> &mut super::app::Inner {
            &mut self.inner
        }
        /// Returns a reference to `inner`.
        pub const fn inner_ref(&self,) -> &super::app::Inner {
            &self.inner
        }
        /// Returns a mutable reference to `inner`.
        pub const fn inner_ref_mut(&mut self,) -> &mut super::app::Inner {
            &mut self.inner
        }
        /// Returns `inner` by value, consuming `self`.
        pub fn into_inner(self,) -> super::app::Inner {
            self.inner
        }
        /// Sets `inner`.
        pub fn set_inner(&mut self, __vitrina_value: super::app::Inner) -> &mut Self {
            self.inner = __vitrina_value;
            self
        }
        /// Sets `inner` and returns `self`.
        #[must_use]
        pub fn with_inner(mut self, __vitrina_value: super::app::Inner) -> Self {
            self.inner = __vitrina_value;
            self
        }
        /// Updates `inner` in place with `f`.
        pub fn update_inner(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Inner)
        ) -> &mut Self {
            __vitrina_f(&mut self.inner);
            self
        }
        /// Returns a copy of `active`.
        pub const fn active(&self,) -> ::core::primitive::bool {
            self.active
        }
        /// Returns a mutable reference to `active`.
        pub const fn active_mut(&mut self,) -> &mut ::core::primitive::bool {
            &mut self.active
        }
        /// Returns a reference to `active`.
        pub const fn active_ref(&self,) -> & ::core::primitive::bool {
            &self.active
        }
        /// Returns a mutable reference to `active`.
        pub const fn active_ref_mut(&mut self,) -> &mut ::core::primitive::bool {
            &mut self.active
        }
        /// Returns `active` by value, consuming `self`.
        pub fn into_active(self,) -> ::core::primitive::bool {
            self.active
        }
        /// Sets `active`.
        pub const fn set_active(&mut self, __vitrina_value: ::core::primitive::bool) -> &mut Self {
            self.active = __vitrina_value;
            self
        }
        /// Sets `active` and returns `self`.
        #[must_use]
        pub const fn with_active(mut self, __vitrina_value: ::core::primitive::bool) -> Self {
            self.active = __vitrina_value;
            self
        }
        /// Clears `active`.
        pub fn clear_active(&mut self,) -> &mut Self {
            self.active = ::core::default::Default::default();
            self
        }
        /// Updates `active` in place with `f`.
        pub fn update_active(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::bool)
        ) -> &mut Self {
            __vitrina_f(&mut self.active);
            self
        }
        /// Clears `active` and returns `self`.
        #[must_use]
        pub fn without_active(mut self,) -> Self {
            self.active = ::core::default::Default::default();
            self
        }
        /// Takes `active` out, leaving its default value.
        pub fn take_active(&mut self,) -> ::core::primitive::bool {
            ::core::mem::take(&mut self.active)
        }
        /// Flips `active`.
        pub const fn toggle_active(&mut self,) -> &mut Self {
            let __vitrina_prev: ::core::primitive::bool = self.active;
            self.active = !__vitrina_prev;
            self
        }
        /// Sets `active` to `true` when `cond` holds.
        pub const fn set_active_if(
            &mut self,
            __vitrina_cond: ::core::primitive::bool
        ) -> &mut Self {
            if __vitrina_cond {
                self.active = true;
            }
            self
        }
        /// Sets `active` to `true` when `cond` holds, and returns `self`.
        #[must_use]
        pub const fn with_active_if(mut self, __vitrina_cond: ::core::primitive::bool) -> Self {
            if __vitrina_cond {
                self.active = true;
            }
            self
        }
        /// Returns a copy of `opt_count`.
        pub const fn opt_count(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.opt_count
        }
        /// Returns `opt_count` as an `Option` of a mutable reference.
        pub const fn opt_count_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.opt_count)
        }
        /// Returns `opt_count` as an `Option` of a reference.
        pub const fn opt_count_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.opt_count)
        }
        /// Returns `opt_count` as an `Option` of a mutable reference.
        pub const fn opt_count_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.opt_count)
        }
        /// Returns `opt_count` by value, consuming `self`.
        pub fn into_opt_count(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.opt_count
        }
        /// Sets `opt_count`.
        pub const fn set_opt_count(
            &mut self,
            __vitrina_value: ::core::primitive::i32
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt_count = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `opt_count` and returns `self`.
        #[must_use]
        pub const fn with_opt_count(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt_count = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `opt_count`.
        pub const fn clear_opt_count(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt_count = ::core::option::Option::None;
            self
        }
        /// Updates `opt_count` in place with `f`.
        pub fn update_opt_count(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.opt_count);
            self
        }
        /// Sets `opt_count` to `value` (or `None` to clear it).
        pub const fn maybe_set_opt_count(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt_count = __vitrina_value;
            self
        }
        /// Sets `opt_count` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_opt_count(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt_count = __vitrina_value;
            self
        }
        /// Clears `opt_count` and returns `self`.
        #[must_use]
        pub const fn without_opt_count(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt_count = ::core::option::Option::None;
            self
        }
        /// Takes `opt_count` out, leaving its default value.
        pub fn take_opt_count(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.opt_count)
        }
        /// Returns the pinned view of `opt_text`.
        #[allow(clippy::unnecessary_unwrap)]
        pub fn opt_text(&self,) -> ::core::option::Option< & ::core::primitive::str> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            if ::core::option::Option::is_some(&self.opt_text) {
                ::core::option::Option::Some(
                    < ::packvec::Utf8Bytes> ::as_str(
                        ::core::option::Option::unwrap(
                            ::core::option::Option::as_ref(&self.opt_text)
                        )
                    )
                )
            } else { ::core::option::Option::None }
        }
        /// Returns `opt_text` as an `Option` of a mutable reference.
        pub const fn opt_text_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.opt_text)
        }
        /// Returns `opt_text` as an `Option` of a reference.
        pub const fn opt_text_ref(&self,) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_ref(&self.opt_text)
        }
        /// Returns `opt_text` as an `Option` of a mutable reference.
        pub const fn opt_text_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.opt_text)
        }
        /// Returns `opt_text` by value, consuming `self`.
        pub fn into_opt_text(self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            self.opt_text
        }
        /// Sets `opt_text`.
        pub fn set_opt_text(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.opt_text = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `opt_text` and returns `self`.
        #[must_use]
        pub fn with_opt_text(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.opt_text = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `opt_text`.
        pub fn clear_opt_text(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.opt_text = ::core::option::Option::None;
            self
        }
        /// Updates `opt_text` in place with `f`.
        pub fn update_opt_text(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.opt_text);
            self
        }
        /// Sets `opt_text` to `value` (or `None` to clear it).
        pub fn maybe_set_opt_text(
            &mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.opt_text = __vitrina_value;
            self
        }
        /// Sets `opt_text` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_opt_text(
            mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.opt_text = __vitrina_value;
            self
        }
        /// Clears `opt_text` and returns `self`.
        #[must_use]
        pub fn without_opt_text(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.opt_text = ::core::option::Option::None;
            self
        }
        /// Takes `opt_text` out, leaving its default value.
        pub fn take_opt_text(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.opt_text)
        }
        /// Returns a copy of `opt_bool`.
        pub const fn opt_bool(&self,) -> ::core::option::Option< ::core::primitive::bool> {
            self.opt_bool
        }
        /// Returns `opt_bool` as an `Option` of a mutable reference.
        pub const fn opt_bool_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::bool> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            ::core::option::Option::as_mut(&mut self.opt_bool)
        }
        /// Returns `opt_bool` as an `Option` of a reference.
        pub const fn opt_bool_ref(&self,) -> ::core::option::Option< & ::core::primitive::bool> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            ::core::option::Option::as_ref(&self.opt_bool)
        }
        /// Returns `opt_bool` as an `Option` of a mutable reference.
        pub const fn opt_bool_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::bool> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            ::core::option::Option::as_mut(&mut self.opt_bool)
        }
        /// Returns `opt_bool` by value, consuming `self`.
        pub fn into_opt_bool(self,) -> ::core::option::Option< ::core::primitive::bool> {
            self.opt_bool
        }
        /// Sets `opt_bool`.
        pub const fn set_opt_bool(
            &mut self,
            __vitrina_value: ::core::primitive::bool
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.opt_bool = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `opt_bool` and returns `self`.
        #[must_use]
        pub const fn with_opt_bool(mut self, __vitrina_value: ::core::primitive::bool) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.opt_bool = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `opt_bool`.
        pub const fn clear_opt_bool(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.opt_bool = ::core::option::Option::None;
            self
        }
        /// Updates `opt_bool` in place with `f`.
        pub fn update_opt_bool(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::bool>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.opt_bool);
            self
        }
        /// Sets `opt_bool` to `value` (or `None` to clear it).
        pub const fn maybe_set_opt_bool(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::bool>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.opt_bool = __vitrina_value;
            self
        }
        /// Sets `opt_bool` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_opt_bool(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::bool>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.opt_bool = __vitrina_value;
            self
        }
        /// Clears `opt_bool` and returns `self`.
        #[must_use]
        pub const fn without_opt_bool(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.opt_bool = ::core::option::Option::None;
            self
        }
        /// Takes `opt_bool` out, leaving its default value.
        pub fn take_opt_bool(&mut self,) -> ::core::option::Option< ::core::primitive::bool> {
            ::core::mem::take(&mut self.opt_bool)
        }
        /// Returns the pinned view of `tags`.
        pub const fn tags(&self,) -> &[::packvec::Utf8Bytes] {
            ::std::vec::Vec::as_slice(&self.tags)
        }
        /// Returns the pinned mutable view of `tags`.
        pub const fn tags_mut(&mut self,) -> &mut [::packvec::Utf8Bytes] {
            ::std::vec::Vec::as_mut_slice(&mut self.tags)
        }
        /// Returns a reference to `tags`.
        pub const fn tags_ref(&self,) -> & ::std::vec::Vec< ::packvec::Utf8Bytes> {
            &self.tags
        }
        /// Returns a mutable reference to `tags`.
        pub const fn tags_ref_mut(&mut self,) -> &mut ::std::vec::Vec< ::packvec::Utf8Bytes> {
            &mut self.tags
        }
        /// Returns `tags` by value, consuming `self`.
        pub fn into_tags(self,) -> ::std::vec::Vec< ::packvec::Utf8Bytes> {
            self.tags
        }
        /// Sets `tags`.
        pub fn set_tags(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.tags = __vitrina_value;
            self
        }
        /// Sets `tags` and returns `self`.
        #[must_use]
        pub fn with_tags(
            mut self,
            __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>
        ) -> Self {
            self.tags = __vitrina_value;
            self
        }
        /// Clears `tags`.
        pub fn clear_tags(&mut self,) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.tags,
                0
            );
            self
        }
        /// Updates `tags` in place with `f`.
        pub fn update_tags(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec< ::packvec::Utf8Bytes>)
        ) -> &mut Self {
            __vitrina_f(&mut self.tags);
            self
        }
        /// Clears `tags` and returns `self`.
        #[must_use]
        pub fn without_tags(mut self,) -> Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.tags,
                0
            );
            self
        }
        /// Takes `tags` out, leaving its default value.
        pub fn take_tags(&mut self,) -> ::std::vec::Vec< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.tags)
        }
        /// Returns the number of items in `tags`.
        pub fn tags_len(&self,) -> ::core::primitive::usize {
            <[
                ::packvec::Utf8Bytes
            ]> ::len(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.tags
                )
            )
        }
        /// Returns whether `tags` is empty.
        pub fn tags_is_empty(&self,) -> ::core::primitive::bool {
            <[
                ::packvec::Utf8Bytes
            ]> ::is_empty(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.tags
                )
            )
        }
        /// Returns the item of `tags` at `index`, if any.
        pub fn tag_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::get(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.tags
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `tags` at `index`, mutably, if any.
        pub fn tag_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::get_mut(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.tags
                ),
                __vitrina_index
            )
        }
        /// Returns whether `tags` contains `value`.
        pub fn contains_tag<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec< ::packvec::Utf8Bytes> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.tags,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `tags`.
        pub fn tags_iter(&self,) -> ::core::slice::Iter<'_, ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::iter(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.tags
                )
            )
        }
        /// Returns a mutable iterator over the items of `tags`.
        pub fn tags_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::iter_mut(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.tags
                )
            )
        }
        /// Appends `value` to `tags`.
        pub fn push_tag(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::push(
                &mut self.tags,
                __vitrina_value
            );
            self
        }
        /// Appends `value` to `tags` and returns `self`.
        #[must_use]
        pub fn with_tag(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::push(
                &mut self.tags,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `tags`.
        pub fn tags_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::packvec::Utf8Bytes>
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::extend_from(
                &mut self.tags,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `tags` at `index`.
        pub fn insert_tag(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: ::packvec::Utf8Bytes
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::insert(
                &mut self.tags,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `tags` at `index`.
        pub fn remove_tag(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::packvec::Utf8Bytes {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::remove(
                &mut self.tags,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `tags`, if any.
        pub fn pop_tag(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::pop(&mut self.tags)
        }
        /// Keeps only the items of `tags` for which `f` returns `true`.
        pub fn tags_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(& ::packvec::Utf8Bytes) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::retain(
                &mut self.tags,
                __vitrina_f
            );
            self
        }
        /// Shortens `tags` to at most `len` items.
        pub fn tags_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.tags,
                __vitrina_len
            );
            self
        }
        /// Returns the pinned view of `labels`.
        pub const fn labels(&self,) -> &[::core::primitive::i32] {
            ::std::vec::Vec::as_slice(&self.labels)
        }
        /// Returns the pinned mutable view of `labels`.
        pub const fn labels_mut(&mut self,) -> &mut [::core::primitive::i32] {
            ::std::vec::Vec::as_mut_slice(&mut self.labels)
        }
        /// Returns a reference to `labels`.
        pub const fn labels_ref(&self,) -> & ::std::vec::Vec< ::core::primitive::i32> {
            &self.labels
        }
        /// Returns a mutable reference to `labels`.
        pub const fn labels_ref_mut(&mut self,) -> &mut ::std::vec::Vec< ::core::primitive::i32> {
            &mut self.labels
        }
        /// Returns `labels` by value, consuming `self`.
        pub fn into_labels(self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            self.labels
        }
        /// Sets `labels`.
        pub fn set_labels(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> &mut Self {
            self.labels = __vitrina_value;
            self
        }
        /// Sets `labels` and returns `self`.
        #[must_use]
        pub fn with_labels(
            mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> Self {
            self.labels = __vitrina_value;
            self
        }
        /// Clears `labels`.
        pub fn clear_labels(&mut self,) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.labels,
                0
            );
            self
        }
        /// Updates `labels` in place with `f`.
        pub fn update_labels(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec< ::core::primitive::i32>)
        ) -> &mut Self {
            __vitrina_f(&mut self.labels);
            self
        }
        /// Clears `labels` and returns `self`.
        #[must_use]
        pub fn without_labels(mut self,) -> Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.labels,
                0
            );
            self
        }
        /// Takes `labels` out, leaving its default value.
        pub fn take_labels(&mut self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            ::core::mem::take(&mut self.labels)
        }
        /// Returns the number of items in `labels`.
        pub fn labels_len(&self,) -> ::core::primitive::usize {
            <[
                ::core::primitive::i32
            ]> ::len(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.labels
                )
            )
        }
        /// Returns whether `labels` is empty.
        pub fn labels_is_empty(&self,) -> ::core::primitive::bool {
            <[
                ::core::primitive::i32
            ]> ::is_empty(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.labels
                )
            )
        }
        /// Returns the item of `labels` at `index`, if any.
        pub fn labels_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< & ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.labels
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `labels` at `index`, mutably, if any.
        pub fn labels_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.labels
                ),
                __vitrina_index
            )
        }
        /// Returns whether `labels` contains `value`.
        pub fn labels_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec< ::core::primitive::i32> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.labels,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `labels`.
        pub fn labels_iter(&self,) -> ::core::slice::Iter<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.labels
                )
            )
        }
        /// Returns a mutable iterator over the items of `labels`.
        pub fn labels_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.labels
                )
            )
        }
        /// Appends `value` to `labels`.
        pub fn labels_push(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::push(
                &mut self.labels,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `labels`.
        pub fn labels_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::core::primitive::i32>
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::extend_from(
                &mut self.labels,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `labels` at `index`.
        pub fn labels_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: ::core::primitive::i32
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::insert(
                &mut self.labels,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `labels` at `index`.
        pub fn labels_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::primitive::i32 {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::remove(
                &mut self.labels,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `labels`, if any.
        pub fn labels_pop(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::pop(
                &mut self.labels
            )
        }
        /// Keeps only the items of `labels` for which `f` returns `true`.
        pub fn labels_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::core::primitive::i32
            ) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::retain(
                &mut self.labels,
                __vitrina_f
            );
            self
        }
        /// Shortens `labels` to at most `len` items.
        pub fn labels_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.labels,
                __vitrina_len
            );
            self
        }
        /// Returns the view of `boxed`.
        pub const fn boxed(&self,) -> ::vitrina::View<'_, ::std::boxed::Box<super::app::Inner> > {
            << ::std::boxed::Box<super::app::Inner> as ::vitrina::ConstViewable> ::Viewer> ::view(
                & < ::std::boxed::Box<super::app::Inner> as ::vitrina::ConstViewable> ::VIEWER,
                &self.boxed
            )
        }
        /// Returns the mutable view of `boxed`.
        pub const fn boxed_mut(&mut self,) -> ::vitrina::ViewMut<'_, ::std::boxed::Box<super::app::Inner> > {
            << ::std::boxed::Box<super::app::Inner> as ::vitrina::ConstViewableMut> ::ViewerMut> ::view_mut(
                & < ::std::boxed::Box<super::app::Inner> as ::vitrina::ConstViewableMut> ::VIEWER_MUT,
                &mut self.boxed
            )
        }
        /// Returns a reference to `boxed`.
        pub const fn boxed_ref(&self,) -> & ::std::boxed::Box<super::app::Inner> {
            &self.boxed
        }
        /// Returns a mutable reference to `boxed`.
        pub const fn boxed_ref_mut(&mut self,) -> &mut ::std::boxed::Box<super::app::Inner> {
            &mut self.boxed
        }
        /// Returns `boxed` by value, consuming `self`.
        pub fn into_boxed(self,) -> ::std::boxed::Box<super::app::Inner> {
            self.boxed
        }
        /// Sets `boxed`.
        pub fn set_boxed(
            &mut self,
            __vitrina_value: ::std::boxed::Box<super::app::Inner>
        ) -> &mut Self {
            self.boxed = __vitrina_value;
            self
        }
        /// Sets `boxed` and returns `self`.
        #[must_use]
        pub fn with_boxed(mut self, __vitrina_value: ::std::boxed::Box<super::app::Inner>) -> Self {
            self.boxed = __vitrina_value;
            self
        }
        /// Updates `boxed` in place with `f`.
        pub fn update_boxed(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::boxed::Box<super::app::Inner>)
        ) -> &mut Self {
            __vitrina_f(&mut self.boxed);
            self
        }
        /// Returns a reference to `scores`.
        pub const fn scores(&self,) -> & ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &self.scores
        }
        /// Returns a mutable reference to `scores`.
        pub const fn scores_mut(
            &mut self,
        ) -> &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &mut self.scores
        }
        /// Returns a reference to `scores`.
        pub const fn scores_ref(&self,) -> & ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &self.scores
        }
        /// Returns a mutable reference to `scores`.
        pub const fn scores_ref_mut(
            &mut self,
        ) -> &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &mut self.scores
        }
        /// Returns `scores` by value, consuming `self`.
        pub fn into_scores(self,) -> ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            self.scores
        }
        /// Sets `scores`.
        pub fn set_scores(
            &mut self,
            __vitrina_value: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> &mut Self {
            self.scores = __vitrina_value;
            self
        }
        /// Sets `scores` and returns `self`.
        #[must_use]
        pub fn with_scores(
            mut self,
            __vitrina_value: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            self.scores = __vitrina_value;
            self
        }
        /// Clears `scores`.
        pub fn clear_scores(&mut self,) -> &mut Self {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::clear(
                &mut self.scores
            );
            self
        }
        /// Updates `scores` in place with `f`.
        pub fn update_scores(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.scores);
            self
        }
        /// Clears `scores` and returns `self`.
        #[must_use]
        pub fn without_scores(mut self,) -> Self {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::clear(
                &mut self.scores
            );
            self
        }
        /// Takes `scores` out, leaving its default value.
        pub fn take_scores(&mut self,) -> ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.scores
            )
        }
        /// Returns the number of entries in `scores`.
        pub fn scores_len(&self,) -> ::core::primitive::usize {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::len(
                &self.scores
            )
        }
        /// Returns whether `scores` has no entry.
        pub fn scores_is_empty(&self,) -> ::core::primitive::bool {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::is_empty(
                &self.scores
            )
        }
        /// Returns the value under `key` in `scores`, if any.
        pub fn scores_get<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< & ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::get(
                &self.scores,
                __vitrina_key
            )
        }
        /// Returns the value under `key` in `scores`, mutably, if any.
        pub fn scores_get_mut<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< &mut ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::get_mut(
                &mut self.scores,
                __vitrina_key
            )
        }
        /// Returns whether `scores` has an entry under `key`.
        pub fn scores_contains_key<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::contains_key(
                &self.scores,
                __vitrina_key
            )
        }
        /// Inserts `value` under `key` in `scores`, and returns the value it replaces, if any.
        pub fn scores_insert(
            &mut self,
            __vitrina_key: ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
            __vitrina_value: ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::insert(
                &mut self.scores,
                __vitrina_key,
                __vitrina_value
            )
        }
        /// Inserts every entry of `iter` into `scores`.
        pub fn scores_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = (
                ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
                ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
            )>
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::extend_from(
                &mut self.scores,
                __vitrina_iter
            );
            self
        }
        /// Removes the entry under `key` from `scores`, and returns its value, if any.
        pub fn scores_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::remove(
                &mut self.scores,
                __vitrina_key
            )
        }
        /// Keeps only the entries of `scores` for which `f` returns `true`.
        pub fn scores_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
                &mut ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::retain(
                &mut self.scores,
                __vitrina_f
            );
            self
        }
    }
    #[allow(clippy::mutable_key_type)]
    #[allow(clippy::too_many_arguments)]
    impl ::vitrina::Viewable for Families {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    #[allow(clippy::mutable_key_type)]
    #[allow(clippy::too_many_arguments)]
    impl ::vitrina::ViewableMut for Families {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    #[allow(clippy::mutable_key_type)]
    #[allow(clippy::too_many_arguments)]
    impl ::vitrina::ConstViewable for Families {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    #[allow(clippy::too_many_arguments)]
    impl ::vitrina::ConstViewableMut for Families {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    #[allow(clippy::too_many_arguments)]
    impl ::vitrina::ConstOptionViewable for Families {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    #[allow(clippy::too_many_arguments)]
    impl ::vitrina::ConstOptionViewableMut for Families {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
