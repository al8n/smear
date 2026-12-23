/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
impl ::vitrina::Nullness<self::Scope> for ::core::primitive::i32 {
    type NonNull = Self;
}
pub mod app {
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    pub enum Color {
        Red,
        Green,
    }
    impl Color {
        /// Returns whether `self` is `Red`.
        pub const fn is_red(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Red)
        }
        /// Returns whether `self` is `Green`.
        pub const fn is_green(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Green)
        }
        /// Returns the string form of this variant.
        pub const fn as_str(&self,) -> &'static ::core::primitive::str {
            match *self {
                Self::Red => "RED",
                Self::Green => "GREEN",
            }
        }
    }
    impl ::vitrina::Viewable for Color where Self: ::core::marker::Copy {
        type View<'a> = Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            *self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> { self }
    }
    impl ::vitrina::ViewableMut for Color where Self: ::core::marker::Copy {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> { self }
    }
    impl ::vitrina::ConstViewable for Color where Self: ::core::marker::Copy {
        type Viewer = ::vitrina::CopyViewer<Self> ;
        const VIEWER: ::vitrina::CopyViewer<Self> = ::vitrina::CopyViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Color where Self: ::core::marker::Copy {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Color where Self: ::core::marker::Copy {
        type OptionViewer = ::vitrina::OptionCopyViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionCopyViewer<Self> = ::vitrina::OptionCopyViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Color where Self: ::core::marker::Copy {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    /// What a request changes of a record: a field it leaves out is left alone, and a null clears it.
    #[derive(Debug, Clone)]
    pub struct Patch {
        id: ::packvec::Utf8Bytes,
        /// A line about the record.
        bio: ::vitrina::Presence< ::packvec::Utf8Bytes> ,
        count: ::vitrina::Presence< ::core::primitive::i32> ,
        data: ::vitrina::Presence< ::packvec::Bytes> ,
        tags: ::vitrina::Presence< ::std::vec::Vec< ::packvec::Utf8Bytes> > ,
        color: ::vitrina::Presence<super::app::Color> ,
        parent: ::vitrina::Presence< ::std::boxed::Box<super::app::Patch> > ,
        boxed: ::vitrina::Presence< ::std::boxed::Box<super::app::Color> > ,
        text: ::vitrina::Presence< ::std::string::String> ,
        limit: ::core::option::Option< ::core::primitive::i32> ,
        note: ::core::option::Option< ::packvec::Utf8Bytes> ,
    }
    impl Patch {
        #[inline(always)]
        const fn __vitrina_ctor_0_9() -> ::core::option::Option< ::core::primitive::i32> {
            ::core::option::Option::Some(10i32)
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_id: ::packvec::Utf8Bytes) -> Self {
            Self {
                id: __vitrina_id,
                bio: ::vitrina::Presence::Absent,
                count: ::vitrina::Presence::Absent,
                data: ::vitrina::Presence::Absent,
                tags: ::vitrina::Presence::Absent,
                color: ::vitrina::Presence::Absent,
                parent: ::vitrina::Presence::Absent,
                boxed: ::vitrina::Presence::Absent,
                text: ::vitrina::Presence::Absent,
                limit: Self::__vitrina_ctor_0_9(),
                note: ::core::option::Option::None,
            }
        }
        /// Creates a new `Patch`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(id: ::packvec::Utf8Bytes) -> Self {
            Self::__vitrina_ctor_0(id)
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
        pub fn take_id(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.id)
        }
        /// A line about the record.
        ///
        /// Returns the pinned view of `bio`.
        pub fn bio(&self,) -> ::vitrina::Presence< & ::core::primitive::str> {
            ::vitrina::Presence::as_deref(&self.bio)
        }
        /// A line about the record.
        ///
        /// Returns the pinned mutable view of `bio`.
        pub const fn bio_mut(&mut self,) -> ::vitrina::Presence< &mut ::packvec::Utf8Bytes> {
            ::vitrina::Presence::as_mut(&mut self.bio)
        }
        /// A line about the record.
        ///
        /// Returns the pinned view of `bio`.
        pub const fn bio_ref(&self,) -> ::vitrina::Presence< & ::packvec::Utf8Bytes> {
            ::vitrina::Presence::as_ref(&self.bio)
        }
        /// A line about the record.
        ///
        /// Returns the pinned mutable view of `bio`.
        pub const fn bio_ref_mut(&mut self,) -> ::vitrina::Presence< &mut ::packvec::Utf8Bytes> {
            ::vitrina::Presence::as_mut(&mut self.bio)
        }
        /// A line about the record.
        ///
        /// Returns `bio` by value, consuming `self`.
        pub fn into_bio(self,) -> ::vitrina::Presence< ::packvec::Utf8Bytes> {
            self.bio
        }
        /// A line about the record.
        ///
        /// Sets `bio`.
        pub fn set_bio(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.bio = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// A line about the record.
        ///
        /// Sets `bio` to `value`: absent, null or a value.
        pub fn maybe_set_bio(
            &mut self,
            __vitrina_value: ::vitrina::Presence< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.bio = __vitrina_value;
            self
        }
        /// A line about the record.
        ///
        /// Sets `bio` and returns `self`.
        #[must_use]
        pub fn with_bio(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.bio = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// A line about the record.
        ///
        /// Sets `bio` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub fn maybe_with_bio(
            mut self,
            __vitrina_value: ::vitrina::Presence< ::packvec::Utf8Bytes>
        ) -> Self {
            self.bio = __vitrina_value;
            self
        }
        /// A line about the record.
        ///
        /// Leaves `bio` out: absent, not null.
        pub fn clear_bio(&mut self,) -> &mut Self {
            self.bio = ::core::default::Default::default();
            self
        }
        /// A line about the record.
        ///
        /// Updates `bio` in place with `f`.
        pub fn update_bio(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::vitrina::Presence< ::packvec::Utf8Bytes>)
        ) -> &mut Self {
            __vitrina_f(&mut self.bio);
            self
        }
        /// A line about the record.
        ///
        /// Leaves `bio` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_bio(mut self,) -> Self {
            self.bio = ::core::default::Default::default();
            self
        }
        /// A line about the record.
        ///
        /// Takes `bio` out and leaves it absent.
        pub fn take_bio(&mut self,) -> ::vitrina::Presence< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.bio)
        }
        /// Returns a copy of `count`.
        pub const fn count(&self,) -> ::vitrina::Presence< ::core::primitive::i32> {
            self.count
        }
        /// Returns the pinned mutable view of `count`.
        pub const fn count_mut(&mut self,) -> ::vitrina::Presence< &mut ::core::primitive::i32> {
            ::vitrina::Presence::as_mut(&mut self.count)
        }
        /// Returns the pinned view of `count`.
        pub const fn count_ref(&self,) -> ::vitrina::Presence< & ::core::primitive::i32> {
            ::vitrina::Presence::as_ref(&self.count)
        }
        /// Returns the pinned mutable view of `count`.
        pub const fn count_ref_mut(
            &mut self,
        ) -> ::vitrina::Presence< &mut ::core::primitive::i32> {
            ::vitrina::Presence::as_mut(&mut self.count)
        }
        /// Returns `count` by value, consuming `self`.
        pub fn into_count(self,) -> ::vitrina::Presence< ::core::primitive::i32> {
            self.count
        }
        /// Sets `count`.
        pub const fn set_count(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.count = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `count` to `value`: absent, null or a value.
        pub const fn maybe_set_count(
            &mut self,
            __vitrina_value: ::vitrina::Presence< ::core::primitive::i32>
        ) -> &mut Self {
            self.count = __vitrina_value;
            self
        }
        /// Sets `count` and returns `self`.
        #[must_use]
        pub const fn with_count(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.count = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `count` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub const fn maybe_with_count(
            mut self,
            __vitrina_value: ::vitrina::Presence< ::core::primitive::i32>
        ) -> Self {
            self.count = __vitrina_value;
            self
        }
        /// Leaves `count` out: absent, not null.
        pub fn clear_count(&mut self,) -> &mut Self {
            self.count = ::core::default::Default::default();
            self
        }
        /// Updates `count` in place with `f`.
        pub fn update_count(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::vitrina::Presence< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.count);
            self
        }
        /// Leaves `count` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_count(mut self,) -> Self {
            self.count = ::core::default::Default::default();
            self
        }
        /// Takes `count` out and leaves it absent.
        pub fn take_count(&mut self,) -> ::vitrina::Presence< ::core::primitive::i32> {
            ::core::mem::take(&mut self.count)
        }
        /// Returns the pinned view of `data`.
        pub fn data(&self,) -> ::vitrina::Presence< &[::core::primitive::u8]> {
            ::vitrina::Presence::as_deref(&self.data)
        }
        /// Returns the pinned mutable view of `data`.
        pub const fn data_mut(&mut self,) -> ::vitrina::Presence< &mut ::packvec::Bytes> {
            ::vitrina::Presence::as_mut(&mut self.data)
        }
        /// Returns the pinned view of `data`.
        pub const fn data_ref(&self,) -> ::vitrina::Presence< & ::packvec::Bytes> {
            ::vitrina::Presence::as_ref(&self.data)
        }
        /// Returns the pinned mutable view of `data`.
        pub const fn data_ref_mut(&mut self,) -> ::vitrina::Presence< &mut ::packvec::Bytes> {
            ::vitrina::Presence::as_mut(&mut self.data)
        }
        /// Returns `data` by value, consuming `self`.
        pub fn into_data(self,) -> ::vitrina::Presence< ::packvec::Bytes> {
            self.data
        }
        /// Sets `data`.
        pub fn set_data(&mut self, __vitrina_value: ::packvec::Bytes) -> &mut Self {
            self.data = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `data` to `value`: absent, null or a value.
        pub fn maybe_set_data(
            &mut self,
            __vitrina_value: ::vitrina::Presence< ::packvec::Bytes>
        ) -> &mut Self {
            self.data = __vitrina_value;
            self
        }
        /// Sets `data` and returns `self`.
        #[must_use]
        pub fn with_data(mut self, __vitrina_value: ::packvec::Bytes) -> Self {
            self.data = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `data` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub fn maybe_with_data(
            mut self,
            __vitrina_value: ::vitrina::Presence< ::packvec::Bytes>
        ) -> Self {
            self.data = __vitrina_value;
            self
        }
        /// Leaves `data` out: absent, not null.
        pub fn clear_data(&mut self,) -> &mut Self {
            self.data = ::core::default::Default::default();
            self
        }
        /// Updates `data` in place with `f`.
        pub fn update_data(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::vitrina::Presence< ::packvec::Bytes>)
        ) -> &mut Self {
            __vitrina_f(&mut self.data);
            self
        }
        /// Leaves `data` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_data(mut self,) -> Self {
            self.data = ::core::default::Default::default();
            self
        }
        /// Takes `data` out and leaves it absent.
        pub fn take_data(&mut self,) -> ::vitrina::Presence< ::packvec::Bytes> {
            ::core::mem::take(&mut self.data)
        }
        /// Returns the pinned view of `tags`.
        pub fn tags(&self,) -> ::vitrina::Presence< &[::packvec::Utf8Bytes]> {
            ::vitrina::Presence::as_deref(&self.tags)
        }
        /// Returns the pinned mutable view of `tags`.
        pub const fn tags_mut(
            &mut self,
        ) -> ::vitrina::Presence< &mut ::std::vec::Vec< ::packvec::Utf8Bytes> > {
            ::vitrina::Presence::as_mut(&mut self.tags)
        }
        /// Returns the pinned view of `tags`.
        pub const fn tags_ref(
            &self,
        ) -> ::vitrina::Presence< & ::std::vec::Vec< ::packvec::Utf8Bytes> > {
            ::vitrina::Presence::as_ref(&self.tags)
        }
        /// Returns the pinned mutable view of `tags`.
        pub const fn tags_ref_mut(
            &mut self,
        ) -> ::vitrina::Presence< &mut ::std::vec::Vec< ::packvec::Utf8Bytes> > {
            ::vitrina::Presence::as_mut(&mut self.tags)
        }
        /// Returns `tags` by value, consuming `self`.
        pub fn into_tags(self,) -> ::vitrina::Presence< ::std::vec::Vec< ::packvec::Utf8Bytes> > {
            self.tags
        }
        /// Sets `tags`.
        pub fn set_tags(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.tags = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `tags` to `value`: absent, null or a value.
        pub fn maybe_set_tags(
            &mut self,
            __vitrina_value: ::vitrina::Presence< ::std::vec::Vec< ::packvec::Utf8Bytes> >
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
            self.tags = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `tags` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub fn maybe_with_tags(
            mut self,
            __vitrina_value: ::vitrina::Presence< ::std::vec::Vec< ::packvec::Utf8Bytes> >
        ) -> Self {
            self.tags = __vitrina_value;
            self
        }
        /// Leaves `tags` out: absent, not null.
        pub fn clear_tags(&mut self,) -> &mut Self {
            self.tags = ::core::default::Default::default();
            self
        }
        /// Updates `tags` in place with `f`.
        pub fn update_tags(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::vitrina::Presence< ::std::vec::Vec< ::packvec::Utf8Bytes> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.tags);
            self
        }
        /// Leaves `tags` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_tags(mut self,) -> Self {
            self.tags = ::core::default::Default::default();
            self
        }
        /// Takes `tags` out and leaves it absent.
        pub fn take_tags(
            &mut self,
        ) -> ::vitrina::Presence< ::std::vec::Vec< ::packvec::Utf8Bytes> > {
            ::core::mem::take(&mut self.tags)
        }
        /// Returns a copy of `color`.
        pub const fn color(&self,) -> ::vitrina::Presence<super::app::Color> {
            self.color
        }
        /// Returns the pinned mutable view of `color`.
        pub const fn color_mut(&mut self,) -> ::vitrina::Presence< &mut super::app::Color> {
            ::vitrina::Presence::as_mut(&mut self.color)
        }
        /// Returns the pinned view of `color`.
        pub const fn color_ref(&self,) -> ::vitrina::Presence< &super::app::Color> {
            ::vitrina::Presence::as_ref(&self.color)
        }
        /// Returns the pinned mutable view of `color`.
        pub const fn color_ref_mut(&mut self,) -> ::vitrina::Presence< &mut super::app::Color> {
            ::vitrina::Presence::as_mut(&mut self.color)
        }
        /// Returns `color` by value, consuming `self`.
        pub fn into_color(self,) -> ::vitrina::Presence<super::app::Color> {
            self.color
        }
        /// Sets `color`.
        pub const fn set_color(&mut self, __vitrina_value: super::app::Color) -> &mut Self {
            self.color = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `color` to `value`: absent, null or a value.
        pub const fn maybe_set_color(
            &mut self,
            __vitrina_value: ::vitrina::Presence<super::app::Color>
        ) -> &mut Self {
            self.color = __vitrina_value;
            self
        }
        /// Sets `color` and returns `self`.
        #[must_use]
        pub const fn with_color(mut self, __vitrina_value: super::app::Color) -> Self {
            self.color = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `color` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub const fn maybe_with_color(
            mut self,
            __vitrina_value: ::vitrina::Presence<super::app::Color>
        ) -> Self {
            self.color = __vitrina_value;
            self
        }
        /// Leaves `color` out: absent, not null.
        pub fn clear_color(&mut self,) -> &mut Self {
            self.color = ::core::default::Default::default();
            self
        }
        /// Updates `color` in place with `f`.
        pub fn update_color(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::vitrina::Presence<super::app::Color>)
        ) -> &mut Self {
            __vitrina_f(&mut self.color);
            self
        }
        /// Leaves `color` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_color(mut self,) -> Self {
            self.color = ::core::default::Default::default();
            self
        }
        /// Takes `color` out and leaves it absent.
        pub fn take_color(&mut self,) -> ::vitrina::Presence<super::app::Color> {
            ::core::mem::take(&mut self.color)
        }
        /// Returns the pinned view of `parent`.
        pub fn parent(&self,) -> ::vitrina::Presence< &super::app::Patch> {
            ::vitrina::Presence::as_deref(&self.parent)
        }
        /// Returns the pinned mutable view of `parent`.
        pub const fn parent_mut(
            &mut self,
        ) -> ::vitrina::Presence< &mut ::std::boxed::Box<super::app::Patch> > {
            ::vitrina::Presence::as_mut(&mut self.parent)
        }
        /// Returns the pinned view of `parent`.
        pub const fn parent_ref(
            &self,
        ) -> ::vitrina::Presence< & ::std::boxed::Box<super::app::Patch> > {
            ::vitrina::Presence::as_ref(&self.parent)
        }
        /// Returns the pinned mutable view of `parent`.
        pub const fn parent_ref_mut(
            &mut self,
        ) -> ::vitrina::Presence< &mut ::std::boxed::Box<super::app::Patch> > {
            ::vitrina::Presence::as_mut(&mut self.parent)
        }
        /// Returns `parent` by value, consuming `self`.
        pub fn into_parent(self,) -> ::vitrina::Presence< ::std::boxed::Box<super::app::Patch> > {
            self.parent
        }
        /// Sets `parent`.
        pub fn set_parent(
            &mut self,
            __vitrina_value: ::std::boxed::Box<super::app::Patch>
        ) -> &mut Self {
            self.parent = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `parent` to `value`: absent, null or a value.
        pub fn maybe_set_parent(
            &mut self,
            __vitrina_value: ::vitrina::Presence< ::std::boxed::Box<super::app::Patch> >
        ) -> &mut Self {
            self.parent = __vitrina_value;
            self
        }
        /// Sets `parent` and returns `self`.
        #[must_use]
        pub fn with_parent(
            mut self,
            __vitrina_value: ::std::boxed::Box<super::app::Patch>
        ) -> Self {
            self.parent = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `parent` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub fn maybe_with_parent(
            mut self,
            __vitrina_value: ::vitrina::Presence< ::std::boxed::Box<super::app::Patch> >
        ) -> Self {
            self.parent = __vitrina_value;
            self
        }
        /// Leaves `parent` out: absent, not null.
        pub fn clear_parent(&mut self,) -> &mut Self {
            self.parent = ::core::default::Default::default();
            self
        }
        /// Updates `parent` in place with `f`.
        pub fn update_parent(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::vitrina::Presence< ::std::boxed::Box<super::app::Patch> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.parent);
            self
        }
        /// Leaves `parent` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_parent(mut self,) -> Self {
            self.parent = ::core::default::Default::default();
            self
        }
        /// Takes `parent` out and leaves it absent.
        pub fn take_parent(
            &mut self,
        ) -> ::vitrina::Presence< ::std::boxed::Box<super::app::Patch> > {
            ::core::mem::take(&mut self.parent)
        }
        /// Returns the pinned view of `boxed`.
        pub fn boxed(&self,) -> ::vitrina::Presence< &super::app::Color> {
            ::vitrina::Presence::as_deref(&self.boxed)
        }
        /// Returns the pinned mutable view of `boxed`.
        pub const fn boxed_mut(
            &mut self,
        ) -> ::vitrina::Presence< &mut ::std::boxed::Box<super::app::Color> > {
            ::vitrina::Presence::as_mut(&mut self.boxed)
        }
        /// Returns the pinned view of `boxed`.
        pub const fn boxed_ref(
            &self,
        ) -> ::vitrina::Presence< & ::std::boxed::Box<super::app::Color> > {
            ::vitrina::Presence::as_ref(&self.boxed)
        }
        /// Returns the pinned mutable view of `boxed`.
        pub const fn boxed_ref_mut(
            &mut self,
        ) -> ::vitrina::Presence< &mut ::std::boxed::Box<super::app::Color> > {
            ::vitrina::Presence::as_mut(&mut self.boxed)
        }
        /// Returns `boxed` by value, consuming `self`.
        pub fn into_boxed(self,) -> ::vitrina::Presence< ::std::boxed::Box<super::app::Color> > {
            self.boxed
        }
        /// Sets `boxed`.
        pub fn set_boxed(
            &mut self,
            __vitrina_value: ::std::boxed::Box<super::app::Color>
        ) -> &mut Self {
            self.boxed = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `boxed` to `value`: absent, null or a value.
        pub fn maybe_set_boxed(
            &mut self,
            __vitrina_value: ::vitrina::Presence< ::std::boxed::Box<super::app::Color> >
        ) -> &mut Self {
            self.boxed = __vitrina_value;
            self
        }
        /// Sets `boxed` and returns `self`.
        #[must_use]
        pub fn with_boxed(mut self, __vitrina_value: ::std::boxed::Box<super::app::Color>) -> Self {
            self.boxed = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `boxed` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub fn maybe_with_boxed(
            mut self,
            __vitrina_value: ::vitrina::Presence< ::std::boxed::Box<super::app::Color> >
        ) -> Self {
            self.boxed = __vitrina_value;
            self
        }
        /// Leaves `boxed` out: absent, not null.
        pub fn clear_boxed(&mut self,) -> &mut Self {
            self.boxed = ::core::default::Default::default();
            self
        }
        /// Updates `boxed` in place with `f`.
        pub fn update_boxed(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::vitrina::Presence< ::std::boxed::Box<super::app::Color> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.boxed);
            self
        }
        /// Leaves `boxed` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_boxed(mut self,) -> Self {
            self.boxed = ::core::default::Default::default();
            self
        }
        /// Takes `boxed` out and leaves it absent.
        pub fn take_boxed(
            &mut self,
        ) -> ::vitrina::Presence< ::std::boxed::Box<super::app::Color> > {
            ::core::mem::take(&mut self.boxed)
        }
        /// Returns the pinned view of `text`.
        pub fn text(&self,) -> ::vitrina::Presence< & ::core::primitive::str> {
            ::vitrina::Presence::as_deref(&self.text)
        }
        /// Returns the pinned mutable view of `text`.
        pub const fn text_mut(&mut self,) -> ::vitrina::Presence< &mut ::std::string::String> {
            ::vitrina::Presence::as_mut(&mut self.text)
        }
        /// Returns the pinned view of `text`.
        pub const fn text_ref(&self,) -> ::vitrina::Presence< & ::std::string::String> {
            ::vitrina::Presence::as_ref(&self.text)
        }
        /// Returns the pinned mutable view of `text`.
        pub const fn text_ref_mut(&mut self,) -> ::vitrina::Presence< &mut ::std::string::String> {
            ::vitrina::Presence::as_mut(&mut self.text)
        }
        /// Returns `text` by value, consuming `self`.
        pub fn into_text(self,) -> ::vitrina::Presence< ::std::string::String> {
            self.text
        }
        /// Sets `text`.
        pub fn set_text(&mut self, __vitrina_value: ::std::string::String) -> &mut Self {
            self.text = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `text` to `value`: absent, null or a value.
        pub fn maybe_set_text(
            &mut self,
            __vitrina_value: ::vitrina::Presence< ::std::string::String>
        ) -> &mut Self {
            self.text = __vitrina_value;
            self
        }
        /// Sets `text` and returns `self`.
        #[must_use]
        pub fn with_text(mut self, __vitrina_value: ::std::string::String) -> Self {
            self.text = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `text` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub fn maybe_with_text(
            mut self,
            __vitrina_value: ::vitrina::Presence< ::std::string::String>
        ) -> Self {
            self.text = __vitrina_value;
            self
        }
        /// Leaves `text` out: absent, not null.
        pub fn clear_text(&mut self,) -> &mut Self {
            self.text = ::core::default::Default::default();
            self
        }
        /// Updates `text` in place with `f`.
        pub fn update_text(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::vitrina::Presence< ::std::string::String>)
        ) -> &mut Self {
            __vitrina_f(&mut self.text);
            self
        }
        /// Leaves `text` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_text(mut self,) -> Self {
            self.text = ::core::default::Default::default();
            self
        }
        /// Takes `text` out and leaves it absent.
        pub fn take_text(&mut self,) -> ::vitrina::Presence< ::std::string::String> {
            ::core::mem::take(&mut self.text)
        }
        /// Returns a copy of `limit`.
        pub const fn limit(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.limit
        }
        /// Returns `limit` as an `Option` of a mutable reference.
        pub const fn limit_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.limit)
        }
        /// Returns `limit` as an `Option` of a reference.
        pub const fn limit_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.limit)
        }
        /// Returns `limit` as an `Option` of a mutable reference.
        pub const fn limit_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.limit)
        }
        /// Returns `limit` by value, consuming `self`.
        pub fn into_limit(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.limit
        }
        /// Sets `limit`.
        pub const fn set_limit(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `limit` and returns `self`.
        #[must_use]
        pub const fn with_limit(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `limit`.
        pub const fn clear_limit(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = ::core::option::Option::None;
            self
        }
        /// Updates `limit` in place with `f`.
        pub fn update_limit(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.limit);
            self
        }
        /// Sets `limit` to `value` (or `None` to clear it).
        pub const fn maybe_set_limit(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = __vitrina_value;
            self
        }
        /// Sets `limit` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_limit(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = __vitrina_value;
            self
        }
        /// Clears `limit` and returns `self`.
        #[must_use]
        pub const fn without_limit(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = ::core::option::Option::None;
            self
        }
        /// Takes `limit` out, leaving its default value.
        pub fn take_limit(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.limit)
        }
        /// Returns the pinned view of `note`.
        #[allow(clippy::unnecessary_unwrap)]
        pub fn note(&self,) -> ::core::option::Option< & ::core::primitive::str> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            if ::core::option::Option::is_some(&self.note) {
                ::core::option::Option::Some(
                    < ::packvec::Utf8Bytes> ::as_str(
                        ::core::option::Option::unwrap(::core::option::Option::as_ref(&self.note))
                    )
                )
            } else { ::core::option::Option::None }
        }
        /// Returns `note` as an `Option` of a mutable reference.
        pub const fn note_mut(&mut self,) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.note)
        }
        /// Returns `note` as an `Option` of a reference.
        pub const fn note_ref(&self,) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_ref(&self.note)
        }
        /// Returns `note` as an `Option` of a mutable reference.
        pub const fn note_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.note)
        }
        /// Returns `note` by value, consuming `self`.
        pub fn into_note(self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            self.note
        }
        /// Sets `note`.
        pub fn set_note(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.note = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `note` and returns `self`.
        #[must_use]
        pub fn with_note(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.note = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `note`.
        pub fn clear_note(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.note = ::core::option::Option::None;
            self
        }
        /// Updates `note` in place with `f`.
        pub fn update_note(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.note);
            self
        }
        /// Sets `note` to `value` (or `None` to clear it).
        pub fn maybe_set_note(
            &mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.note = __vitrina_value;
            self
        }
        /// Sets `note` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_note(
            mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.note = __vitrina_value;
            self
        }
        /// Clears `note` and returns `self`.
        #[must_use]
        pub fn without_note(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.note = ::core::option::Option::None;
            self
        }
        /// Takes `note` out, leaving its default value.
        pub fn take_note(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.note)
        }
    }
    impl ::vitrina::Viewable for Patch {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Patch {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Patch {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Patch {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Patch {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Patch {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Comparison<T: ::vitrina::Nullness<super::Scope> > {
        eq: ::vitrina::Presence<T::NonNull> ,
        any: ::vitrina::Presence< ::std::vec::Vec<T::NonNull> > ,
        __phantom: ::core::marker::PhantomData<fn() -> (T, T::NonNull)> ,
    }
    impl<T: ::vitrina::Nullness<super::Scope> > Comparison<T> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self {
                eq: ::vitrina::Presence::Absent,
                any: ::vitrina::Presence::Absent,
                __phantom: ::core::marker::PhantomData,
            }
        }
        /// Creates a new `Comparison`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns the pinned view of `eq`.
        pub const fn eq(&self,) -> ::vitrina::Presence< &T::NonNull> {
            ::vitrina::Presence::as_ref(&self.eq)
        }
        /// Returns the pinned mutable view of `eq`.
        pub const fn eq_mut(&mut self,) -> ::vitrina::Presence< &mut T::NonNull> {
            ::vitrina::Presence::as_mut(&mut self.eq)
        }
        /// Returns the pinned view of `eq`.
        pub const fn eq_ref(&self,) -> ::vitrina::Presence< &T::NonNull> {
            ::vitrina::Presence::as_ref(&self.eq)
        }
        /// Returns the pinned mutable view of `eq`.
        pub const fn eq_ref_mut(&mut self,) -> ::vitrina::Presence< &mut T::NonNull> {
            ::vitrina::Presence::as_mut(&mut self.eq)
        }
        /// Returns `eq` by value, consuming `self`.
        pub fn into_eq(self,) -> ::vitrina::Presence<T::NonNull> where Self: ::core::marker::Sized {
            self.eq
        }
        /// Sets `eq`.
        pub fn set_eq(
            &mut self,
            __vitrina_value: T::NonNull
        ) -> &mut Self where T::NonNull: ::core::marker::Sized {
            self.eq = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `eq` to `value`: absent, null or a value.
        pub fn maybe_set_eq(
            &mut self,
            __vitrina_value: ::vitrina::Presence<T::NonNull>
        ) -> &mut Self {
            self.eq = __vitrina_value;
            self
        }
        /// Sets `eq` and returns `self`.
        #[must_use]
        pub fn with_eq(
            mut self,
            __vitrina_value: T::NonNull
        ) -> Self where T::NonNull: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.eq = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `eq` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub fn maybe_with_eq(
            mut self,
            __vitrina_value: ::vitrina::Presence<T::NonNull>
        ) -> Self where Self: ::core::marker::Sized {
            self.eq = __vitrina_value;
            self
        }
        /// Leaves `eq` out: absent, not null.
        pub fn clear_eq(
            &mut self,
        ) -> &mut Self where ::vitrina::Presence<T::NonNull> : ::core::default::Default {
            self.eq = ::core::default::Default::default();
            self
        }
        /// Updates `eq` in place with `f`.
        pub fn update_eq(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::vitrina::Presence<T::NonNull>)
        ) -> &mut Self {
            __vitrina_f(&mut self.eq);
            self
        }
        /// Leaves `eq` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_eq(
            mut self,
        ) -> Self
        where
            ::vitrina::Presence<T::NonNull> : ::core::default::Default,
            Self: ::core::marker::Sized {
            self.eq = ::core::default::Default::default();
            self
        }
        /// Takes `eq` out and leaves it absent.
        pub fn take_eq(
            &mut self,
        ) -> ::vitrina::Presence<T::NonNull>
        where
            ::vitrina::Presence<T::NonNull> : ::core::default::Default {
            ::core::mem::take(&mut self.eq)
        }
        /// Returns the pinned view of `any`.
        pub fn any(&self,) -> ::vitrina::Presence< &[T::NonNull]> {
            ::vitrina::Presence::as_deref(&self.any)
        }
        /// Returns the pinned mutable view of `any`.
        pub const fn any_mut(
            &mut self,
        ) -> ::vitrina::Presence< &mut ::std::vec::Vec<T::NonNull> > {
            ::vitrina::Presence::as_mut(&mut self.any)
        }
        /// Returns the pinned view of `any`.
        pub const fn any_ref(&self,) -> ::vitrina::Presence< & ::std::vec::Vec<T::NonNull> > {
            ::vitrina::Presence::as_ref(&self.any)
        }
        /// Returns the pinned mutable view of `any`.
        pub const fn any_ref_mut(
            &mut self,
        ) -> ::vitrina::Presence< &mut ::std::vec::Vec<T::NonNull> > {
            ::vitrina::Presence::as_mut(&mut self.any)
        }
        /// Returns `any` by value, consuming `self`.
        pub fn into_any(
            self,
        ) -> ::vitrina::Presence< ::std::vec::Vec<T::NonNull> > where Self: ::core::marker::Sized {
            self.any
        }
        /// Sets `any`.
        pub fn set_any(&mut self, __vitrina_value: ::std::vec::Vec<T::NonNull>) -> &mut Self {
            self.any = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `any` to `value`: absent, null or a value.
        pub fn maybe_set_any(
            &mut self,
            __vitrina_value: ::vitrina::Presence< ::std::vec::Vec<T::NonNull> >
        ) -> &mut Self {
            self.any = __vitrina_value;
            self
        }
        /// Sets `any` and returns `self`.
        #[must_use]
        pub fn with_any(
            mut self,
            __vitrina_value: ::std::vec::Vec<T::NonNull>
        ) -> Self where Self: ::core::marker::Sized {
            self.any = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `any` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub fn maybe_with_any(
            mut self,
            __vitrina_value: ::vitrina::Presence< ::std::vec::Vec<T::NonNull> >
        ) -> Self where Self: ::core::marker::Sized {
            self.any = __vitrina_value;
            self
        }
        /// Leaves `any` out: absent, not null.
        pub fn clear_any(
            &mut self,
        ) -> &mut Self
        where
            ::vitrina::Presence< ::std::vec::Vec<T::NonNull> > : ::core::default::Default {
            self.any = ::core::default::Default::default();
            self
        }
        /// Updates `any` in place with `f`.
        pub fn update_any(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::vitrina::Presence< ::std::vec::Vec<T::NonNull> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.any);
            self
        }
        /// Leaves `any` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_any(
            mut self,
        ) -> Self
        where
            ::vitrina::Presence< ::std::vec::Vec<T::NonNull> > : ::core::default::Default,
            Self: ::core::marker::Sized {
            self.any = ::core::default::Default::default();
            self
        }
        /// Takes `any` out and leaves it absent.
        pub fn take_any(
            &mut self,
        ) -> ::vitrina::Presence< ::std::vec::Vec<T::NonNull> >
        where
            ::vitrina::Presence< ::std::vec::Vec<T::NonNull> > : ::core::default::Default {
            ::core::mem::take(&mut self.any)
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Comparison<T> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Comparison<T> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable
    for Comparison<T> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut
    for Comparison<T> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable
    for Comparison<T> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut
    for Comparison<T> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Filter {
        count: ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > ,
        patch: super::app::Patch,
    }
    impl Filter {
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        fn __vitrina_ctor_0_1() -> super::app::Patch {
            super::app::Patch::new(
                < ::packvec::Utf8Bytes> ::from_static("1")
            ).maybe_with_bio(::vitrina::Presence::Null).with_count(3i32)
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        fn __vitrina_ctor_0() -> Self {
            Self { count: ::core::option::Option::None, patch: Self::__vitrina_ctor_0_1(), }
        }
        /// Creates a new `Filter`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `patch` is not `const`.
        #[allow(clippy::new_without_default)]
        pub fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns `count` as an `Option` of a reference.
        pub const fn count(
            &self,
        ) -> ::core::option::Option< &super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_ref(&self.count)
        }
        /// Returns `count` as an `Option` of a mutable reference.
        pub const fn count_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_mut(&mut self.count)
        }
        /// Returns `count` as an `Option` of a reference.
        pub const fn count_ref(
            &self,
        ) -> ::core::option::Option< &super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_ref(&self.count)
        }
        /// Returns `count` as an `Option` of a mutable reference.
        pub const fn count_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_mut(&mut self.count)
        }
        /// Returns `count` by value, consuming `self`.
        pub fn into_count(
            self,
        ) -> ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > {
            self.count
        }
        /// Sets `count`.
        pub fn set_count(
            &mut self,
            __vitrina_value: super::app::Comparison< ::core::option::Option< ::core::primitive::i32> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > >();
            self.count = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `count` and returns `self`.
        #[must_use]
        pub fn with_count(
            mut self,
            __vitrina_value: super::app::Comparison< ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > >();
            self.count = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `count`.
        pub fn clear_count(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > >();
            self.count = ::core::option::Option::None;
            self
        }
        /// Updates `count` in place with `f`.
        pub fn update_count(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.count);
            self
        }
        /// Sets `count` to `value` (or `None` to clear it).
        pub fn maybe_set_count(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > >();
            self.count = __vitrina_value;
            self
        }
        /// Sets `count` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_count(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > >();
            self.count = __vitrina_value;
            self
        }
        /// Clears `count` and returns `self`.
        #[must_use]
        pub fn without_count(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > >();
            self.count = ::core::option::Option::None;
            self
        }
        /// Takes `count` out, leaving its default value.
        pub fn take_count(
            &mut self,
        ) -> ::core::option::Option<super::app::Comparison< ::core::option::Option< ::core::primitive::i32> > > {
            ::core::mem::take(&mut self.count)
        }
        /// Returns a reference to `patch`.
        pub const fn patch(&self,) -> &super::app::Patch {
            &self.patch
        }
        /// Returns a mutable reference to `patch`.
        pub const fn patch_mut(&mut self,) -> &mut super::app::Patch {
            &mut self.patch
        }
        /// Returns a reference to `patch`.
        pub const fn patch_ref(&self,) -> &super::app::Patch {
            &self.patch
        }
        /// Returns a mutable reference to `patch`.
        pub const fn patch_ref_mut(&mut self,) -> &mut super::app::Patch {
            &mut self.patch
        }
        /// Returns `patch` by value, consuming `self`.
        pub fn into_patch(self,) -> super::app::Patch {
            self.patch
        }
        /// Sets `patch`.
        pub fn set_patch(&mut self, __vitrina_value: super::app::Patch) -> &mut Self {
            self.patch = __vitrina_value;
            self
        }
        /// Sets `patch` and returns `self`.
        #[must_use]
        pub fn with_patch(mut self, __vitrina_value: super::app::Patch) -> Self {
            self.patch = __vitrina_value;
            self
        }
        /// Updates `patch` in place with `f`.
        pub fn update_patch(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Patch)
        ) -> &mut Self {
            __vitrina_f(&mut self.patch);
            self
        }
    }
    impl ::vitrina::Viewable for Filter {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Filter {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Filter {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Filter {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Filter {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Filter {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
