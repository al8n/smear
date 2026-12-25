/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
pub mod app {
    /// The most rows of a page.
    pub const LIMIT: ::core::primitive::i32 = 10i32;
    /// The most rows of a page.
    ///
    /// The value of `LIMIT`, as a function, which stays when the value stops being `const`.
    pub const fn limit() -> ::core::primitive::i32 {
        super::app::LIMIT
    }
    #[allow(clippy::declare_interior_mutable_const)]
    pub const REGION: ::packvec::Utf8Bytes = < ::packvec::Utf8Bytes> ::from_static("us-east-1");
    /// The value of `REGION`, as a function, which stays when the value stops being `const`.
    pub const fn region() -> ::packvec::Utf8Bytes {
        super::app::REGION
    }
    pub const NONE: ::core::option::Option< ::core::primitive::i32> = ::core::option::Option::None;
    /// The value of `NONE`, as a function, which stays when the value stops being `const`.
    pub const fn none() -> ::core::option::Option< ::core::primitive::i32> {
        super::app::NONE
    }
    pub const EMPTY: ::std::vec::Vec< ::core::primitive::i32> = ::std::vec::Vec::new();
    /// The value of `EMPTY`, as a function, which stays when the value stops being `const`.
    pub const fn empty() -> ::std::vec::Vec< ::core::primitive::i32> {
        super::app::EMPTY
    }
    /// The value of `SIZES`, as a function, which stays when the value stops being `const`.
    pub fn sizes() -> ::std::vec::Vec< ::core::primitive::i32> { ::std::vec![1i32, 10i32] }
    pub const RATE: ::core::primitive::f64 = 3.0f64;
    /// The value of `RATE`, as a function, which stays when the value stops being `const`.
    pub const fn rate() -> ::core::primitive::f64 {
        super::app::RATE
    }
    pub const TYPE: ::core::primitive::i32 = 1i32;
    /// The value of `type`, as a function, which stays when the value stops being `const`.
    pub const fn r#type() -> ::core::primitive::i32 {
        super::app::TYPE
    }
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
    pub const FAVOURITE: super::app::Color = super::app::Color::Green;
    /// The value of `favourite`, as a function, which stays when the value stops being `const`.
    pub const fn favourite() -> super::app::Color {
        super::app::FAVOURITE
    }
    #[derive(Debug, Clone)]
    pub struct Page {
        limit: ::core::primitive::i32,
        color: ::core::option::Option<super::app::Color> ,
    }
    impl Page {
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_0() -> ::core::primitive::i32 {
            10i32
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_1() -> ::core::option::Option<super::app::Color> {
            ::core::option::Option::Some(super::app::Color::Green)
        }
        /// Creates a new `Page`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self { limit: Self::__vitrina_ctor_0_0(), color: Self::__vitrina_ctor_0_1(), }
        }
        /// Returns a copy of `limit`.
        pub const fn limit(&self,) -> ::core::primitive::i32 {
            self.limit
        }
        /// Returns a mutable reference to `limit`.
        pub const fn limit_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.limit
        }
        /// Returns a reference to `limit`.
        pub const fn limit_ref(&self,) -> & ::core::primitive::i32 {
            &self.limit
        }
        /// Returns a mutable reference to `limit`.
        pub const fn limit_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.limit
        }
        /// Returns `limit` by value, consuming `self`.
        pub fn into_limit(self,) -> ::core::primitive::i32 {
            self.limit
        }
        /// Sets `limit`.
        pub const fn set_limit(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.limit = __vitrina_value;
            self
        }
        /// Sets `limit` and returns `self`.
        #[must_use]
        pub const fn with_limit(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.limit = __vitrina_value;
            self
        }
        /// Clears `limit`.
        pub fn clear_limit(&mut self,) -> &mut Self {
            self.limit = ::core::default::Default::default();
            self
        }
        /// Updates `limit` in place with `f`.
        pub fn update_limit(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.limit);
            self
        }
        /// Clears `limit` and returns `self`.
        #[must_use]
        pub fn without_limit(mut self,) -> Self {
            self.limit = ::core::default::Default::default();
            self
        }
        /// Takes `limit` out, leaving its default value.
        pub fn take_limit(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.limit)
        }
        /// Returns a copy of `color`.
        pub const fn color(&self,) -> ::core::option::Option<super::app::Color> {
            self.color
        }
        /// Returns `color` as an `Option` of a mutable reference.
        pub const fn color_mut(&mut self,) -> ::core::option::Option< &mut super::app::Color> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Color> >();
            ::core::option::Option::as_mut(&mut self.color)
        }
        /// Returns `color` as an `Option` of a reference.
        pub const fn color_ref(&self,) -> ::core::option::Option< &super::app::Color> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Color> >();
            ::core::option::Option::as_ref(&self.color)
        }
        /// Returns `color` as an `Option` of a mutable reference.
        pub const fn color_ref_mut(&mut self,) -> ::core::option::Option< &mut super::app::Color> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Color> >();
            ::core::option::Option::as_mut(&mut self.color)
        }
        /// Returns `color` by value, consuming `self`.
        pub fn into_color(self,) -> ::core::option::Option<super::app::Color> {
            self.color
        }
        /// Sets `color`.
        pub const fn set_color(&mut self, __vitrina_value: super::app::Color) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Color> >();
            self.color = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `color` and returns `self`.
        #[must_use]
        pub const fn with_color(mut self, __vitrina_value: super::app::Color) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Color> >();
            self.color = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `color`.
        pub const fn clear_color(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Color> >();
            self.color = ::core::option::Option::None;
            self
        }
        /// Updates `color` in place with `f`.
        pub fn update_color(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::option::Option<super::app::Color>)
        ) -> &mut Self {
            __vitrina_f(&mut self.color);
            self
        }
        /// Sets `color` to `value` (or `None` to clear it).
        pub const fn maybe_set_color(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::Color>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Color> >();
            self.color = __vitrina_value;
            self
        }
        /// Sets `color` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_color(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::Color>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Color> >();
            self.color = __vitrina_value;
            self
        }
        /// Clears `color` and returns `self`.
        #[must_use]
        pub const fn without_color(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Color> >();
            self.color = ::core::option::Option::None;
            self
        }
        /// Takes `color` out, leaving its default value.
        pub fn take_color(&mut self,) -> ::core::option::Option<super::app::Color> {
            ::core::mem::take(&mut self.color)
        }
    }
    impl ::vitrina::Viewable for Page {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Page {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Page {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Page {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Page {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Page {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    pub const FIRST: super::app::Page = super::app::Page::new().with_limit(1i32);
    /// The value of `FIRST`, as a function, which stays when the value stops being `const`.
    pub const fn first() -> super::app::Page {
        super::app::FIRST
    }
}
