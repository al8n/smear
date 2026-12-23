/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
/// The name of an object type, asked of a value of it or of any trait object.
pub trait Typename {
    /// The name of this value's object type in the schema.
    fn typename(&self) -> &'static ::core::primitive::str;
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
    impl ::core::default::Default for super::app::Color {
        fn default() -> Self {
            super::app::Color::Green
        }
    }
    pub trait Shape: super::Typename {
        fn name(&self) -> & ::core::primitive::str;
    }
    /// What every object that implements `Shape` has and no trait object can carry.
    pub trait ShapeExt: super::app::Shape {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
        /// The enum that holds any object that implements the interface.
        type Value;
        /// This object, as a value of that enum.
        fn into_value(self) -> Self::Value
        where
            Self: ::core::marker::Sized;
    }
    /// A value of any object type that implements `Shape`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum ShapeValue {
        Circle(super::app::Circle),
    }
    #[allow(clippy::large_enum_variant)]
    impl ShapeValue {
        /// Returns whether `self` is `Circle`.
        pub const fn is_circle(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `Circle`, panicking on any other variant.
        pub fn unwrap_circle(self,) -> super::app::Circle {
            match self {
                Self::Circle(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `Circle`, panicking on any other variant.
        pub const fn unwrap_circle_ref(&self,) -> &super::app::Circle {
            match *self {
                Self::Circle(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `Circle`, panicking on any other variant.
        pub const fn unwrap_circle_mut(&mut self,) -> &mut super::app::Circle {
            match *self {
                Self::Circle(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `Circle`, or `Err(self)` on any other variant.
        pub fn try_unwrap_circle(self,) -> ::core::result::Result<super::app::Circle, Self> {
            match self {
                Self::Circle(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `Circle`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_circle_ref(&self,) -> ::core::result::Result< &super::app::Circle, &Self> {
            match *self {
                Self::Circle(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `Circle`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_circle_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Circle, &mut Self> {
            match *self {
                Self::Circle(
                    ref mut __vitrina_value
                ) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for ShapeValue {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ViewableMut for ShapeValue {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewable for ShapeValue {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for ShapeValue {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for ShapeValue {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for ShapeValue {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::ShapeValue {
        fn typename(&self) -> &'static ::core::primitive::str {
            match self {
                super::app::ShapeValue::Circle(__value) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Shape for super::app::ShapeValue {
        fn name(&self) -> & ::core::primitive::str {
            match self {
                super::app::ShapeValue::Circle(__value) => super::app::Shape::name(__value),
            }
        }
    }
    impl ::core::default::Default for super::app::ShapeValue {
        fn default() -> Self {
            super::app::ShapeValue::Circle(
                <super::app::Circle as ::core::default::Default> ::default()
            )
        }
    }
    pub trait Named: super::Typename {
        fn name(&self) -> & ::core::primitive::str;
    }
    /// What every object that implements `Named` has and no trait object can carry.
    pub trait NamedExt: super::app::Named {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
        /// The enum that holds any object that implements the interface.
        type Value;
        /// This object, as a value of that enum.
        fn into_value(self) -> Self::Value
        where
            Self: ::core::marker::Sized;
    }
    /// A value of any object type that implements `Named`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum NamedValue {
        Circle(super::app::Circle),
    }
    #[allow(clippy::large_enum_variant)]
    impl NamedValue {
        /// Returns whether `self` is `Circle`.
        pub const fn is_circle(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `Circle`, panicking on any other variant.
        pub fn unwrap_circle(self,) -> super::app::Circle {
            match self {
                Self::Circle(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `Circle`, panicking on any other variant.
        pub const fn unwrap_circle_ref(&self,) -> &super::app::Circle {
            match *self {
                Self::Circle(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `Circle`, panicking on any other variant.
        pub const fn unwrap_circle_mut(&mut self,) -> &mut super::app::Circle {
            match *self {
                Self::Circle(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `Circle`, or `Err(self)` on any other variant.
        pub fn try_unwrap_circle(self,) -> ::core::result::Result<super::app::Circle, Self> {
            match self {
                Self::Circle(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `Circle`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_circle_ref(&self,) -> ::core::result::Result< &super::app::Circle, &Self> {
            match *self {
                Self::Circle(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `Circle`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_circle_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Circle, &mut Self> {
            match *self {
                Self::Circle(
                    ref mut __vitrina_value
                ) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for NamedValue {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ViewableMut for NamedValue {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewable for NamedValue {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for NamedValue {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for NamedValue {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for NamedValue {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::NamedValue {
        fn typename(&self) -> &'static ::core::primitive::str {
            match self {
                super::app::NamedValue::Circle(__value) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Named for super::app::NamedValue {
        fn name(&self) -> & ::core::primitive::str {
            match self {
                super::app::NamedValue::Circle(__value) => super::app::Named::name(__value),
            }
        }
    }
    impl ::core::default::Default for super::app::NamedValue {
        fn default() -> Self {
            super::app::NamedValue::Circle(
                super::app::Circle::new(
                    < ::packvec::Utf8Bytes> ::from_static("named"),
                    super::app::Color::Green
                )
            )
        }
    }
    #[derive(Debug, Clone)]
    pub struct Circle {
        name: ::packvec::Utf8Bytes,
        radius: ::core::primitive::f64,
        fill: super::app::Color,
    }
    impl Circle {
        #[inline(always)]
        const fn __vitrina_ctor_0_1() -> ::core::primitive::f64 {
            1.0f64
        }
        /// Creates a new `Circle`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(name: ::packvec::Utf8Bytes, fill: super::app::Color) -> Self {
            Self { name, radius: Self::__vitrina_ctor_0_1(), fill, }
        }
        /// Returns the pinned view of `name`.
        pub fn name(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.name)
        }
        /// Returns a mutable reference to `name`.
        pub const fn name_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.name
        }
        /// Returns a reference to `name`.
        pub const fn name_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.name
        }
        /// Returns a mutable reference to `name`.
        pub const fn name_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.name
        }
        /// Returns `name` by value, consuming `self`.
        pub fn into_name(self,) -> ::packvec::Utf8Bytes {
            self.name
        }
        /// Sets `name`.
        pub fn set_name(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.name = __vitrina_value;
            self
        }
        /// Sets `name` and returns `self`.
        #[must_use]
        pub fn with_name(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.name = __vitrina_value;
            self
        }
        /// Clears `name`.
        pub fn clear_name(&mut self,) -> &mut Self {
            self.name = ::core::default::Default::default();
            self
        }
        /// Updates `name` in place with `f`.
        pub fn update_name(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.name);
            self
        }
        /// Clears `name` and returns `self`.
        #[must_use]
        pub fn without_name(mut self,) -> Self {
            self.name = ::core::default::Default::default();
            self
        }
        /// Takes `name` out, leaving its default value.
        pub fn take_name(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.name)
        }
        /// Returns a copy of `radius`.
        pub const fn radius(&self,) -> ::core::primitive::f64 {
            self.radius
        }
        /// Returns a mutable reference to `radius`.
        pub const fn radius_mut(&mut self,) -> &mut ::core::primitive::f64 {
            &mut self.radius
        }
        /// Returns a reference to `radius`.
        pub const fn radius_ref(&self,) -> & ::core::primitive::f64 {
            &self.radius
        }
        /// Returns a mutable reference to `radius`.
        pub const fn radius_ref_mut(&mut self,) -> &mut ::core::primitive::f64 {
            &mut self.radius
        }
        /// Returns `radius` by value, consuming `self`.
        pub fn into_radius(self,) -> ::core::primitive::f64 {
            self.radius
        }
        /// Sets `radius`.
        pub const fn set_radius(&mut self, __vitrina_value: ::core::primitive::f64) -> &mut Self {
            self.radius = __vitrina_value;
            self
        }
        /// Sets `radius` and returns `self`.
        #[must_use]
        pub const fn with_radius(mut self, __vitrina_value: ::core::primitive::f64) -> Self {
            self.radius = __vitrina_value;
            self
        }
        /// Clears `radius`.
        pub fn clear_radius(&mut self,) -> &mut Self {
            self.radius = ::core::default::Default::default();
            self
        }
        /// Updates `radius` in place with `f`.
        pub fn update_radius(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::f64)
        ) -> &mut Self {
            __vitrina_f(&mut self.radius);
            self
        }
        /// Clears `radius` and returns `self`.
        #[must_use]
        pub fn without_radius(mut self,) -> Self {
            self.radius = ::core::default::Default::default();
            self
        }
        /// Takes `radius` out, leaving its default value.
        pub fn take_radius(&mut self,) -> ::core::primitive::f64 {
            ::core::mem::take(&mut self.radius)
        }
        /// Returns a copy of `fill`.
        pub const fn fill(&self,) -> super::app::Color {
            self.fill
        }
        /// Returns a mutable reference to `fill`.
        pub const fn fill_mut(&mut self,) -> &mut super::app::Color {
            &mut self.fill
        }
        /// Returns a reference to `fill`.
        pub const fn fill_ref(&self,) -> &super::app::Color {
            &self.fill
        }
        /// Returns a mutable reference to `fill`.
        pub const fn fill_ref_mut(&mut self,) -> &mut super::app::Color {
            &mut self.fill
        }
        /// Returns `fill` by value, consuming `self`.
        pub fn into_fill(self,) -> super::app::Color {
            self.fill
        }
        /// Sets `fill`.
        pub const fn set_fill(&mut self, __vitrina_value: super::app::Color) -> &mut Self {
            self.fill = __vitrina_value;
            self
        }
        /// Sets `fill` and returns `self`.
        #[must_use]
        pub const fn with_fill(mut self, __vitrina_value: super::app::Color) -> Self {
            self.fill = __vitrina_value;
            self
        }
        /// Clears `fill`.
        pub fn clear_fill(&mut self,) -> &mut Self {
            self.fill = ::core::default::Default::default();
            self
        }
        /// Updates `fill` in place with `f`.
        pub fn update_fill(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Color)
        ) -> &mut Self {
            __vitrina_f(&mut self.fill);
            self
        }
        /// Clears `fill` and returns `self`.
        #[must_use]
        pub fn without_fill(mut self,) -> Self {
            self.fill = ::core::default::Default::default();
            self
        }
        /// Takes `fill` out, leaving its default value.
        pub fn take_fill(&mut self,) -> super::app::Color { ::core::mem::take(&mut self.fill) }
    }
    impl Circle {
        #[inline(always)]
        fn __vitrina_default_0() -> ::packvec::Utf8Bytes {
            < ::packvec::Utf8Bytes> ::from_static("")
        }
    }
    impl Circle {
        #[inline(always)]
        fn __vitrina_default_1() -> ::core::primitive::f64 {
            1.0f64
        }
    }
    impl Circle {
        #[inline(always)]
        fn __vitrina_default_2() -> super::app::Color {
            super::app::Color::Green
        }
    }
    #[automatically_derived]
    impl ::core::default::Default for Circle {
        fn default() -> Self {
            Self {
                name: Self::__vitrina_default_0(),
                radius: Self::__vitrina_default_1(),
                fill: Self::__vitrina_default_2(),
            }
        }
    }
    impl ::vitrina::Viewable for Circle {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Circle {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Circle {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Circle {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Circle {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Circle {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::Circle {
        fn typename(&self) -> &'static ::core::primitive::str {
            "Circle"
        }
    }
    impl super::app::Shape for super::app::Circle {
        fn name(&self) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.name)
        }
    }
    impl super::app::ShapeExt for super::app::Circle {
        const TYPENAME: &'static ::core::primitive::str = "Circle";
        type Value = super::app::ShapeValue;
        fn into_value(self) -> super::app::ShapeValue {
            super::app::ShapeValue::Circle(self)
        }
    }
    impl super::app::Named for super::app::Circle {
        fn name(&self) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.name)
        }
    }
    impl super::app::NamedExt for super::app::Circle {
        const TYPENAME: &'static ::core::primitive::str = "Circle";
        type Value = super::app::NamedValue;
        fn into_value(self) -> super::app::NamedValue {
            super::app::NamedValue::Circle(self)
        }
    }
    #[derive(Debug, Clone)]
    pub struct Page {
        count: ::core::primitive::i32,
        sizes: ::std::vec::Vec< ::core::primitive::i32> ,
        next: ::core::option::Option< ::std::boxed::Box<super::app::Page> > ,
    }
    impl Page {
        #[inline(always)]
        fn __vitrina_ctor_0_0() -> ::core::primitive::i32 {
            7i32
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        fn __vitrina_ctor_0(__vitrina_sizes: ::std::vec::Vec< ::core::primitive::i32>) -> Self {
            Self {
                count: Self::__vitrina_ctor_0_0(),
                sizes: __vitrina_sizes,
                next: ::core::option::Option::None,
            }
        }
        /// Creates a new `Page`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `count` is not `const`.
        pub fn new(sizes: ::std::vec::Vec< ::core::primitive::i32>) -> Self {
            Self::__vitrina_ctor_0(sizes)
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
        /// Returns the pinned view of `sizes`.
        pub const fn sizes(&self,) -> &[::core::primitive::i32] {
            ::std::vec::Vec::as_slice(&self.sizes)
        }
        /// Returns the pinned mutable view of `sizes`.
        pub const fn sizes_mut(&mut self,) -> &mut [::core::primitive::i32] {
            ::std::vec::Vec::as_mut_slice(&mut self.sizes)
        }
        /// Returns a reference to `sizes`.
        pub const fn sizes_ref(&self,) -> & ::std::vec::Vec< ::core::primitive::i32> {
            &self.sizes
        }
        /// Returns a mutable reference to `sizes`.
        pub const fn sizes_ref_mut(&mut self,) -> &mut ::std::vec::Vec< ::core::primitive::i32> {
            &mut self.sizes
        }
        /// Returns `sizes` by value, consuming `self`.
        pub fn into_sizes(self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            self.sizes
        }
        /// Sets `sizes`.
        pub fn set_sizes(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> &mut Self {
            self.sizes = __vitrina_value;
            self
        }
        /// Sets `sizes` and returns `self`.
        #[must_use]
        pub fn with_sizes(
            mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> Self {
            self.sizes = __vitrina_value;
            self
        }
        /// Clears `sizes`.
        pub fn clear_sizes(&mut self,) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.sizes,
                0
            );
            self
        }
        /// Updates `sizes` in place with `f`.
        pub fn update_sizes(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec< ::core::primitive::i32>)
        ) -> &mut Self {
            __vitrina_f(&mut self.sizes);
            self
        }
        /// Clears `sizes` and returns `self`.
        #[must_use]
        pub fn without_sizes(mut self,) -> Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.sizes,
                0
            );
            self
        }
        /// Takes `sizes` out, leaving its default value.
        pub fn take_sizes(&mut self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            ::core::mem::take(&mut self.sizes)
        }
        /// Returns the number of items in `sizes`.
        pub fn sizes_len(&self,) -> ::core::primitive::usize {
            <[
                ::core::primitive::i32
            ]> ::len(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.sizes
                )
            )
        }
        /// Returns whether `sizes` is empty.
        pub fn sizes_is_empty(&self,) -> ::core::primitive::bool {
            <[
                ::core::primitive::i32
            ]> ::is_empty(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.sizes
                )
            )
        }
        /// Returns the item of `sizes` at `index`, if any.
        pub fn sizes_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< & ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.sizes
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `sizes` at `index`, mutably, if any.
        pub fn sizes_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.sizes
                ),
                __vitrina_index
            )
        }
        /// Returns whether `sizes` contains `value`.
        pub fn sizes_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec< ::core::primitive::i32> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.sizes,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `sizes`.
        pub fn sizes_iter(&self,) -> ::core::slice::Iter<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.sizes
                )
            )
        }
        /// Returns a mutable iterator over the items of `sizes`.
        pub fn sizes_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.sizes
                )
            )
        }
        /// Appends `value` to `sizes`.
        pub fn sizes_push(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::push(
                &mut self.sizes,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `sizes`.
        pub fn sizes_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::core::primitive::i32>
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::extend_from(
                &mut self.sizes,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `sizes` at `index`.
        pub fn sizes_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: ::core::primitive::i32
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::insert(
                &mut self.sizes,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `sizes` at `index`.
        pub fn sizes_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::primitive::i32 {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::remove(
                &mut self.sizes,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `sizes`, if any.
        pub fn sizes_pop(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::pop(
                &mut self.sizes
            )
        }
        /// Keeps only the items of `sizes` for which `f` returns `true`.
        pub fn sizes_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::core::primitive::i32
            ) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::retain(
                &mut self.sizes,
                __vitrina_f
            );
            self
        }
        /// Shortens `sizes` to at most `len` items.
        pub fn sizes_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.sizes,
                __vitrina_len
            );
            self
        }
        /// Returns the view of `next`.
        pub const fn next(&self,) -> ::vitrina::View<'_, ::core::option::Option< ::std::boxed::Box<super::app::Page> > > {
            << ::core::option::Option< ::std::boxed::Box<super::app::Page> > as ::vitrina::ConstViewable> ::Viewer> ::view(
                & < ::core::option::Option< ::std::boxed::Box<super::app::Page> > as ::vitrina::ConstViewable> ::VIEWER,
                &self.next
            )
        }
        /// Returns the mutable view of `next`.
        pub const fn next_mut(&mut self,) -> ::vitrina::ViewMut<'_, ::core::option::Option< ::std::boxed::Box<super::app::Page> > > {
            << ::core::option::Option< ::std::boxed::Box<super::app::Page> > as ::vitrina::ConstViewableMut> ::ViewerMut> ::view_mut(
                & < ::core::option::Option< ::std::boxed::Box<super::app::Page> > as ::vitrina::ConstViewableMut> ::VIEWER_MUT,
                &mut self.next
            )
        }
        /// Returns `next` as an `Option` of a reference.
        pub const fn next_ref(
            &self,
        ) -> ::core::option::Option< & ::std::boxed::Box<super::app::Page> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Page> > >();
            ::core::option::Option::as_ref(&self.next)
        }
        /// Returns `next` as an `Option` of a mutable reference.
        pub const fn next_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::std::boxed::Box<super::app::Page> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Page> > >();
            ::core::option::Option::as_mut(&mut self.next)
        }
        /// Returns `next` by value, consuming `self`.
        pub fn into_next(self,) -> ::core::option::Option< ::std::boxed::Box<super::app::Page> > {
            self.next
        }
        /// Sets `next`.
        pub fn set_next(
            &mut self,
            __vitrina_value: ::std::boxed::Box<super::app::Page>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Page> > >();
            self.next = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `next` and returns `self`.
        #[must_use]
        pub fn with_next(mut self, __vitrina_value: ::std::boxed::Box<super::app::Page>) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Page> > >();
            self.next = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `next`.
        pub fn clear_next(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Page> > >();
            self.next = ::core::option::Option::None;
            self
        }
        /// Updates `next` in place with `f`.
        pub fn update_next(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::std::boxed::Box<super::app::Page> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.next);
            self
        }
        /// Sets `next` to `value` (or `None` to clear it).
        pub fn maybe_set_next(
            &mut self,
            __vitrina_value: ::core::option::Option< ::std::boxed::Box<super::app::Page> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Page> > >();
            self.next = __vitrina_value;
            self
        }
        /// Sets `next` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_next(
            mut self,
            __vitrina_value: ::core::option::Option< ::std::boxed::Box<super::app::Page> >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Page> > >();
            self.next = __vitrina_value;
            self
        }
        /// Clears `next` and returns `self`.
        #[must_use]
        pub fn without_next(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Page> > >();
            self.next = ::core::option::Option::None;
            self
        }
        /// Takes `next` out, leaving its default value.
        pub fn take_next(
            &mut self,
        ) -> ::core::option::Option< ::std::boxed::Box<super::app::Page> > {
            ::core::mem::take(&mut self.next)
        }
    }
    impl Page {
        #[inline(always)]
        fn __vitrina_default_0() -> ::core::primitive::i32 {
            7i32
        }
    }
    impl Page {
        #[inline(always)]
        fn __vitrina_default_1() -> ::std::vec::Vec< ::core::primitive::i32> {
            ::std::vec::Vec::new()
        }
    }
    #[automatically_derived]
    impl ::core::default::Default for Page {
        fn default() -> Self {
            Self {
                count: Self::__vitrina_default_0(),
                sizes: Self::__vitrina_default_1(),
                next: ::core::default::Default::default(),
            }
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
    #[derive(Debug, Clone)]
    pub struct Settings {
        wait: crate::facts_types::Cents,
        shape: super::app::ShapeValue,
        named: super::app::NamedValue,
        last: super::app::Circle,
        page: super::app::Page,
        first: super::app::Page,
    }
    impl Settings {
        #[inline(always)]
        fn __vitrina_ctor_0_3() -> super::app::Circle {
            super::app::Circle::new(
                < ::packvec::Utf8Bytes> ::from_static("unit"),
                super::app::Color::Green
            )
        }
        #[inline(always)]
        fn __vitrina_ctor_0_4() -> super::app::Page {
            super::app::Page::new(::std::vec::Vec::new()).with_count(5i32)
        }
        /// Creates a new `Settings`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `page` is not `const`.
        pub fn new(
            wait: crate::facts_types::Cents,
            shape: super::app::ShapeValue,
            named: super::app::NamedValue,
            first: super::app::Page
        ) -> Self {
            Self {
                wait,
                shape,
                named,
                last: Self::__vitrina_ctor_0_3(),
                page: Self::__vitrina_ctor_0_4(),
                first,
            }
        }
        /// Returns a copy of `wait`.
        pub const fn wait(&self,) -> crate::facts_types::Cents {
            self.wait
        }
        /// Returns a mutable reference to `wait`.
        pub const fn wait_mut(&mut self,) -> &mut crate::facts_types::Cents {
            &mut self.wait
        }
        /// Returns a reference to `wait`.
        pub const fn wait_ref(&self,) -> &crate::facts_types::Cents {
            &self.wait
        }
        /// Returns a mutable reference to `wait`.
        pub const fn wait_ref_mut(&mut self,) -> &mut crate::facts_types::Cents {
            &mut self.wait
        }
        /// Returns `wait` by value, consuming `self`.
        pub fn into_wait(self,) -> crate::facts_types::Cents {
            self.wait
        }
        /// Sets `wait`.
        pub const fn set_wait(&mut self, __vitrina_value: crate::facts_types::Cents) -> &mut Self {
            self.wait = __vitrina_value;
            self
        }
        /// Sets `wait` and returns `self`.
        #[must_use]
        pub const fn with_wait(mut self, __vitrina_value: crate::facts_types::Cents) -> Self {
            self.wait = __vitrina_value;
            self
        }
        /// Updates `wait` in place with `f`.
        pub fn update_wait(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut crate::facts_types::Cents)
        ) -> &mut Self {
            __vitrina_f(&mut self.wait);
            self
        }
        /// Returns a reference to `shape`.
        pub const fn shape(&self,) -> &super::app::ShapeValue {
            &self.shape
        }
        /// Returns a mutable reference to `shape`.
        pub const fn shape_mut(&mut self,) -> &mut super::app::ShapeValue {
            &mut self.shape
        }
        /// Returns a reference to `shape`.
        pub const fn shape_ref(&self,) -> &super::app::ShapeValue {
            &self.shape
        }
        /// Returns a mutable reference to `shape`.
        pub const fn shape_ref_mut(&mut self,) -> &mut super::app::ShapeValue {
            &mut self.shape
        }
        /// Returns `shape` by value, consuming `self`.
        pub fn into_shape(self,) -> super::app::ShapeValue {
            self.shape
        }
        /// Sets `shape`.
        pub fn set_shape(&mut self, __vitrina_value: super::app::ShapeValue) -> &mut Self {
            self.shape = __vitrina_value;
            self
        }
        /// Sets `shape` and returns `self`.
        #[must_use]
        pub fn with_shape(mut self, __vitrina_value: super::app::ShapeValue) -> Self {
            self.shape = __vitrina_value;
            self
        }
        /// Clears `shape`.
        pub fn clear_shape(&mut self,) -> &mut Self {
            self.shape = ::core::default::Default::default();
            self
        }
        /// Updates `shape` in place with `f`.
        pub fn update_shape(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::ShapeValue)
        ) -> &mut Self {
            __vitrina_f(&mut self.shape);
            self
        }
        /// Clears `shape` and returns `self`.
        #[must_use]
        pub fn without_shape(mut self,) -> Self {
            self.shape = ::core::default::Default::default();
            self
        }
        /// Takes `shape` out, leaving its default value.
        pub fn take_shape(&mut self,) -> super::app::ShapeValue {
            ::core::mem::take(&mut self.shape)
        }
        /// Returns a reference to `named`.
        pub const fn named(&self,) -> &super::app::NamedValue {
            &self.named
        }
        /// Returns a mutable reference to `named`.
        pub const fn named_mut(&mut self,) -> &mut super::app::NamedValue {
            &mut self.named
        }
        /// Returns a reference to `named`.
        pub const fn named_ref(&self,) -> &super::app::NamedValue {
            &self.named
        }
        /// Returns a mutable reference to `named`.
        pub const fn named_ref_mut(&mut self,) -> &mut super::app::NamedValue {
            &mut self.named
        }
        /// Returns `named` by value, consuming `self`.
        pub fn into_named(self,) -> super::app::NamedValue {
            self.named
        }
        /// Sets `named`.
        pub fn set_named(&mut self, __vitrina_value: super::app::NamedValue) -> &mut Self {
            self.named = __vitrina_value;
            self
        }
        /// Sets `named` and returns `self`.
        #[must_use]
        pub fn with_named(mut self, __vitrina_value: super::app::NamedValue) -> Self {
            self.named = __vitrina_value;
            self
        }
        /// Clears `named`.
        pub fn clear_named(&mut self,) -> &mut Self {
            self.named = ::core::default::Default::default();
            self
        }
        /// Updates `named` in place with `f`.
        pub fn update_named(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::NamedValue)
        ) -> &mut Self {
            __vitrina_f(&mut self.named);
            self
        }
        /// Clears `named` and returns `self`.
        #[must_use]
        pub fn without_named(mut self,) -> Self {
            self.named = ::core::default::Default::default();
            self
        }
        /// Takes `named` out, leaving its default value.
        pub fn take_named(&mut self,) -> super::app::NamedValue {
            ::core::mem::take(&mut self.named)
        }
        /// Returns a reference to `last`.
        pub const fn last(&self,) -> &super::app::Circle {
            &self.last
        }
        /// Returns a mutable reference to `last`.
        pub const fn last_mut(&mut self,) -> &mut super::app::Circle {
            &mut self.last
        }
        /// Returns a reference to `last`.
        pub const fn last_ref(&self,) -> &super::app::Circle {
            &self.last
        }
        /// Returns a mutable reference to `last`.
        pub const fn last_ref_mut(&mut self,) -> &mut super::app::Circle {
            &mut self.last
        }
        /// Returns `last` by value, consuming `self`.
        pub fn into_last(self,) -> super::app::Circle {
            self.last
        }
        /// Sets `last`.
        pub fn set_last(&mut self, __vitrina_value: super::app::Circle) -> &mut Self {
            self.last = __vitrina_value;
            self
        }
        /// Sets `last` and returns `self`.
        #[must_use]
        pub fn with_last(mut self, __vitrina_value: super::app::Circle) -> Self {
            self.last = __vitrina_value;
            self
        }
        /// Clears `last`.
        pub fn clear_last(&mut self,) -> &mut Self {
            self.last = ::core::default::Default::default();
            self
        }
        /// Updates `last` in place with `f`.
        pub fn update_last(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Circle)
        ) -> &mut Self {
            __vitrina_f(&mut self.last);
            self
        }
        /// Clears `last` and returns `self`.
        #[must_use]
        pub fn without_last(mut self,) -> Self {
            self.last = ::core::default::Default::default();
            self
        }
        /// Takes `last` out, leaving its default value.
        pub fn take_last(&mut self,) -> super::app::Circle {
            ::core::mem::take(&mut self.last)
        }
        /// Returns a reference to `page`.
        pub const fn page(&self,) -> &super::app::Page {
            &self.page
        }
        /// Returns a mutable reference to `page`.
        pub const fn page_mut(&mut self,) -> &mut super::app::Page {
            &mut self.page
        }
        /// Returns a reference to `page`.
        pub const fn page_ref(&self,) -> &super::app::Page {
            &self.page
        }
        /// Returns a mutable reference to `page`.
        pub const fn page_ref_mut(&mut self,) -> &mut super::app::Page {
            &mut self.page
        }
        /// Returns `page` by value, consuming `self`.
        pub fn into_page(self,) -> super::app::Page {
            self.page
        }
        /// Sets `page`.
        pub fn set_page(&mut self, __vitrina_value: super::app::Page) -> &mut Self {
            self.page = __vitrina_value;
            self
        }
        /// Sets `page` and returns `self`.
        #[must_use]
        pub fn with_page(mut self, __vitrina_value: super::app::Page) -> Self {
            self.page = __vitrina_value;
            self
        }
        /// Clears `page`.
        pub fn clear_page(&mut self,) -> &mut Self {
            self.page = ::core::default::Default::default();
            self
        }
        /// Updates `page` in place with `f`.
        pub fn update_page(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Page)
        ) -> &mut Self {
            __vitrina_f(&mut self.page);
            self
        }
        /// Clears `page` and returns `self`.
        #[must_use]
        pub fn without_page(mut self,) -> Self {
            self.page = ::core::default::Default::default();
            self
        }
        /// Takes `page` out, leaving its default value.
        pub fn take_page(&mut self,) -> super::app::Page {
            ::core::mem::take(&mut self.page)
        }
        /// Returns a reference to `first`.
        pub const fn first(&self,) -> &super::app::Page {
            &self.first
        }
        /// Returns a mutable reference to `first`.
        pub const fn first_mut(&mut self,) -> &mut super::app::Page {
            &mut self.first
        }
        /// Returns a reference to `first`.
        pub const fn first_ref(&self,) -> &super::app::Page {
            &self.first
        }
        /// Returns a mutable reference to `first`.
        pub const fn first_ref_mut(&mut self,) -> &mut super::app::Page {
            &mut self.first
        }
        /// Returns `first` by value, consuming `self`.
        pub fn into_first(self,) -> super::app::Page {
            self.first
        }
        /// Sets `first`.
        pub fn set_first(&mut self, __vitrina_value: super::app::Page) -> &mut Self {
            self.first = __vitrina_value;
            self
        }
        /// Sets `first` and returns `self`.
        #[must_use]
        pub fn with_first(mut self, __vitrina_value: super::app::Page) -> Self {
            self.first = __vitrina_value;
            self
        }
        /// Clears `first`.
        pub fn clear_first(&mut self,) -> &mut Self {
            self.first = ::core::default::Default::default();
            self
        }
        /// Updates `first` in place with `f`.
        pub fn update_first(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Page)
        ) -> &mut Self {
            __vitrina_f(&mut self.first);
            self
        }
        /// Clears `first` and returns `self`.
        #[must_use]
        pub fn without_first(mut self,) -> Self {
            self.first = ::core::default::Default::default();
            self
        }
        /// Takes `first` out, leaving its default value.
        pub fn take_first(&mut self,) -> super::app::Page { ::core::mem::take(&mut self.first) }
    }
    impl Settings {
        #[inline(always)]
        fn __vitrina_default_0() -> crate::facts_types::Cents {
            crate::facts_types::cents("30")
        }
    }
    impl Settings {
        #[inline(always)]
        fn __vitrina_default_1() -> super::app::ShapeValue {
            <super::app::ShapeValue as ::core::default::Default> ::default()
        }
    }
    impl Settings {
        #[inline(always)]
        fn __vitrina_default_2() -> super::app::NamedValue {
            <super::app::NamedValue as ::core::default::Default> ::default()
        }
    }
    impl Settings {
        #[inline(always)]
        fn __vitrina_default_3() -> super::app::Circle {
            super::app::Circle::new(
                < ::packvec::Utf8Bytes> ::from_static("unit"),
                super::app::Color::Green
            )
        }
    }
    impl Settings {
        #[inline(always)]
        fn __vitrina_default_4() -> super::app::Page {
            super::app::Page::new(::std::vec::Vec::new()).with_count(5i32)
        }
    }
    impl Settings {
        #[inline(always)]
        fn __vitrina_default_5() -> super::app::Page {
            <super::app::Page as ::core::default::Default> ::default()
        }
    }
    #[automatically_derived]
    impl ::core::default::Default for Settings {
        fn default() -> Self {
            Self {
                wait: Self::__vitrina_default_0(),
                shape: Self::__vitrina_default_1(),
                named: Self::__vitrina_default_2(),
                last: Self::__vitrina_default_3(),
                page: Self::__vitrina_default_4(),
                first: Self::__vitrina_default_5(),
            }
        }
    }
    impl ::vitrina::Viewable for Settings {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Settings {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Settings {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Settings {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Settings {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Settings {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct NoDefault {
        id: ::packvec::Utf8Bytes,
        color: super::app::Color,
    }
    impl NoDefault {
        /// Creates a new `NoDefault`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(id: ::packvec::Utf8Bytes, color: super::app::Color) -> Self {
            Self { id, color, }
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
        /// Returns a copy of `color`.
        pub const fn color(&self,) -> super::app::Color {
            self.color
        }
        /// Returns a mutable reference to `color`.
        pub const fn color_mut(&mut self,) -> &mut super::app::Color {
            &mut self.color
        }
        /// Returns a reference to `color`.
        pub const fn color_ref(&self,) -> &super::app::Color {
            &self.color
        }
        /// Returns a mutable reference to `color`.
        pub const fn color_ref_mut(&mut self,) -> &mut super::app::Color {
            &mut self.color
        }
        /// Returns `color` by value, consuming `self`.
        pub fn into_color(self,) -> super::app::Color {
            self.color
        }
        /// Sets `color`.
        pub const fn set_color(&mut self, __vitrina_value: super::app::Color) -> &mut Self {
            self.color = __vitrina_value;
            self
        }
        /// Sets `color` and returns `self`.
        #[must_use]
        pub const fn with_color(mut self, __vitrina_value: super::app::Color) -> Self {
            self.color = __vitrina_value;
            self
        }
        /// Clears `color`.
        pub fn clear_color(&mut self,) -> &mut Self {
            self.color = ::core::default::Default::default();
            self
        }
        /// Updates `color` in place with `f`.
        pub fn update_color(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Color)
        ) -> &mut Self {
            __vitrina_f(&mut self.color);
            self
        }
        /// Clears `color` and returns `self`.
        #[must_use]
        pub fn without_color(mut self,) -> Self {
            self.color = ::core::default::Default::default();
            self
        }
        /// Takes `color` out, leaving its default value.
        pub fn take_color(&mut self,) -> super::app::Color { ::core::mem::take(&mut self.color) }
    }
    impl ::vitrina::Viewable for NoDefault {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for NoDefault {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for NoDefault {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for NoDefault {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for NoDefault {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for NoDefault {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
