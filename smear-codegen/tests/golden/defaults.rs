/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
pub mod app {
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    pub enum Color {
        Red,
        #[deprecated(note = "use RED")]
        Old,
    }
    impl Color {
        /// Returns whether `self` is `Red`.
        pub const fn is_red(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Red)
        }
        /// Returns whether `self` is `Old`.
        #[deprecated(note = "use RED")]
        pub const fn is_old(&self,) -> ::core::primitive::bool {
            #[allow(deprecated)]
            { ::core::matches!(self, Self::Old) }
        }
        /// Returns the string form of this variant.
        pub const fn as_str(&self,) -> &'static ::core::primitive::str {
            #[allow(deprecated)]
            {
                match *self {
                    Self::Red => "RED",
                    Self::Old => "OLD",
                }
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
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum Pick {
        Id(::packvec::Utf8Bytes),
        Name(::packvec::Utf8Bytes),
    }
    #[allow(clippy::large_enum_variant)]
    impl Pick {
        /// Returns whether `self` is `Id`.
        pub const fn is_id(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Id(..))
        }
        /// Returns the payload of `Id`, panicking on any other variant.
        pub fn unwrap_id(self,) -> ::packvec::Utf8Bytes {
            match self {
                Self::Id(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `Id`, panicking on any other variant.
        pub const fn unwrap_id_ref(&self,) -> & ::packvec::Utf8Bytes {
            match *self {
                Self::Id(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `Id`, panicking on any other variant.
        pub const fn unwrap_id_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            match *self {
                Self::Id(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `Id`, or `Err(self)` on any other variant.
        pub fn try_unwrap_id(self,) -> ::core::result::Result< ::packvec::Utf8Bytes, Self> {
            match self {
                Self::Id(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `Id`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_id_ref(&self,) -> ::core::result::Result< & ::packvec::Utf8Bytes, &Self> {
            match *self {
                Self::Id(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `Id`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_id_mut(
            &mut self,
        ) -> ::core::result::Result< &mut ::packvec::Utf8Bytes, &mut Self> {
            match *self {
                Self::Id(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns whether `self` is `Name`.
        pub const fn is_name(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Name(..))
        }
        /// Returns the payload of `Name`, panicking on any other variant.
        pub fn unwrap_name(self,) -> ::packvec::Utf8Bytes {
            match self {
                Self::Name(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `Name`, panicking on any other variant.
        pub const fn unwrap_name_ref(&self,) -> & ::packvec::Utf8Bytes {
            match *self {
                Self::Name(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `Name`, panicking on any other variant.
        pub const fn unwrap_name_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            match *self {
                Self::Name(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `Name`, or `Err(self)` on any other variant.
        pub fn try_unwrap_name(self,) -> ::core::result::Result< ::packvec::Utf8Bytes, Self> {
            match self {
                Self::Name(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `Name`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_name_ref(&self,) -> ::core::result::Result< & ::packvec::Utf8Bytes, &Self> {
            match *self {
                Self::Name(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `Name`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_name_mut(
            &mut self,
        ) -> ::core::result::Result< &mut ::packvec::Utf8Bytes, &mut Self> {
            match *self {
                Self::Name(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        const fn __vitrina_variant_name(&self) -> &'static ::core::primitive::str {
            match *self {
                Self::Id(..) => "unexpected variant `Id`",
                Self::Name(..) => "unexpected variant `Name`",
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for Pick {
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
    impl ::vitrina::ViewableMut for Pick {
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
    impl ::vitrina::ConstViewable for Pick {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for Pick {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for Pick {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for Pick {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum Filter {
        Not(::std::boxed::Box<super::app::Filter>),
        Eq(::packvec::Utf8Bytes),
    }
    #[allow(clippy::large_enum_variant)]
    impl Filter {
        /// Returns whether `self` is `Not`.
        pub const fn is_not(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Not(..))
        }
        /// Returns the payload of `Not`, panicking on any other variant.
        pub fn unwrap_not(self,) -> ::std::boxed::Box<super::app::Filter> {
            match self {
                Self::Not(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `Not`, panicking on any other variant.
        pub const fn unwrap_not_ref(&self,) -> & ::std::boxed::Box<super::app::Filter> {
            match *self {
                Self::Not(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `Not`, panicking on any other variant.
        pub const fn unwrap_not_mut(&mut self,) -> &mut ::std::boxed::Box<super::app::Filter> {
            match *self {
                Self::Not(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `Not`, or `Err(self)` on any other variant.
        pub fn try_unwrap_not(
            self,
        ) -> ::core::result::Result< ::std::boxed::Box<super::app::Filter> , Self> {
            match self {
                Self::Not(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `Not`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_not_ref(
            &self,
        ) -> ::core::result::Result< & ::std::boxed::Box<super::app::Filter> , &Self> {
            match *self {
                Self::Not(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `Not`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_not_mut(
            &mut self,
        ) -> ::core::result::Result< &mut ::std::boxed::Box<super::app::Filter> , &mut Self> {
            match *self {
                Self::Not(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns whether `self` is `Eq`.
        pub const fn is_eq(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Eq(..))
        }
        /// Returns the payload of `Eq`, panicking on any other variant.
        pub fn unwrap_eq(self,) -> ::packvec::Utf8Bytes {
            match self {
                Self::Eq(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `Eq`, panicking on any other variant.
        pub const fn unwrap_eq_ref(&self,) -> & ::packvec::Utf8Bytes {
            match *self {
                Self::Eq(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `Eq`, panicking on any other variant.
        pub const fn unwrap_eq_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            match *self {
                Self::Eq(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `Eq`, or `Err(self)` on any other variant.
        pub fn try_unwrap_eq(self,) -> ::core::result::Result< ::packvec::Utf8Bytes, Self> {
            match self {
                Self::Eq(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `Eq`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_eq_ref(&self,) -> ::core::result::Result< & ::packvec::Utf8Bytes, &Self> {
            match *self {
                Self::Eq(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `Eq`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_eq_mut(
            &mut self,
        ) -> ::core::result::Result< &mut ::packvec::Utf8Bytes, &mut Self> {
            match *self {
                Self::Eq(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        const fn __vitrina_variant_name(&self) -> &'static ::core::primitive::str {
            match *self {
                Self::Not(..) => "unexpected variant `Not`",
                Self::Eq(..) => "unexpected variant `Eq`",
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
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
    #[allow(clippy::large_enum_variant)]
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
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewable for Filter {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for Filter {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for Filter {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for Filter {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct P {
        a: ::core::option::Option< ::core::primitive::i32> ,
        b: ::core::primitive::i32,
        c: ::core::option::Option< ::core::primitive::i32> ,
        e: ::core::option::Option< ::core::primitive::i32> ,
    }
    impl P {
        #[inline(always)]
        fn __vitrina_ctor_0_0() -> ::core::option::Option< ::core::primitive::i32> {
            ::core::option::Option::Some(3i32)
        }
        #[inline(always)]
        fn __vitrina_ctor_0_3() -> ::core::option::Option< ::core::primitive::i32> {
            ::core::option::Option::Some(7i32)
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        fn __vitrina_ctor_0(__vitrina_b: ::core::primitive::i32) -> Self {
            Self {
                a: Self::__vitrina_ctor_0_0(),
                b: __vitrina_b,
                c: ::core::option::Option::None,
                e: Self::__vitrina_ctor_0_3(),
            }
        }
        /// Creates a new `P`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `e` is not `const`.
        pub fn new(b: ::core::primitive::i32) -> Self {
            Self::__vitrina_ctor_0(b)
        }
        /// Returns a copy of `a`.
        pub const fn a(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.a
        }
        /// Returns `a` as an `Option` of a mutable reference.
        pub const fn a_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.a)
        }
        /// Returns `a` as an `Option` of a reference.
        pub const fn a_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.a)
        }
        /// Returns `a` as an `Option` of a mutable reference.
        pub const fn a_ref_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.a)
        }
        /// Returns `a` by value, consuming `self`.
        pub fn into_a(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.a
        }
        /// Sets `a`.
        pub const fn set_a(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.a = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `a` and returns `self`.
        #[must_use]
        pub const fn with_a(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.a = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `a`.
        pub const fn clear_a(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.a = ::core::option::Option::None;
            self
        }
        /// Updates `a` in place with `f`.
        pub fn update_a(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.a);
            self
        }
        /// Sets `a` to `value` (or `None` to clear it).
        pub const fn maybe_set_a(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.a = __vitrina_value;
            self
        }
        /// Sets `a` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_a(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.a = __vitrina_value;
            self
        }
        /// Clears `a` and returns `self`.
        #[must_use]
        pub const fn without_a(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.a = ::core::option::Option::None;
            self
        }
        /// Takes `a` out, leaving its default value.
        pub fn take_a(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.a)
        }
        /// Returns a copy of `b`.
        pub const fn b(&self,) -> ::core::primitive::i32 {
            self.b
        }
        /// Returns a mutable reference to `b`.
        pub const fn b_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.b
        }
        /// Returns a reference to `b`.
        pub const fn b_ref(&self,) -> & ::core::primitive::i32 {
            &self.b
        }
        /// Returns a mutable reference to `b`.
        pub const fn b_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.b
        }
        /// Returns `b` by value, consuming `self`.
        pub fn into_b(self,) -> ::core::primitive::i32 {
            self.b
        }
        /// Sets `b`.
        pub const fn set_b(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.b = __vitrina_value;
            self
        }
        /// Sets `b` and returns `self`.
        #[must_use]
        pub const fn with_b(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.b = __vitrina_value;
            self
        }
        /// Clears `b`.
        pub fn clear_b(&mut self,) -> &mut Self {
            self.b = ::core::default::Default::default();
            self
        }
        /// Updates `b` in place with `f`.
        pub fn update_b(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.b);
            self
        }
        /// Clears `b` and returns `self`.
        #[must_use]
        pub fn without_b(mut self,) -> Self {
            self.b = ::core::default::Default::default();
            self
        }
        /// Takes `b` out, leaving its default value.
        pub fn take_b(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.b)
        }
        /// Returns a copy of `c`.
        pub const fn c(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.c
        }
        /// Returns `c` as an `Option` of a mutable reference.
        pub const fn c_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.c)
        }
        /// Returns `c` as an `Option` of a reference.
        pub const fn c_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.c)
        }
        /// Returns `c` as an `Option` of a mutable reference.
        pub const fn c_ref_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.c)
        }
        /// Returns `c` by value, consuming `self`.
        pub fn into_c(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.c
        }
        /// Sets `c`.
        pub const fn set_c(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.c = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `c` and returns `self`.
        #[must_use]
        pub const fn with_c(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.c = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `c`.
        pub const fn clear_c(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.c = ::core::option::Option::None;
            self
        }
        /// Updates `c` in place with `f`.
        pub fn update_c(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.c);
            self
        }
        /// Sets `c` to `value` (or `None` to clear it).
        pub const fn maybe_set_c(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.c = __vitrina_value;
            self
        }
        /// Sets `c` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_c(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.c = __vitrina_value;
            self
        }
        /// Clears `c` and returns `self`.
        #[must_use]
        pub const fn without_c(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.c = ::core::option::Option::None;
            self
        }
        /// Takes `c` out, leaving its default value.
        pub fn take_c(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.c)
        }
        /// Returns a copy of `e`.
        pub const fn e(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.e
        }
        /// Returns `e` as an `Option` of a mutable reference.
        pub const fn e_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.e)
        }
        /// Returns `e` as an `Option` of a reference.
        pub const fn e_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.e)
        }
        /// Returns `e` as an `Option` of a mutable reference.
        pub const fn e_ref_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.e)
        }
        /// Returns `e` by value, consuming `self`.
        pub fn into_e(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.e
        }
        /// Sets `e`.
        pub const fn set_e(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.e = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `e` and returns `self`.
        #[must_use]
        pub const fn with_e(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.e = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `e`.
        pub const fn clear_e(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.e = ::core::option::Option::None;
            self
        }
        /// Updates `e` in place with `f`.
        pub fn update_e(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.e);
            self
        }
        /// Sets `e` to `value` (or `None` to clear it).
        pub const fn maybe_set_e(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.e = __vitrina_value;
            self
        }
        /// Sets `e` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_e(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.e = __vitrina_value;
            self
        }
        /// Clears `e` and returns `self`.
        #[must_use]
        pub const fn without_e(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.e = ::core::option::Option::None;
            self
        }
        /// Takes `e` out, leaving its default value.
        pub fn take_e(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.e)
        }
    }
    impl ::vitrina::Viewable for P {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for P {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for P {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for P {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for P {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for P {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    #[allow(clippy::mutable_key_type)]
    pub struct ConstDefaults {
        i: ::core::primitive::i32,
        nz: ::core::num::NonZero< ::core::primitive::u32> ,
        f: ::core::primitive::f32,
        id: ::packvec::Utf8Bytes,
        s: ::packvec::Utf8Bytes,
        b: ::packvec::Bytes,
        c: super::app::Color,
        old: super::app::Color,
        empty_list: ::std::vec::Vec< ::core::primitive::i32> ,
        empty_set: ::std::collections::BTreeSet< ::packvec::Utf8Bytes> ,
        empty_map: ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > ,
        pick: super::app::Pick,
        opt: ::core::option::Option< ::core::primitive::i32> ,
    }
    #[allow(clippy::mutable_key_type)]
    impl ConstDefaults {
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_0() -> ::core::primitive::i32 {
            10i32
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_1() -> ::core::num::NonZero< ::core::primitive::u32> {
            match ::core::num::NonZero:: < ::core::primitive::u32> ::new(5u32) {
                ::core::option::Option::Some(value) => value,
                ::core::option::Option::None => ::core::panic!("non-zero schema default was zero"),
            }
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_2() -> ::core::primitive::f32 {
            0.1f32
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_3() -> ::packvec::Utf8Bytes {
            < ::packvec::Utf8Bytes> ::from_static("7")
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_4() -> ::packvec::Utf8Bytes {
            < ::packvec::Utf8Bytes> ::from_static("hi")
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_5() -> ::packvec::Bytes {
            < ::packvec::Bytes> ::from_static(b"\0\xFF")
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_6() -> super::app::Color {
            super::app::Color::Red
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_7() -> super::app::Color {
            {
                #[allow(deprecated)]
                let value = super::app::Color::Old;
                value
            }
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_8() -> ::std::vec::Vec< ::core::primitive::i32> {
            ::std::vec::Vec::new()
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_9() -> ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            ::std::collections::BTreeSet::new()
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_10() -> ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            ::std::collections::BTreeMap::new()
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_11() -> super::app::Pick {
            super::app::Pick::Id(< ::packvec::Utf8Bytes> ::from_static("7"))
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_12() -> ::core::option::Option< ::core::primitive::i32> {
            ::core::option::Option::None
        }
        /// Creates a new `ConstDefaults`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self {
                i: Self::__vitrina_ctor_0_0(),
                nz: Self::__vitrina_ctor_0_1(),
                f: Self::__vitrina_ctor_0_2(),
                id: Self::__vitrina_ctor_0_3(),
                s: Self::__vitrina_ctor_0_4(),
                b: Self::__vitrina_ctor_0_5(),
                c: Self::__vitrina_ctor_0_6(),
                old: Self::__vitrina_ctor_0_7(),
                empty_list: Self::__vitrina_ctor_0_8(),
                empty_set: Self::__vitrina_ctor_0_9(),
                empty_map: Self::__vitrina_ctor_0_10(),
                pick: Self::__vitrina_ctor_0_11(),
                opt: Self::__vitrina_ctor_0_12(),
            }
        }
        /// Returns a copy of `i`.
        pub const fn i(&self,) -> ::core::primitive::i32 {
            self.i
        }
        /// Returns a mutable reference to `i`.
        pub const fn i_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.i
        }
        /// Returns a reference to `i`.
        pub const fn i_ref(&self,) -> & ::core::primitive::i32 {
            &self.i
        }
        /// Returns a mutable reference to `i`.
        pub const fn i_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.i
        }
        /// Returns `i` by value, consuming `self`.
        pub fn into_i(self,) -> ::core::primitive::i32 {
            self.i
        }
        /// Sets `i`.
        pub const fn set_i(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.i = __vitrina_value;
            self
        }
        /// Sets `i` and returns `self`.
        #[must_use]
        pub const fn with_i(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.i = __vitrina_value;
            self
        }
        /// Clears `i`.
        pub fn clear_i(&mut self,) -> &mut Self {
            self.i = ::core::default::Default::default();
            self
        }
        /// Updates `i` in place with `f`.
        pub fn update_i(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.i);
            self
        }
        /// Clears `i` and returns `self`.
        #[must_use]
        pub fn without_i(mut self,) -> Self {
            self.i = ::core::default::Default::default();
            self
        }
        /// Takes `i` out, leaving its default value.
        pub fn take_i(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.i)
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
        /// Returns a copy of `f`.
        pub const fn f(&self,) -> ::core::primitive::f32 {
            self.f
        }
        /// Returns a mutable reference to `f`.
        pub const fn f_mut(&mut self,) -> &mut ::core::primitive::f32 {
            &mut self.f
        }
        /// Returns a reference to `f`.
        pub const fn f_ref(&self,) -> & ::core::primitive::f32 {
            &self.f
        }
        /// Returns a mutable reference to `f`.
        pub const fn f_ref_mut(&mut self,) -> &mut ::core::primitive::f32 {
            &mut self.f
        }
        /// Returns `f` by value, consuming `self`.
        pub fn into_f(self,) -> ::core::primitive::f32 {
            self.f
        }
        /// Sets `f`.
        pub const fn set_f(&mut self, __vitrina_value: ::core::primitive::f32) -> &mut Self {
            self.f = __vitrina_value;
            self
        }
        /// Sets `f` and returns `self`.
        #[must_use]
        pub const fn with_f(mut self, __vitrina_value: ::core::primitive::f32) -> Self {
            self.f = __vitrina_value;
            self
        }
        /// Clears `f`.
        pub fn clear_f(&mut self,) -> &mut Self {
            self.f = ::core::default::Default::default();
            self
        }
        /// Updates `f` in place with `f`.
        pub fn update_f(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::f32)
        ) -> &mut Self {
            __vitrina_f(&mut self.f);
            self
        }
        /// Clears `f` and returns `self`.
        #[must_use]
        pub fn without_f(mut self,) -> Self {
            self.f = ::core::default::Default::default();
            self
        }
        /// Takes `f` out, leaving its default value.
        pub fn take_f(&mut self,) -> ::core::primitive::f32 {
            ::core::mem::take(&mut self.f)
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
        /// Returns the pinned view of `s`.
        pub fn s(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.s)
        }
        /// Returns a mutable reference to `s`.
        pub const fn s_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.s
        }
        /// Returns a reference to `s`.
        pub const fn s_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.s
        }
        /// Returns a mutable reference to `s`.
        pub const fn s_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.s
        }
        /// Returns `s` by value, consuming `self`.
        pub fn into_s(self,) -> ::packvec::Utf8Bytes {
            self.s
        }
        /// Sets `s`.
        pub fn set_s(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.s = __vitrina_value;
            self
        }
        /// Sets `s` and returns `self`.
        #[must_use]
        pub fn with_s(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.s = __vitrina_value;
            self
        }
        /// Clears `s`.
        pub fn clear_s(&mut self,) -> &mut Self {
            self.s = ::core::default::Default::default();
            self
        }
        /// Updates `s` in place with `f`.
        pub fn update_s(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.s);
            self
        }
        /// Clears `s` and returns `self`.
        #[must_use]
        pub fn without_s(mut self,) -> Self {
            self.s = ::core::default::Default::default();
            self
        }
        /// Takes `s` out, leaving its default value.
        pub fn take_s(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.s)
        }
        /// Returns the pinned view of `b`.
        pub fn b(&self,) -> &[::core::primitive::u8] {
            < ::packvec::Bytes> ::as_slice(&self.b)
        }
        /// Returns a mutable reference to `b`.
        pub const fn b_mut(&mut self,) -> &mut ::packvec::Bytes {
            &mut self.b
        }
        /// Returns a reference to `b`.
        pub const fn b_ref(&self,) -> & ::packvec::Bytes {
            &self.b
        }
        /// Returns a mutable reference to `b`.
        pub const fn b_ref_mut(&mut self,) -> &mut ::packvec::Bytes {
            &mut self.b
        }
        /// Returns `b` by value, consuming `self`.
        pub fn into_b(self,) -> ::packvec::Bytes {
            self.b
        }
        /// Sets `b`.
        pub fn set_b(&mut self, __vitrina_value: ::packvec::Bytes) -> &mut Self {
            self.b = __vitrina_value;
            self
        }
        /// Sets `b` and returns `self`.
        #[must_use]
        pub fn with_b(mut self, __vitrina_value: ::packvec::Bytes) -> Self {
            self.b = __vitrina_value;
            self
        }
        /// Clears `b`.
        pub fn clear_b(&mut self,) -> &mut Self {
            self.b = ::core::default::Default::default();
            self
        }
        /// Updates `b` in place with `f`.
        pub fn update_b(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.b);
            self
        }
        /// Clears `b` and returns `self`.
        #[must_use]
        pub fn without_b(mut self,) -> Self {
            self.b = ::core::default::Default::default();
            self
        }
        /// Takes `b` out, leaving its default value.
        pub fn take_b(&mut self,) -> ::packvec::Bytes {
            ::core::mem::take(&mut self.b)
        }
        /// Returns a copy of `c`.
        pub const fn c(&self,) -> super::app::Color {
            self.c
        }
        /// Returns a mutable reference to `c`.
        pub const fn c_mut(&mut self,) -> &mut super::app::Color {
            &mut self.c
        }
        /// Returns a reference to `c`.
        pub const fn c_ref(&self,) -> &super::app::Color {
            &self.c
        }
        /// Returns a mutable reference to `c`.
        pub const fn c_ref_mut(&mut self,) -> &mut super::app::Color {
            &mut self.c
        }
        /// Returns `c` by value, consuming `self`.
        pub fn into_c(self,) -> super::app::Color {
            self.c
        }
        /// Sets `c`.
        pub const fn set_c(&mut self, __vitrina_value: super::app::Color) -> &mut Self {
            self.c = __vitrina_value;
            self
        }
        /// Sets `c` and returns `self`.
        #[must_use]
        pub const fn with_c(mut self, __vitrina_value: super::app::Color) -> Self {
            self.c = __vitrina_value;
            self
        }
        /// Updates `c` in place with `f`.
        pub fn update_c(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Color)
        ) -> &mut Self {
            __vitrina_f(&mut self.c);
            self
        }
        /// Returns a copy of `old`.
        pub const fn old(&self,) -> super::app::Color {
            self.old
        }
        /// Returns a mutable reference to `old`.
        pub const fn old_mut(&mut self,) -> &mut super::app::Color {
            &mut self.old
        }
        /// Returns a reference to `old`.
        pub const fn old_ref(&self,) -> &super::app::Color {
            &self.old
        }
        /// Returns a mutable reference to `old`.
        pub const fn old_ref_mut(&mut self,) -> &mut super::app::Color {
            &mut self.old
        }
        /// Returns `old` by value, consuming `self`.
        pub fn into_old(self,) -> super::app::Color {
            self.old
        }
        /// Sets `old`.
        pub const fn set_old(&mut self, __vitrina_value: super::app::Color) -> &mut Self {
            self.old = __vitrina_value;
            self
        }
        /// Sets `old` and returns `self`.
        #[must_use]
        pub const fn with_old(mut self, __vitrina_value: super::app::Color) -> Self {
            self.old = __vitrina_value;
            self
        }
        /// Updates `old` in place with `f`.
        pub fn update_old(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Color)
        ) -> &mut Self {
            __vitrina_f(&mut self.old);
            self
        }
        /// Returns the pinned view of `empty_list`.
        pub const fn empty_list(&self,) -> &[::core::primitive::i32] {
            ::std::vec::Vec::as_slice(&self.empty_list)
        }
        /// Returns the pinned mutable view of `empty_list`.
        pub const fn empty_list_mut(&mut self,) -> &mut [::core::primitive::i32] {
            ::std::vec::Vec::as_mut_slice(&mut self.empty_list)
        }
        /// Returns a reference to `empty_list`.
        pub const fn empty_list_ref(&self,) -> & ::std::vec::Vec< ::core::primitive::i32> {
            &self.empty_list
        }
        /// Returns a mutable reference to `empty_list`.
        pub const fn empty_list_ref_mut(
            &mut self,
        ) -> &mut ::std::vec::Vec< ::core::primitive::i32> {
            &mut self.empty_list
        }
        /// Returns `empty_list` by value, consuming `self`.
        pub fn into_empty_list(self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            self.empty_list
        }
        /// Sets `empty_list`.
        pub fn set_empty_list(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> &mut Self {
            self.empty_list = __vitrina_value;
            self
        }
        /// Sets `empty_list` and returns `self`.
        #[must_use]
        pub fn with_empty_list(
            mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> Self {
            self.empty_list = __vitrina_value;
            self
        }
        /// Clears `empty_list`.
        pub fn clear_empty_list(&mut self,) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.empty_list,
                0
            );
            self
        }
        /// Updates `empty_list` in place with `f`.
        pub fn update_empty_list(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec< ::core::primitive::i32>)
        ) -> &mut Self {
            __vitrina_f(&mut self.empty_list);
            self
        }
        /// Clears `empty_list` and returns `self`.
        #[must_use]
        pub fn without_empty_list(mut self,) -> Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.empty_list,
                0
            );
            self
        }
        /// Takes `empty_list` out, leaving its default value.
        pub fn take_empty_list(&mut self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            ::core::mem::take(&mut self.empty_list)
        }
        /// Returns the number of items in `empty_list`.
        pub fn empty_list_len(&self,) -> ::core::primitive::usize {
            <[
                ::core::primitive::i32
            ]> ::len(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.empty_list
                )
            )
        }
        /// Returns whether `empty_list` is empty.
        pub fn empty_list_is_empty(&self,) -> ::core::primitive::bool {
            <[
                ::core::primitive::i32
            ]> ::is_empty(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.empty_list
                )
            )
        }
        /// Returns the item of `empty_list` at `index`, if any.
        pub fn empty_list_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< & ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.empty_list
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `empty_list` at `index`, mutably, if any.
        pub fn empty_list_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.empty_list
                ),
                __vitrina_index
            )
        }
        /// Returns whether `empty_list` contains `value`.
        pub fn empty_list_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec< ::core::primitive::i32> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.empty_list,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `empty_list`.
        pub fn empty_list_iter(&self,) -> ::core::slice::Iter<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.empty_list
                )
            )
        }
        /// Returns a mutable iterator over the items of `empty_list`.
        pub fn empty_list_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.empty_list
                )
            )
        }
        /// Appends `value` to `empty_list`.
        pub fn empty_list_push(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::push(
                &mut self.empty_list,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `empty_list`.
        pub fn empty_list_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::core::primitive::i32>
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::extend_from(
                &mut self.empty_list,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `empty_list` at `index`.
        pub fn empty_list_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: ::core::primitive::i32
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::insert(
                &mut self.empty_list,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `empty_list` at `index`.
        pub fn empty_list_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::primitive::i32 {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::remove(
                &mut self.empty_list,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `empty_list`, if any.
        pub fn empty_list_pop(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::pop(
                &mut self.empty_list
            )
        }
        /// Keeps only the items of `empty_list` for which `f` returns `true`.
        pub fn empty_list_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::core::primitive::i32
            ) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::retain(
                &mut self.empty_list,
                __vitrina_f
            );
            self
        }
        /// Shortens `empty_list` to at most `len` items.
        pub fn empty_list_truncate(
            &mut self,
            __vitrina_len: ::core::primitive::usize
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.empty_list,
                __vitrina_len
            );
            self
        }
        /// Returns a reference to `empty_set`.
        pub const fn empty_set(&self,) -> & ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            &self.empty_set
        }
        /// Returns a mutable reference to `empty_set`.
        pub const fn empty_set_mut(
            &mut self,
        ) -> &mut ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            &mut self.empty_set
        }
        /// Returns a reference to `empty_set`.
        pub const fn empty_set_ref(
            &self,
        ) -> & ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            &self.empty_set
        }
        /// Returns a mutable reference to `empty_set`.
        pub const fn empty_set_ref_mut(
            &mut self,
        ) -> &mut ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            &mut self.empty_set
        }
        /// Returns `empty_set` by value, consuming `self`.
        pub fn into_empty_set(self,) -> ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            self.empty_set
        }
        /// Sets `empty_set`.
        pub fn set_empty_set(
            &mut self,
            __vitrina_value: ::std::collections::BTreeSet< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.empty_set = __vitrina_value;
            self
        }
        /// Sets `empty_set` and returns `self`.
        #[must_use]
        pub fn with_empty_set(
            mut self,
            __vitrina_value: ::std::collections::BTreeSet< ::packvec::Utf8Bytes>
        ) -> Self {
            self.empty_set = __vitrina_value;
            self
        }
        /// Clears `empty_set`.
        pub fn clear_empty_set(&mut self,) -> &mut Self {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::clear(
                &mut self.empty_set
            );
            self
        }
        /// Updates `empty_set` in place with `f`.
        pub fn update_empty_set(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::BTreeSet< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.empty_set);
            self
        }
        /// Clears `empty_set` and returns `self`.
        #[must_use]
        pub fn without_empty_set(mut self,) -> Self {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::clear(
                &mut self.empty_set
            );
            self
        }
        /// Takes `empty_set` out, leaving its default value.
        pub fn take_empty_set(&mut self,) -> ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.empty_set
            )
        }
        /// Returns the number of members of `empty_set`.
        pub fn empty_set_len(&self,) -> ::core::primitive::usize {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::len(
                &self.empty_set
            )
        }
        /// Returns whether `empty_set` has no member.
        pub fn empty_set_is_empty(&self,) -> ::core::primitive::bool {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::is_empty(
                &self.empty_set
            )
        }
        /// Returns whether `empty_set` holds `member`.
        pub fn empty_set_contains<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_member: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::BTreeSet< ::packvec::Utf8Bytes> : ::vitrina::SetLookup<__VitrinaI> {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::SetLookup<__VitrinaI> > ::contains(
                &self.empty_set,
                __vitrina_member
            )
        }
        /// Adds `member` to `empty_set`, and returns whether it was not there.
        pub fn empty_set_insert(
            &mut self,
            __vitrina_member: ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> >
        ) -> ::core::primitive::bool
        where
            Self: ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > > {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::insert(
                &mut self.empty_set,
                __vitrina_member
            )
        }
        /// Adds every member of `iter` to `empty_set`.
        pub fn empty_set_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >
        ) -> &mut Self
        where
            Self: ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > > {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::extend_from(
                &mut self.empty_set,
                __vitrina_iter
            );
            self
        }
        /// Removes `member` from `empty_set`, and returns whether it was there.
        pub fn empty_set_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_member: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::BTreeSet< ::packvec::Utf8Bytes> : ::vitrina::SetLookup<__VitrinaI> {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::SetLookup<__VitrinaI> > ::remove(
                &mut self.empty_set,
                __vitrina_member
            )
        }
        /// Keeps only the members of `empty_set` for which `f` returns `true`.
        pub fn empty_set_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            Self: ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > > {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::retain(
                &mut self.empty_set,
                __vitrina_f
            );
            self
        }
        /// Returns a reference to `empty_map`.
        pub const fn empty_map(&self,) -> & ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &self.empty_map
        }
        /// Returns a mutable reference to `empty_map`.
        pub const fn empty_map_mut(
            &mut self,
        ) -> &mut ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &mut self.empty_map
        }
        /// Returns a reference to `empty_map`.
        pub const fn empty_map_ref(&self,) -> & ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &self.empty_map
        }
        /// Returns a mutable reference to `empty_map`.
        pub const fn empty_map_ref_mut(
            &mut self,
        ) -> &mut ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &mut self.empty_map
        }
        /// Returns `empty_map` by value, consuming `self`.
        pub fn into_empty_map(self,) -> ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            self.empty_map
        }
        /// Sets `empty_map`.
        pub fn set_empty_map(
            &mut self,
            __vitrina_value: ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> &mut Self {
            self.empty_map = __vitrina_value;
            self
        }
        /// Sets `empty_map` and returns `self`.
        #[must_use]
        pub fn with_empty_map(
            mut self,
            __vitrina_value: ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            self.empty_map = __vitrina_value;
            self
        }
        /// Clears `empty_map`.
        pub fn clear_empty_map(&mut self,) -> &mut Self {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::clear(
                &mut self.empty_map
            );
            self
        }
        /// Updates `empty_map` in place with `f`.
        pub fn update_empty_map(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.empty_map);
            self
        }
        /// Clears `empty_map` and returns `self`.
        #[must_use]
        pub fn without_empty_map(mut self,) -> Self {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::clear(
                &mut self.empty_map
            );
            self
        }
        /// Takes `empty_map` out, leaving its default value.
        pub fn take_empty_map(&mut self,) -> ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.empty_map
            )
        }
        /// Returns the number of entries in `empty_map`.
        pub fn empty_map_len(&self,) -> ::core::primitive::usize {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::len(
                &self.empty_map
            )
        }
        /// Returns whether `empty_map` has no entry.
        pub fn empty_map_is_empty(&self,) -> ::core::primitive::bool {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::is_empty(
                &self.empty_map
            )
        }
        /// Returns the value under `key` in `empty_map`, if any.
        pub fn empty_map_get<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< & ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::get(
                &self.empty_map,
                __vitrina_key
            )
        }
        /// Returns the value under `key` in `empty_map`, mutably, if any.
        pub fn empty_map_get_mut<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< &mut ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::get_mut(
                &mut self.empty_map,
                __vitrina_key
            )
        }
        /// Returns whether `empty_map` has an entry under `key`.
        pub fn empty_map_contains_key<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::contains_key(
                &self.empty_map,
                __vitrina_key
            )
        }
        /// Inserts `value` under `key` in `empty_map`, and returns the value it replaces, if any.
        pub fn empty_map_insert(
            &mut self,
            __vitrina_key: ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
            __vitrina_value: ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::insert(
                &mut self.empty_map,
                __vitrina_key,
                __vitrina_value
            )
        }
        /// Inserts every entry of `iter` into `empty_map`.
        pub fn empty_map_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = (
                ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
                ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
            )>
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::extend_from(
                &mut self.empty_map,
                __vitrina_iter
            );
            self
        }
        /// Removes the entry under `key` from `empty_map`, and returns its value, if any.
        pub fn empty_map_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::remove(
                &mut self.empty_map,
                __vitrina_key
            )
        }
        /// Keeps only the entries of `empty_map` for which `f` returns `true`.
        pub fn empty_map_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
                &mut ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::retain(
                &mut self.empty_map,
                __vitrina_f
            );
            self
        }
        /// Returns a reference to `pick`.
        pub const fn pick(&self,) -> &super::app::Pick {
            &self.pick
        }
        /// Returns a mutable reference to `pick`.
        pub const fn pick_mut(&mut self,) -> &mut super::app::Pick {
            &mut self.pick
        }
        /// Returns a reference to `pick`.
        pub const fn pick_ref(&self,) -> &super::app::Pick {
            &self.pick
        }
        /// Returns a mutable reference to `pick`.
        pub const fn pick_ref_mut(&mut self,) -> &mut super::app::Pick {
            &mut self.pick
        }
        /// Returns `pick` by value, consuming `self`.
        pub fn into_pick(self,) -> super::app::Pick {
            self.pick
        }
        /// Sets `pick`.
        pub fn set_pick(&mut self, __vitrina_value: super::app::Pick) -> &mut Self {
            self.pick = __vitrina_value;
            self
        }
        /// Sets `pick` and returns `self`.
        #[must_use]
        pub fn with_pick(mut self, __vitrina_value: super::app::Pick) -> Self {
            self.pick = __vitrina_value;
            self
        }
        /// Updates `pick` in place with `f`.
        pub fn update_pick(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Pick)
        ) -> &mut Self {
            __vitrina_f(&mut self.pick);
            self
        }
        /// Returns a copy of `opt`.
        pub const fn opt(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.opt
        }
        /// Returns `opt` as an `Option` of a mutable reference.
        pub const fn opt_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.opt)
        }
        /// Returns `opt` as an `Option` of a reference.
        pub const fn opt_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.opt)
        }
        /// Returns `opt` as an `Option` of a mutable reference.
        pub const fn opt_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.opt)
        }
        /// Returns `opt` by value, consuming `self`.
        pub fn into_opt(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.opt
        }
        /// Sets `opt`.
        pub const fn set_opt(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `opt` and returns `self`.
        #[must_use]
        pub const fn with_opt(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `opt`.
        pub const fn clear_opt(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt = ::core::option::Option::None;
            self
        }
        /// Updates `opt` in place with `f`.
        pub fn update_opt(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.opt);
            self
        }
        /// Sets `opt` to `value` (or `None` to clear it).
        pub const fn maybe_set_opt(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt = __vitrina_value;
            self
        }
        /// Sets `opt` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_opt(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt = __vitrina_value;
            self
        }
        /// Clears `opt` and returns `self`.
        #[must_use]
        pub const fn without_opt(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.opt = ::core::option::Option::None;
            self
        }
        /// Takes `opt` out, leaving its default value.
        pub fn take_opt(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.opt)
        }
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::Viewable for ConstDefaults {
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
    impl ::vitrina::ViewableMut for ConstDefaults {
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
    impl ::vitrina::ConstViewable for ConstDefaults {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstViewableMut for ConstDefaults {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstOptionViewable for ConstDefaults {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstOptionViewableMut for ConstDefaults {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    #[allow(clippy::mutable_key_type)]
    pub struct NonConstDefaults {
        xs: ::std::vec::Vec< ::core::primitive::i32> ,
        m: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > ,
        p: super::app::P,
        f: super::app::Filter,
        std_str: ::std::string::String,
    }
    #[allow(clippy::mutable_key_type)]
    impl NonConstDefaults {
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        fn __vitrina_ctor_0_0() -> ::std::vec::Vec< ::core::primitive::i32> {
            ::std::vec![1i32]
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        fn __vitrina_ctor_0_1() -> ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            ::core::iter::FromIterator::from_iter(
                [(< ::packvec::Utf8Bytes> ::from_static("a"), ::core::option::Option::None)]
            )
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        fn __vitrina_ctor_0_2() -> super::app::P {
            super::app::P::new(1i32).maybe_with_c(::core::option::Option::None).with_e(5i32)
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        fn __vitrina_ctor_0_3() -> super::app::Filter {
            super::app::Filter::Not(
                ::std::boxed::Box::new(
                    super::app::Filter::Eq(< ::packvec::Utf8Bytes> ::from_static("x"))
                )
            )
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        fn __vitrina_ctor_0_4() -> ::std::string::String {
            ::std::string::String::from("x")
        }
        /// Creates a new `NonConstDefaults`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `xs` is not `const`.
        #[allow(clippy::new_without_default)]
        pub fn new() -> Self {
            Self {
                xs: Self::__vitrina_ctor_0_0(),
                m: Self::__vitrina_ctor_0_1(),
                p: Self::__vitrina_ctor_0_2(),
                f: Self::__vitrina_ctor_0_3(),
                std_str: Self::__vitrina_ctor_0_4(),
            }
        }
        /// Returns the pinned view of `xs`.
        pub const fn xs(&self,) -> &[::core::primitive::i32] {
            ::std::vec::Vec::as_slice(&self.xs)
        }
        /// Returns the pinned mutable view of `xs`.
        pub const fn xs_mut(&mut self,) -> &mut [::core::primitive::i32] {
            ::std::vec::Vec::as_mut_slice(&mut self.xs)
        }
        /// Returns a reference to `xs`.
        pub const fn xs_ref(&self,) -> & ::std::vec::Vec< ::core::primitive::i32> {
            &self.xs
        }
        /// Returns a mutable reference to `xs`.
        pub const fn xs_ref_mut(&mut self,) -> &mut ::std::vec::Vec< ::core::primitive::i32> {
            &mut self.xs
        }
        /// Returns `xs` by value, consuming `self`.
        pub fn into_xs(self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            self.xs
        }
        /// Sets `xs`.
        pub fn set_xs(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> &mut Self {
            self.xs = __vitrina_value;
            self
        }
        /// Sets `xs` and returns `self`.
        #[must_use]
        pub fn with_xs(
            mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> Self {
            self.xs = __vitrina_value;
            self
        }
        /// Clears `xs`.
        pub fn clear_xs(&mut self,) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.xs,
                0
            );
            self
        }
        /// Updates `xs` in place with `f`.
        pub fn update_xs(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec< ::core::primitive::i32>)
        ) -> &mut Self {
            __vitrina_f(&mut self.xs);
            self
        }
        /// Clears `xs` and returns `self`.
        #[must_use]
        pub fn without_xs(mut self,) -> Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.xs,
                0
            );
            self
        }
        /// Takes `xs` out, leaving its default value.
        pub fn take_xs(&mut self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            ::core::mem::take(&mut self.xs)
        }
        /// Returns the number of items in `xs`.
        pub fn xs_len(&self,) -> ::core::primitive::usize {
            <[
                ::core::primitive::i32
            ]> ::len(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.xs
                )
            )
        }
        /// Returns whether `xs` is empty.
        pub fn xs_is_empty(&self,) -> ::core::primitive::bool {
            <[
                ::core::primitive::i32
            ]> ::is_empty(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.xs
                )
            )
        }
        /// Returns the item of `xs` at `index`, if any.
        pub fn xs_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< & ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.xs
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `xs` at `index`, mutably, if any.
        pub fn xs_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.xs
                ),
                __vitrina_index
            )
        }
        /// Returns whether `xs` contains `value`.
        pub fn xs_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec< ::core::primitive::i32> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.xs,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `xs`.
        pub fn xs_iter(&self,) -> ::core::slice::Iter<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.xs
                )
            )
        }
        /// Returns a mutable iterator over the items of `xs`.
        pub fn xs_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.xs
                )
            )
        }
        /// Appends `value` to `xs`.
        pub fn xs_push(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::push(
                &mut self.xs,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `xs`.
        pub fn xs_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::core::primitive::i32>
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::extend_from(
                &mut self.xs,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `xs` at `index`.
        pub fn xs_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: ::core::primitive::i32
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::insert(
                &mut self.xs,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `xs` at `index`.
        pub fn xs_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::primitive::i32 {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::remove(
                &mut self.xs,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `xs`, if any.
        pub fn xs_pop(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::pop(&mut self.xs)
        }
        /// Keeps only the items of `xs` for which `f` returns `true`.
        pub fn xs_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::core::primitive::i32
            ) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::retain(
                &mut self.xs,
                __vitrina_f
            );
            self
        }
        /// Shortens `xs` to at most `len` items.
        pub fn xs_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.xs,
                __vitrina_len
            );
            self
        }
        /// Returns a reference to `m`.
        pub const fn m(&self,) -> & ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &self.m
        }
        /// Returns a mutable reference to `m`.
        pub const fn m_mut(&mut self,) -> &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &mut self.m
        }
        /// Returns a reference to `m`.
        pub const fn m_ref(&self,) -> & ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &self.m
        }
        /// Returns a mutable reference to `m`.
        pub const fn m_ref_mut(
            &mut self,
        ) -> &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &mut self.m
        }
        /// Returns `m` by value, consuming `self`.
        pub fn into_m(self,) -> ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            self.m
        }
        /// Sets `m`.
        pub fn set_m(
            &mut self,
            __vitrina_value: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> &mut Self {
            self.m = __vitrina_value;
            self
        }
        /// Sets `m` and returns `self`.
        #[must_use]
        pub fn with_m(
            mut self,
            __vitrina_value: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            self.m = __vitrina_value;
            self
        }
        /// Clears `m`.
        pub fn clear_m(&mut self,) -> &mut Self {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::clear(
                &mut self.m
            );
            self
        }
        /// Updates `m` in place with `f`.
        pub fn update_m(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.m);
            self
        }
        /// Clears `m` and returns `self`.
        #[must_use]
        pub fn without_m(mut self,) -> Self {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::clear(
                &mut self.m
            );
            self
        }
        /// Takes `m` out, leaving its default value.
        pub fn take_m(&mut self,) -> ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.m
            )
        }
        /// Returns the number of entries in `m`.
        pub fn m_len(&self,) -> ::core::primitive::usize {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::len(
                &self.m
            )
        }
        /// Returns whether `m` has no entry.
        pub fn m_is_empty(&self,) -> ::core::primitive::bool {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::is_empty(
                &self.m
            )
        }
        /// Returns the value under `key` in `m`, if any.
        pub fn m_get<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< & ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::get(
                &self.m,
                __vitrina_key
            )
        }
        /// Returns the value under `key` in `m`, mutably, if any.
        pub fn m_get_mut<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< &mut ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::get_mut(
                &mut self.m,
                __vitrina_key
            )
        }
        /// Returns whether `m` has an entry under `key`.
        pub fn m_contains_key<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::contains_key(
                &self.m,
                __vitrina_key
            )
        }
        /// Inserts `value` under `key` in `m`, and returns the value it replaces, if any.
        pub fn m_insert(
            &mut self,
            __vitrina_key: ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
            __vitrina_value: ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::insert(
                &mut self.m,
                __vitrina_key,
                __vitrina_value
            )
        }
        /// Inserts every entry of `iter` into `m`.
        pub fn m_extend(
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
                &mut self.m,
                __vitrina_iter
            );
            self
        }
        /// Removes the entry under `key` from `m`, and returns its value, if any.
        pub fn m_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::remove(
                &mut self.m,
                __vitrina_key
            )
        }
        /// Keeps only the entries of `m` for which `f` returns `true`.
        pub fn m_retain(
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
                &mut self.m,
                __vitrina_f
            );
            self
        }
        /// Returns a reference to `p`.
        pub const fn p(&self,) -> &super::app::P {
            &self.p
        }
        /// Returns a mutable reference to `p`.
        pub const fn p_mut(&mut self,) -> &mut super::app::P {
            &mut self.p
        }
        /// Returns a reference to `p`.
        pub const fn p_ref(&self,) -> &super::app::P {
            &self.p
        }
        /// Returns a mutable reference to `p`.
        pub const fn p_ref_mut(&mut self,) -> &mut super::app::P {
            &mut self.p
        }
        /// Returns `p` by value, consuming `self`.
        pub fn into_p(self,) -> super::app::P {
            self.p
        }
        /// Sets `p`.
        pub fn set_p(&mut self, __vitrina_value: super::app::P) -> &mut Self {
            self.p = __vitrina_value;
            self
        }
        /// Sets `p` and returns `self`.
        #[must_use]
        pub fn with_p(mut self, __vitrina_value: super::app::P) -> Self {
            self.p = __vitrina_value;
            self
        }
        /// Updates `p` in place with `f`.
        pub fn update_p(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::P)
        ) -> &mut Self {
            __vitrina_f(&mut self.p);
            self
        }
        /// Returns a reference to `f`.
        pub const fn f(&self,) -> &super::app::Filter {
            &self.f
        }
        /// Returns a mutable reference to `f`.
        pub const fn f_mut(&mut self,) -> &mut super::app::Filter {
            &mut self.f
        }
        /// Returns a reference to `f`.
        pub const fn f_ref(&self,) -> &super::app::Filter {
            &self.f
        }
        /// Returns a mutable reference to `f`.
        pub const fn f_ref_mut(&mut self,) -> &mut super::app::Filter {
            &mut self.f
        }
        /// Returns `f` by value, consuming `self`.
        pub fn into_f(self,) -> super::app::Filter {
            self.f
        }
        /// Sets `f`.
        pub fn set_f(&mut self, __vitrina_value: super::app::Filter) -> &mut Self {
            self.f = __vitrina_value;
            self
        }
        /// Sets `f` and returns `self`.
        #[must_use]
        pub fn with_f(mut self, __vitrina_value: super::app::Filter) -> Self {
            self.f = __vitrina_value;
            self
        }
        /// Updates `f` in place with `f`.
        pub fn update_f(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Filter)
        ) -> &mut Self {
            __vitrina_f(&mut self.f);
            self
        }
        /// Returns the pinned view of `std_str`.
        pub const fn std_str(&self,) -> & ::core::primitive::str {
            ::std::string::String::as_str(&self.std_str)
        }
        /// Returns a mutable reference to `std_str`.
        pub const fn std_str_mut(&mut self,) -> &mut ::std::string::String {
            &mut self.std_str
        }
        /// Returns a reference to `std_str`.
        pub const fn std_str_ref(&self,) -> & ::std::string::String {
            &self.std_str
        }
        /// Returns a mutable reference to `std_str`.
        pub const fn std_str_ref_mut(&mut self,) -> &mut ::std::string::String {
            &mut self.std_str
        }
        /// Returns `std_str` by value, consuming `self`.
        pub fn into_std_str(self,) -> ::std::string::String {
            self.std_str
        }
        /// Sets `std_str`.
        pub fn set_std_str(&mut self, __vitrina_value: ::std::string::String) -> &mut Self {
            self.std_str = __vitrina_value;
            self
        }
        /// Sets `std_str` and returns `self`.
        #[must_use]
        pub fn with_std_str(mut self, __vitrina_value: ::std::string::String) -> Self {
            self.std_str = __vitrina_value;
            self
        }
        /// Clears `std_str`.
        pub fn clear_std_str(&mut self,) -> &mut Self {
            self.std_str = ::core::default::Default::default();
            self
        }
        /// Updates `std_str` in place with `f`.
        pub fn update_std_str(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::string::String)
        ) -> &mut Self {
            __vitrina_f(&mut self.std_str);
            self
        }
        /// Clears `std_str` and returns `self`.
        #[must_use]
        pub fn without_std_str(mut self,) -> Self {
            self.std_str = ::core::default::Default::default();
            self
        }
        /// Takes `std_str` out, leaving its default value.
        pub fn take_std_str(&mut self,) -> ::std::string::String {
            ::core::mem::take(&mut self.std_str)
        }
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::Viewable for NonConstDefaults {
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
    impl ::vitrina::ViewableMut for NonConstDefaults {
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
    impl ::vitrina::ConstViewable for NonConstDefaults {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstViewableMut for NonConstDefaults {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstOptionViewable for NonConstDefaults {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstOptionViewableMut for NonConstDefaults {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
