/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
pub mod app {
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
}
