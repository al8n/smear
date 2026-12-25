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
        Green,
    }
    /// The error returned when parsing `Color` from a string fails.
    pub struct ParseColorError<'a>(::vitrina::__private::Cow<'a, ::core::primitive::str>);
    impl<'a> ParseColorError<'a> {
        #[inline(always)]
        const fn __vitrina_new(
            __vitrina_input: ::vitrina::__private::Cow<'a, ::core::primitive::str> ,
        ) -> Self {
            Self(__vitrina_input)
        }
        /// Returns the input that was rejected.
        pub const fn input(&self) -> & ::core::primitive::str {
            ::vitrina::__private::cow_as_str(&self.0)
        }
        #[doc = " Converts this error into an owned `'static` error."]
        pub fn into_owned(self) -> ParseColorError<'static> {
            ParseColorError(::vitrina::__private::into_owned_str(self.0))
        }
    }
    impl ::core::fmt::Debug for ParseColorError<'_> {
        fn fmt(&self, __vitrina_f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
            ::core::fmt::DebugTuple::finish(
                ::core::fmt::DebugTuple::field(
                    &mut ::core::fmt::Formatter::debug_tuple(__vitrina_f, "ParseColorError"),
                    & ::vitrina::__private::cow_as_str(&self.0),
                )
            )
        }
    }
    #[automatically_derived]
    impl ::core::clone::Clone for ParseColorError<'_> {
        fn clone(&self) -> Self { Self(::core::clone::Clone::clone(&self.0)) }
    }
    impl ::core::cmp::PartialEq for ParseColorError<'_> {
        fn eq(&self, __vitrina_other: &Self) -> ::core::primitive::bool {
            ::core::cmp::PartialEq::eq(
                ::vitrina::__private::cow_as_str(&self.0),
                ::vitrina::__private::cow_as_str(&__vitrina_other.0),
            )
        }
    }
    impl ::core::cmp::Eq for ParseColorError<'_> {}
    impl ::core::fmt::Display for ParseColorError<'_> {
        fn fmt(&self, __vitrina_f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
            ::vitrina::__private::fmt_parse_error(
                __vitrina_f,
                "Color",
                ::vitrina::__private::cow_as_str(&self.0),
                &["RED", "GREEN",],
            )
        }
    }
    impl ::core::error::Error for ParseColorError<'_> {}
    impl Color {
        /// Returns whether `self` is `Red`.
        pub const fn is_red(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Red)
        }
        /// Returns whether `self` is `Green`.
        pub const fn is_green(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Green)
        }
        #[inline(always)]
        const fn __vitrina_as_str(&self) -> &'static ::core::primitive::str {
            match *self {
                Self::Red => "RED",
                Self::Green => "GREEN",
            }
        }
        /// Returns the string form of this variant.
        pub const fn as_str(&self,) -> &'static ::core::primitive::str {
            Self::__vitrina_as_str(self)
        }
        /// Parses a variant from its string form.
        #[allow(clippy::needless_lifetimes)]
        pub const fn try_from_str<'__vitrina>(
            __vitrina_s: &'__vitrina ::core::primitive::str
        ) -> ::core::result::Result<Self, ParseColorError<'__vitrina>> {
            match < ::core::primitive::str> ::as_bytes(__vitrina_s) {
                b"RED" => ::core::result::Result::Ok(Self::Red),
                b"GREEN" => ::core::result::Result::Ok(Self::Green),
                _ => ::core::result::Result::Err(
                    <ParseColorError<'__vitrina>> ::__vitrina_new(
                        ::vitrina::__private::Cow:: <'__vitrina, ::core::primitive::str> ::from_ref(
                            __vitrina_s
                        ),
                    )
                ),
            }
        }
    }
    impl ::core::fmt::Display for Color {
        fn fmt(&self, __vitrina_f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
            ::core::fmt::Formatter::write_str(__vitrina_f, Self::__vitrina_as_str(self))
        }
    }
    impl ::core::str::FromStr for Color {
        type Err = ParseColorError<'static> ;
        fn from_str(__vitrina_s: & ::core::primitive::str,) -> ::core::result::Result<Self, <Self as ::core::str::FromStr> ::Err> {
            ::core::result::Result::map_err(
                Self::try_from_str(__vitrina_s),
                ParseColorError::into_owned
            )
        }
    }
    impl<'__vitrina> ::core::convert::TryFrom< &'__vitrina ::core::primitive::str>
    for Color {
        type Error = ParseColorError<'__vitrina> ;
        fn try_from(
            __vitrina_s: &'__vitrina ::core::primitive::str,
        ) -> ::core::result::Result<
            Self,
            <Self as ::core::convert::TryFrom< &'__vitrina ::core::primitive::str>> ::Error,
        > {
            Self::try_from_str(__vitrina_s)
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
    pub struct Opts {
        limit: ::core::primitive::i32,
        color: super::app::Color,
        tags: ::std::vec::Vec< ::packvec::Utf8Bytes> ,
        s: ::packvec::Utf8Bytes,
    }
    impl Opts {
        /// The default value of `limit`.
        pub const DEFAULT_LIMIT: ::core::primitive::i32 = 10i32;
        /// Returns the default value of `limit`.
        pub const fn default_limit() -> ::core::primitive::i32 {
            Self::DEFAULT_LIMIT
        }
        /// The default value of `color`.
        pub const DEFAULT_COLOR: super::app::Color = super::app::Color::Red;
        /// Returns the default value of `color`.
        pub const fn default_color() -> super::app::Color {
            Self::DEFAULT_COLOR
        }
        /// Returns the default value of `tags`.
        pub fn default_tags() -> ::std::vec::Vec< ::packvec::Utf8Bytes> {
            ::std::vec![< ::packvec::Utf8Bytes> ::from_static("a")]
        }
        /// The default value of `s`.
        #[allow(clippy::declare_interior_mutable_const)]
        pub const DEFAULT_S: ::packvec::Utf8Bytes = < ::packvec::Utf8Bytes> ::from_static("hi");
        /// Returns the default value of `s`.
        pub const fn default_s() -> ::packvec::Utf8Bytes {
            Self::DEFAULT_S
        }
        /// Creates a new `Opts`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `tags` is not `const`.
        pub fn new() -> Self {
            Self {
                limit: Self::default_limit(),
                color: Self::default_color(),
                tags: Self::default_tags(),
                s: Self::default_s(),
            }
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
        /// Updates `color` in place with `f`.
        pub fn update_color(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Color)
        ) -> &mut Self {
            __vitrina_f(&mut self.color);
            self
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
        pub fn tags_at(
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
        pub fn tags_at_mut(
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
        pub fn tags_contains<__VitrinaI>(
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
        pub fn tags_push(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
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
        pub fn tags_insert(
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
        pub fn tags_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::packvec::Utf8Bytes {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::remove(
                &mut self.tags,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `tags`, if any.
        pub fn tags_pop(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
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
        pub fn take_s(&mut self,) -> ::packvec::Utf8Bytes { ::core::mem::take(&mut self.s) }
    }
    #[automatically_derived]
    impl ::core::default::Default for Opts {
        fn default() -> Self { Self::new() }
    }
    impl ::vitrina::Viewable for Opts {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Opts {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Opts {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Opts {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Opts {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Opts {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Query {
        opts: super::app::Opts,
        after: ::core::option::Option< ::packvec::Utf8Bytes> ,
    }
    impl Query {
        /// Returns the default value of `opts`.
        pub fn default_opts() -> super::app::Opts {
            super::app::Opts::new()
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        fn __vitrina_ctor_0() -> Self {
            Self { opts: Self::default_opts(), after: ::core::option::Option::None, }
        }
        /// Creates a new `Query`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `opts` is not `const`.
        pub fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns a reference to `opts`.
        pub const fn opts(&self,) -> &super::app::Opts {
            &self.opts
        }
        /// Returns a mutable reference to `opts`.
        pub const fn opts_mut(&mut self,) -> &mut super::app::Opts {
            &mut self.opts
        }
        /// Returns a reference to `opts`.
        pub const fn opts_ref(&self,) -> &super::app::Opts {
            &self.opts
        }
        /// Returns a mutable reference to `opts`.
        pub const fn opts_ref_mut(&mut self,) -> &mut super::app::Opts {
            &mut self.opts
        }
        /// Returns `opts` by value, consuming `self`.
        pub fn into_opts(self,) -> super::app::Opts {
            self.opts
        }
        /// Sets `opts`.
        pub fn set_opts(&mut self, __vitrina_value: super::app::Opts) -> &mut Self {
            self.opts = __vitrina_value;
            self
        }
        /// Sets `opts` and returns `self`.
        #[must_use]
        pub fn with_opts(mut self, __vitrina_value: super::app::Opts) -> Self {
            self.opts = __vitrina_value;
            self
        }
        /// Clears `opts`.
        pub fn clear_opts(&mut self,) -> &mut Self {
            self.opts = ::core::default::Default::default();
            self
        }
        /// Updates `opts` in place with `f`.
        pub fn update_opts(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Opts)
        ) -> &mut Self {
            __vitrina_f(&mut self.opts);
            self
        }
        /// Clears `opts` and returns `self`.
        #[must_use]
        pub fn without_opts(mut self,) -> Self {
            self.opts = ::core::default::Default::default();
            self
        }
        /// Takes `opts` out, leaving its default value.
        pub fn take_opts(&mut self,) -> super::app::Opts {
            ::core::mem::take(&mut self.opts)
        }
        /// Returns the pinned view of `after`.
        #[allow(clippy::unnecessary_unwrap)]
        pub fn after(&self,) -> ::core::option::Option< & ::core::primitive::str> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            if ::core::option::Option::is_some(&self.after) {
                ::core::option::Option::Some(
                    < ::packvec::Utf8Bytes> ::as_str(
                        ::core::option::Option::unwrap(::core::option::Option::as_ref(&self.after))
                    )
                )
            } else { ::core::option::Option::None }
        }
        /// Returns `after` as an `Option` of a mutable reference.
        pub const fn after_mut(&mut self,) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.after)
        }
        /// Returns `after` as an `Option` of a reference.
        pub const fn after_ref(&self,) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_ref(&self.after)
        }
        /// Returns `after` as an `Option` of a mutable reference.
        pub const fn after_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.after)
        }
        /// Returns `after` by value, consuming `self`.
        pub fn into_after(self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            self.after
        }
        /// Sets `after`.
        pub fn set_after(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `after` and returns `self`.
        #[must_use]
        pub fn with_after(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `after`.
        pub fn clear_after(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = ::core::option::Option::None;
            self
        }
        /// Updates `after` in place with `f`.
        pub fn update_after(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.after);
            self
        }
        /// Sets `after` to `value` (or `None` to clear it).
        pub fn maybe_set_after(
            &mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = __vitrina_value;
            self
        }
        /// Sets `after` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_after(
            mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = __vitrina_value;
            self
        }
        /// Clears `after` and returns `self`.
        #[must_use]
        pub fn without_after(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = ::core::option::Option::None;
            self
        }
        /// Takes `after` out, leaving its default value.
        pub fn take_after(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.after)
        }
    }
    #[automatically_derived]
    impl ::core::default::Default for Query {
        fn default() -> Self { Self::new() }
    }
    impl ::vitrina::Viewable for Query {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Query {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Query {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Query {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Query {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Query {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
