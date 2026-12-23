/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter this schema reads as `T!`, and that this tree does
/// not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }` in
/// this crate, or in the crate that defines `MyType`.
pub enum Scope {}
impl ::vitrina::Nullness<self::Scope> for self::app::User {
    type NonNull = Self;
}
impl ::vitrina::Nullness<self::Scope> for self::app::Repo {
    type NonNull = Self;
}
pub mod app {
    /// Someone.
    #[derive(Debug, Clone)]
    pub struct User {
        name: ::packvec::Utf8Bytes,
    }
    impl User {
        /// Creates a new `User`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(name: ::packvec::Utf8Bytes) -> Self {
            Self { name, }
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
        pub fn take_name(&mut self,) -> ::packvec::Utf8Bytes { ::core::mem::take(&mut self.name) }
    }
    impl ::vitrina::Viewable for User {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for User {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for User {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for User {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for User {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for User {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Repo {
        url: ::packvec::Utf8Bytes,
        /// What was found last, which can be a repository again.
        last: ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > ,
    }
    impl Repo {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_url: ::packvec::Utf8Bytes) -> Self {
            Self { url: __vitrina_url, last: ::core::option::Option::None, }
        }
        /// Creates a new `Repo`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(url: ::packvec::Utf8Bytes) -> Self {
            Self::__vitrina_ctor_0(url)
        }
        /// Returns the pinned view of `url`.
        pub fn url(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.url)
        }
        /// Returns a mutable reference to `url`.
        pub const fn url_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.url
        }
        /// Returns a reference to `url`.
        pub const fn url_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.url
        }
        /// Returns a mutable reference to `url`.
        pub const fn url_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.url
        }
        /// Returns `url` by value, consuming `self`.
        pub fn into_url(self,) -> ::packvec::Utf8Bytes {
            self.url
        }
        /// Sets `url`.
        pub fn set_url(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.url = __vitrina_value;
            self
        }
        /// Sets `url` and returns `self`.
        #[must_use]
        pub fn with_url(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.url = __vitrina_value;
            self
        }
        /// Clears `url`.
        pub fn clear_url(&mut self,) -> &mut Self {
            self.url = ::core::default::Default::default();
            self
        }
        /// Updates `url` in place with `f`.
        pub fn update_url(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.url);
            self
        }
        /// Clears `url` and returns `self`.
        #[must_use]
        pub fn without_url(mut self,) -> Self {
            self.url = ::core::default::Default::default();
            self
        }
        /// Takes `url` out, leaving its default value.
        pub fn take_url(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.url)
        }
        /// What was found last, which can be a repository again.
        ///
        /// Returns the view of `last`.
        pub const fn last(&self,) -> ::vitrina::View<'_, ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > > {
            << ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > as ::vitrina::ConstViewable> ::Viewer> ::view(
                & < ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > as ::vitrina::ConstViewable> ::VIEWER,
                &self.last
            )
        }
        /// What was found last, which can be a repository again.
        ///
        /// Returns the mutable view of `last`.
        pub const fn last_mut(&mut self,) -> ::vitrina::ViewMut<'_, ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > > {
            << ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > as ::vitrina::ConstViewableMut> ::ViewerMut> ::view_mut(
                & < ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > as ::vitrina::ConstViewableMut> ::VIEWER_MUT,
                &mut self.last
            )
        }
        /// What was found last, which can be a repository again.
        ///
        /// Returns `last` as an `Option` of a reference.
        pub const fn last_ref(
            &self,
        ) -> ::core::option::Option< & ::std::boxed::Box<super::app::SearchResult> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > >();
            ::core::option::Option::as_ref(&self.last)
        }
        /// What was found last, which can be a repository again.
        ///
        /// Returns `last` as an `Option` of a mutable reference.
        pub const fn last_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::std::boxed::Box<super::app::SearchResult> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > >();
            ::core::option::Option::as_mut(&mut self.last)
        }
        /// What was found last, which can be a repository again.
        ///
        /// Returns `last` by value, consuming `self`.
        pub fn into_last(
            self,
        ) -> ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > {
            self.last
        }
        /// What was found last, which can be a repository again.
        ///
        /// Sets `last`.
        pub fn set_last(
            &mut self,
            __vitrina_value: ::std::boxed::Box<super::app::SearchResult>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > >();
            self.last = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// What was found last, which can be a repository again.
        ///
        /// Sets `last` and returns `self`.
        #[must_use]
        pub fn with_last(
            mut self,
            __vitrina_value: ::std::boxed::Box<super::app::SearchResult>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > >();
            self.last = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// What was found last, which can be a repository again.
        ///
        /// Clears `last`.
        pub fn clear_last(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > >();
            self.last = ::core::option::Option::None;
            self
        }
        /// What was found last, which can be a repository again.
        ///
        /// Updates `last` in place with `f`.
        pub fn update_last(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.last);
            self
        }
        /// What was found last, which can be a repository again.
        ///
        /// Sets `last` to `value` (or `None` to clear it).
        pub fn maybe_set_last(
            &mut self,
            __vitrina_value: ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > >();
            self.last = __vitrina_value;
            self
        }
        /// What was found last, which can be a repository again.
        ///
        /// Sets `last` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_last(
            mut self,
            __vitrina_value: ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > >();
            self.last = __vitrina_value;
            self
        }
        /// What was found last, which can be a repository again.
        ///
        /// Clears `last` and returns `self`.
        #[must_use]
        pub fn without_last(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > >();
            self.last = ::core::option::Option::None;
            self
        }
        /// What was found last, which can be a repository again.
        ///
        /// Takes `last` out, leaving its default value.
        pub fn take_last(
            &mut self,
        ) -> ::core::option::Option< ::std::boxed::Box<super::app::SearchResult> > {
            ::core::mem::take(&mut self.last)
        }
    }
    impl ::vitrina::Viewable for Repo {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Repo {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Repo {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Repo {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Repo {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Repo {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Comment {
        text: ::packvec::Utf8Bytes,
        on: ::std::vec::Vec<super::app::SearchResult> ,
    }
    impl Comment {
        /// Creates a new `Comment`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            text: ::packvec::Utf8Bytes,
            on: ::std::vec::Vec<super::app::SearchResult>
        ) -> Self {
            Self { text, on, }
        }
        /// Returns the pinned view of `text`.
        pub fn text(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.text)
        }
        /// Returns a mutable reference to `text`.
        pub const fn text_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.text
        }
        /// Returns a reference to `text`.
        pub const fn text_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.text
        }
        /// Returns a mutable reference to `text`.
        pub const fn text_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.text
        }
        /// Returns `text` by value, consuming `self`.
        pub fn into_text(self,) -> ::packvec::Utf8Bytes {
            self.text
        }
        /// Sets `text`.
        pub fn set_text(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.text = __vitrina_value;
            self
        }
        /// Sets `text` and returns `self`.
        #[must_use]
        pub fn with_text(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.text = __vitrina_value;
            self
        }
        /// Clears `text`.
        pub fn clear_text(&mut self,) -> &mut Self {
            self.text = ::core::default::Default::default();
            self
        }
        /// Updates `text` in place with `f`.
        pub fn update_text(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.text);
            self
        }
        /// Clears `text` and returns `self`.
        #[must_use]
        pub fn without_text(mut self,) -> Self {
            self.text = ::core::default::Default::default();
            self
        }
        /// Takes `text` out, leaving its default value.
        pub fn take_text(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.text)
        }
        /// Returns the pinned view of `on`.
        pub const fn on(&self,) -> &[super::app::SearchResult] {
            ::std::vec::Vec::as_slice(&self.on)
        }
        /// Returns the pinned mutable view of `on`.
        pub const fn on_mut(&mut self,) -> &mut [super::app::SearchResult] {
            ::std::vec::Vec::as_mut_slice(&mut self.on)
        }
        /// Returns a reference to `on`.
        pub const fn on_ref(&self,) -> & ::std::vec::Vec<super::app::SearchResult> {
            &self.on
        }
        /// Returns a mutable reference to `on`.
        pub const fn on_ref_mut(&mut self,) -> &mut ::std::vec::Vec<super::app::SearchResult> {
            &mut self.on
        }
        /// Returns `on` by value, consuming `self`.
        pub fn into_on(self,) -> ::std::vec::Vec<super::app::SearchResult> {
            self.on
        }
        /// Sets `on`.
        pub fn set_on(
            &mut self,
            __vitrina_value: ::std::vec::Vec<super::app::SearchResult>
        ) -> &mut Self {
            self.on = __vitrina_value;
            self
        }
        /// Sets `on` and returns `self`.
        #[must_use]
        pub fn with_on(
            mut self,
            __vitrina_value: ::std::vec::Vec<super::app::SearchResult>
        ) -> Self {
            self.on = __vitrina_value;
            self
        }
        /// Clears `on`.
        pub fn clear_on(&mut self,) -> &mut Self {
            < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::truncate(
                &mut self.on,
                0
            );
            self
        }
        /// Updates `on` in place with `f`.
        pub fn update_on(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec<super::app::SearchResult>)
        ) -> &mut Self {
            __vitrina_f(&mut self.on);
            self
        }
        /// Clears `on` and returns `self`.
        #[must_use]
        pub fn without_on(mut self,) -> Self {
            < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::truncate(
                &mut self.on,
                0
            );
            self
        }
        /// Takes `on` out, leaving its default value.
        pub fn take_on(&mut self,) -> ::std::vec::Vec<super::app::SearchResult> {
            ::core::mem::take(&mut self.on)
        }
        /// Returns the number of items in `on`.
        pub fn on_len(&self,) -> ::core::primitive::usize {
            <[
                super::app::SearchResult
            ]> ::len(
                < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::as_slice(
                    &self.on
                )
            )
        }
        /// Returns whether `on` is empty.
        pub fn on_is_empty(&self,) -> ::core::primitive::bool {
            <[
                super::app::SearchResult
            ]> ::is_empty(
                < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::as_slice(
                    &self.on
                )
            )
        }
        /// Returns the item of `on` at `index`, if any.
        pub fn on_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &super::app::SearchResult> {
            <[
                super::app::SearchResult
            ]> ::get(
                < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::as_slice(
                    &self.on
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `on` at `index`, mutably, if any.
        pub fn on_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut super::app::SearchResult> {
            <[
                super::app::SearchResult
            ]> ::get_mut(
                < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.on
                ),
                __vitrina_index
            )
        }
        /// Returns whether `on` contains `value`.
        pub fn on_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec<super::app::SearchResult> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.on,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `on`.
        pub fn on_iter(&self,) -> ::core::slice::Iter<'_, super::app::SearchResult> {
            <[
                super::app::SearchResult
            ]> ::iter(
                < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::as_slice(
                    &self.on
                )
            )
        }
        /// Returns a mutable iterator over the items of `on`.
        pub fn on_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, super::app::SearchResult> {
            <[
                super::app::SearchResult
            ]> ::iter_mut(
                < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.on
                )
            )
        }
        /// Appends `value` to `on`.
        pub fn on_push(&mut self, __vitrina_value: super::app::SearchResult) -> &mut Self {
            < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::push(
                &mut self.on,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `on`.
        pub fn on_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = super::app::SearchResult>
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::extend_from(
                &mut self.on,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `on` at `index`.
        pub fn on_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: super::app::SearchResult
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::insert(
                &mut self.on,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `on` at `index`.
        pub fn on_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> super::app::SearchResult {
            < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::remove(
                &mut self.on,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `on`, if any.
        pub fn on_pop(&mut self,) -> ::core::option::Option<super::app::SearchResult> {
            < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::pop(
                &mut self.on
            )
        }
        /// Keeps only the items of `on` for which `f` returns `true`.
        pub fn on_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                &super::app::SearchResult
            ) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::retain(
                &mut self.on,
                __vitrina_f
            );
            self
        }
        /// Shortens `on` to at most `len` items.
        pub fn on_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec<super::app::SearchResult> as ::vitrina::Sequence> ::truncate(
                &mut self.on,
                __vitrina_len
            );
            self
        }
    }
    impl ::vitrina::Viewable for Comment {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Comment {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Comment {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Comment {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Comment {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Comment {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    /// What a search finds.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum SearchResult {
        User(super::app::User),
        Repo(super::app::Repo),
        Comment(super::app::Comment),
    }
    #[allow(clippy::large_enum_variant)]
    impl SearchResult {
        /// Returns whether `self` is `User`.
        pub const fn is_user(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::User(..))
        }
        /// Returns the payload of `User`, panicking on any other variant.
        pub fn unwrap_user(self,) -> super::app::User {
            match self {
                Self::User(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `User`, panicking on any other variant.
        pub const fn unwrap_user_ref(&self,) -> &super::app::User {
            match *self {
                Self::User(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `User`, panicking on any other variant.
        pub const fn unwrap_user_mut(&mut self,) -> &mut super::app::User {
            match *self {
                Self::User(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `User`, or `Err(self)` on any other variant.
        pub fn try_unwrap_user(self,) -> ::core::result::Result<super::app::User, Self> {
            match self {
                Self::User(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `User`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_user_ref(&self,) -> ::core::result::Result< &super::app::User, &Self> {
            match *self {
                Self::User(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `User`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_user_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::User, &mut Self> {
            match *self {
                Self::User(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns whether `self` is `Repo`.
        pub const fn is_repo(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Repo(..))
        }
        /// Returns the payload of `Repo`, panicking on any other variant.
        pub fn unwrap_repo(self,) -> super::app::Repo {
            match self {
                Self::Repo(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `Repo`, panicking on any other variant.
        pub const fn unwrap_repo_ref(&self,) -> &super::app::Repo {
            match *self {
                Self::Repo(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `Repo`, panicking on any other variant.
        pub const fn unwrap_repo_mut(&mut self,) -> &mut super::app::Repo {
            match *self {
                Self::Repo(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `Repo`, or `Err(self)` on any other variant.
        pub fn try_unwrap_repo(self,) -> ::core::result::Result<super::app::Repo, Self> {
            match self {
                Self::Repo(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `Repo`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_repo_ref(&self,) -> ::core::result::Result< &super::app::Repo, &Self> {
            match *self {
                Self::Repo(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `Repo`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_repo_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Repo, &mut Self> {
            match *self {
                Self::Repo(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns whether `self` is `Comment`.
        pub const fn is_comment(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Comment(..))
        }
        /// Returns the payload of `Comment`, panicking on any other variant.
        pub fn unwrap_comment(self,) -> super::app::Comment {
            match self {
                Self::Comment(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `Comment`, panicking on any other variant.
        pub const fn unwrap_comment_ref(&self,) -> &super::app::Comment {
            match *self {
                Self::Comment(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `Comment`, panicking on any other variant.
        pub const fn unwrap_comment_mut(&mut self,) -> &mut super::app::Comment {
            match *self {
                Self::Comment(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `Comment`, or `Err(self)` on any other variant.
        pub fn try_unwrap_comment(self,) -> ::core::result::Result<super::app::Comment, Self> {
            match self {
                Self::Comment(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `Comment`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_comment_ref(&self,) -> ::core::result::Result< &super::app::Comment, &Self> {
            match *self {
                Self::Comment(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `Comment`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_comment_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Comment, &mut Self> {
            match *self {
                Self::Comment(
                    ref mut __vitrina_value
                ) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        const fn __vitrina_variant_name(&self) -> &'static ::core::primitive::str {
            match *self {
                Self::User(..) => "unexpected variant `User`",
                Self::Repo(..) => "unexpected variant `Repo`",
                Self::Comment(..) => "unexpected variant `Comment`",
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for SearchResult {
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
    impl ::vitrina::ViewableMut for SearchResult {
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
    impl ::vitrina::ConstViewable for SearchResult {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for SearchResult {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for SearchResult {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for SearchResult {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum Either<A: ::vitrina::Nullness<super::Scope> , B: ::vitrina::Nullness<super::Scope> > {
        A(A::NonNull),
        B(B::NonNull),
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> , B: ::vitrina::Nullness<super::Scope> > Either<A, B> {
        /// Returns whether `self` is `A`.
        pub const fn is_a(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::A(..))
        }
        /// Returns the payload of `A`, panicking on any other variant.
        pub fn unwrap_a(self,) -> A::NonNull {
            match self {
                Self::A(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `A`, panicking on any other variant.
        pub const fn unwrap_a_ref(&self,) -> &A::NonNull {
            match *self {
                Self::A(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `A`, panicking on any other variant.
        pub const fn unwrap_a_mut(&mut self,) -> &mut A::NonNull {
            match *self {
                Self::A(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `A`, or `Err(self)` on any other variant.
        pub fn try_unwrap_a(self,) -> ::core::result::Result<A::NonNull, Self> {
            match self {
                Self::A(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `A`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_a_ref(&self,) -> ::core::result::Result< &A::NonNull, &Self> {
            match *self {
                Self::A(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `A`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_a_mut(&mut self,) -> ::core::result::Result< &mut A::NonNull, &mut Self> {
            match *self {
                Self::A(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns whether `self` is `B`.
        pub const fn is_b(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::B(..))
        }
        /// Returns the payload of `B`, panicking on any other variant.
        pub fn unwrap_b(self,) -> B::NonNull {
            match self {
                Self::B(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `B`, panicking on any other variant.
        pub const fn unwrap_b_ref(&self,) -> &B::NonNull {
            match *self {
                Self::B(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `B`, panicking on any other variant.
        pub const fn unwrap_b_mut(&mut self,) -> &mut B::NonNull {
            match *self {
                Self::B(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `B`, or `Err(self)` on any other variant.
        pub fn try_unwrap_b(self,) -> ::core::result::Result<B::NonNull, Self> {
            match self {
                Self::B(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `B`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_b_ref(&self,) -> ::core::result::Result< &B::NonNull, &Self> {
            match *self {
                Self::B(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `B`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_b_mut(&mut self,) -> ::core::result::Result< &mut B::NonNull, &mut Self> {
            match *self {
                Self::B(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        const fn __vitrina_variant_name(&self) -> &'static ::core::primitive::str {
            match *self {
                Self::A(..) => "unexpected variant `A`",
                Self::B(..) => "unexpected variant `B`",
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> , B: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Either<A, B> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> { self }
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> , B: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Either<A, B> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> { self }
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> , B: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable for Either<A, B> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> , B: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut for Either<A, B> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> , B: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable for Either<A, B> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> , B: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut for Either<A, B> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Page<T: ::vitrina::Nullness<super::Scope> > {
        first: T::NonNull,
        maybe: T,
        __phantom: ::core::marker::PhantomData<fn() -> (T, T::NonNull)> ,
    }
    impl<T: ::vitrina::Nullness<super::Scope> > Page<T> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_first: T::NonNull,
            __vitrina_maybe: T
        ) -> Self where T::NonNull: ::core::marker::Sized, T: ::core::marker::Sized {
            Self {
                first: __vitrina_first,
                maybe: __vitrina_maybe,
                __phantom: ::core::marker::PhantomData,
            }
        }
        /// Creates a new `Page`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            first: T::NonNull,
            maybe: T
        ) -> Self where T::NonNull: ::core::marker::Sized, T: ::core::marker::Sized {
            Self::__vitrina_ctor_0(first, maybe)
        }
        /// Returns a reference to `first`.
        pub const fn first(&self,) -> &T::NonNull {
            &self.first
        }
        /// Returns a mutable reference to `first`.
        pub const fn first_mut(&mut self,) -> &mut T::NonNull {
            &mut self.first
        }
        /// Returns a reference to `first`.
        pub const fn first_ref(&self,) -> &T::NonNull {
            &self.first
        }
        /// Returns a mutable reference to `first`.
        pub const fn first_ref_mut(&mut self,) -> &mut T::NonNull {
            &mut self.first
        }
        /// Returns `first` by value, consuming `self`.
        pub fn into_first(self,) -> T::NonNull
        where
            T::NonNull: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.first
        }
        /// Sets `first`.
        pub fn set_first(
            &mut self,
            __vitrina_value: T::NonNull
        ) -> &mut Self where T::NonNull: ::core::marker::Sized {
            self.first = __vitrina_value;
            self
        }
        /// Sets `first` and returns `self`.
        #[must_use]
        pub fn with_first(
            mut self,
            __vitrina_value: T::NonNull
        ) -> Self where T::NonNull: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.first = __vitrina_value;
            self
        }
        /// Clears `first`.
        pub fn clear_first(&mut self,) -> &mut Self where T::NonNull: ::core::default::Default {
            self.first = ::core::default::Default::default();
            self
        }
        /// Updates `first` in place with `f`.
        pub fn update_first(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut T::NonNull)
        ) -> &mut Self {
            __vitrina_f(&mut self.first);
            self
        }
        /// Clears `first` and returns `self`.
        #[must_use]
        pub fn without_first(mut self,) -> Self
        where
            T::NonNull: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.first = ::core::default::Default::default();
            self
        }
        /// Takes `first` out, leaving its default value.
        pub fn take_first(&mut self,) -> T::NonNull where T::NonNull: ::core::default::Default {
            ::core::mem::take(&mut self.first)
        }
        /// Returns a reference to `maybe`.
        pub const fn maybe(&self,) -> &T {
            &self.maybe
        }
        /// Returns a mutable reference to `maybe`.
        pub const fn maybe_mut(&mut self,) -> &mut T {
            &mut self.maybe
        }
        /// Returns a reference to `maybe`.
        pub const fn maybe_ref(&self,) -> &T {
            &self.maybe
        }
        /// Returns a mutable reference to `maybe`.
        pub const fn maybe_ref_mut(&mut self,) -> &mut T {
            &mut self.maybe
        }
        /// Returns `maybe` by value, consuming `self`.
        pub fn into_maybe(self,) -> T where T: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.maybe
        }
        /// Sets `maybe`.
        pub fn set_maybe(
            &mut self,
            __vitrina_value: T
        ) -> &mut Self where T: ::core::marker::Sized {
            self.maybe = __vitrina_value;
            self
        }
        /// Sets `maybe` and returns `self`.
        #[must_use]
        pub fn with_maybe(mut self, __vitrina_value: T) -> Self
        where
            T: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.maybe = __vitrina_value;
            self
        }
        /// Clears `maybe`.
        pub fn clear_maybe(&mut self,) -> &mut Self where T: ::core::default::Default {
            self.maybe = ::core::default::Default::default();
            self
        }
        /// Updates `maybe` in place with `f`.
        pub fn update_maybe(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut T)) -> &mut Self {
            __vitrina_f(&mut self.maybe);
            self
        }
        /// Clears `maybe` and returns `self`.
        #[must_use]
        pub fn without_maybe(mut self,) -> Self
        where
            T: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.maybe = ::core::default::Default::default();
            self
        }
        /// Takes `maybe` out, leaving its default value.
        pub fn take_maybe(&mut self,) -> T where T: ::core::default::Default {
            ::core::mem::take(&mut self.maybe)
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Page<T> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Page<T> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable for Page<T> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut for Page<T> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable
    for Page<T> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut
    for Page<T> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum Edge<A: ::vitrina::Nullness<super::Scope> > {
        A(A::NonNull),
        PageA(super::app::Page<A>),
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> > Edge<A> {
        /// Returns whether `self` is `A`.
        pub const fn is_a(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::A(..))
        }
        /// Returns the payload of `A`, panicking on any other variant.
        pub fn unwrap_a(self,) -> A::NonNull {
            match self {
                Self::A(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `A`, panicking on any other variant.
        pub const fn unwrap_a_ref(&self,) -> &A::NonNull {
            match *self {
                Self::A(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `A`, panicking on any other variant.
        pub const fn unwrap_a_mut(&mut self,) -> &mut A::NonNull {
            match *self {
                Self::A(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `A`, or `Err(self)` on any other variant.
        pub fn try_unwrap_a(self,) -> ::core::result::Result<A::NonNull, Self> {
            match self {
                Self::A(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `A`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_a_ref(&self,) -> ::core::result::Result< &A::NonNull, &Self> {
            match *self {
                Self::A(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `A`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_a_mut(&mut self,) -> ::core::result::Result< &mut A::NonNull, &mut Self> {
            match *self {
                Self::A(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns whether `self` is `PageA`.
        pub const fn is_page_a(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::PageA(..))
        }
        /// Returns the payload of `PageA`, panicking on any other variant.
        pub fn unwrap_page_a(self,) -> super::app::Page<A> {
            match self {
                Self::PageA(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `PageA`, panicking on any other variant.
        pub const fn unwrap_page_a_ref(&self,) -> &super::app::Page<A> {
            match *self {
                Self::PageA(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `PageA`, panicking on any other variant.
        pub const fn unwrap_page_a_mut(&mut self,) -> &mut super::app::Page<A> {
            match *self {
                Self::PageA(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `PageA`, or `Err(self)` on any other variant.
        pub fn try_unwrap_page_a(self,) -> ::core::result::Result<super::app::Page<A> , Self> {
            match self {
                Self::PageA(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `PageA`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_page_a_ref(&self,) -> ::core::result::Result< &super::app::Page<A> , &Self> {
            match *self {
                Self::PageA(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `PageA`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_page_a_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Page<A> , &mut Self> {
            match *self {
                Self::PageA(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        const fn __vitrina_variant_name(&self) -> &'static ::core::primitive::str {
            match *self {
                Self::A(..) => "unexpected variant `A`",
                Self::PageA(..) => "unexpected variant `PageA`",
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Edge<A> {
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
    impl<A: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Edge<A> {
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
    impl<A: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable for Edge<A> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut for Edge<A> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable
    for Edge<A> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl<A: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut
    for Edge<A> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Shelf {
        hit: ::core::option::Option<super::app::SearchResult> ,
        pair: super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> > ,
        edge: ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > ,
    }
    impl Shelf {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_pair: super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> >
        ) -> Self {
            Self {
                hit: ::core::option::Option::None,
                pair: __vitrina_pair,
                edge: ::core::option::Option::None,
            }
        }
        /// Creates a new `Shelf`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            pair: super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> >
        ) -> Self {
            Self::__vitrina_ctor_0(pair)
        }
        /// Returns `hit` as an `Option` of a reference.
        pub const fn hit(&self,) -> ::core::option::Option< &super::app::SearchResult> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::SearchResult> >();
            ::core::option::Option::as_ref(&self.hit)
        }
        /// Returns `hit` as an `Option` of a mutable reference.
        pub const fn hit_mut(&mut self,) -> ::core::option::Option< &mut super::app::SearchResult> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::SearchResult> >();
            ::core::option::Option::as_mut(&mut self.hit)
        }
        /// Returns `hit` as an `Option` of a reference.
        pub const fn hit_ref(&self,) -> ::core::option::Option< &super::app::SearchResult> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::SearchResult> >();
            ::core::option::Option::as_ref(&self.hit)
        }
        /// Returns `hit` as an `Option` of a mutable reference.
        pub const fn hit_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::SearchResult> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::SearchResult> >();
            ::core::option::Option::as_mut(&mut self.hit)
        }
        /// Returns `hit` by value, consuming `self`.
        pub fn into_hit(self,) -> ::core::option::Option<super::app::SearchResult> {
            self.hit
        }
        /// Sets `hit`.
        pub fn set_hit(&mut self, __vitrina_value: super::app::SearchResult) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::SearchResult> >();
            self.hit = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `hit` and returns `self`.
        #[must_use]
        pub fn with_hit(mut self, __vitrina_value: super::app::SearchResult) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::SearchResult> >();
            self.hit = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `hit`.
        pub fn clear_hit(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::SearchResult> >();
            self.hit = ::core::option::Option::None;
            self
        }
        /// Updates `hit` in place with `f`.
        pub fn update_hit(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option<super::app::SearchResult>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.hit);
            self
        }
        /// Sets `hit` to `value` (or `None` to clear it).
        pub fn maybe_set_hit(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::SearchResult>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::SearchResult> >();
            self.hit = __vitrina_value;
            self
        }
        /// Sets `hit` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_hit(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::SearchResult>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::SearchResult> >();
            self.hit = __vitrina_value;
            self
        }
        /// Clears `hit` and returns `self`.
        #[must_use]
        pub fn without_hit(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::SearchResult> >();
            self.hit = ::core::option::Option::None;
            self
        }
        /// Takes `hit` out, leaving its default value.
        pub fn take_hit(&mut self,) -> ::core::option::Option<super::app::SearchResult> {
            ::core::mem::take(&mut self.hit)
        }
        /// Returns a reference to `pair`.
        pub const fn pair(&self,) -> &super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> > {
            &self.pair
        }
        /// Returns a mutable reference to `pair`.
        pub const fn pair_mut(
            &mut self,
        ) -> &mut super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> > {
            &mut self.pair
        }
        /// Returns a reference to `pair`.
        pub const fn pair_ref(
            &self,
        ) -> &super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> > {
            &self.pair
        }
        /// Returns a mutable reference to `pair`.
        pub const fn pair_ref_mut(
            &mut self,
        ) -> &mut super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> > {
            &mut self.pair
        }
        /// Returns `pair` by value, consuming `self`.
        pub fn into_pair(self,) -> super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> > {
            self.pair
        }
        /// Sets `pair`.
        pub fn set_pair(
            &mut self,
            __vitrina_value: super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> >
        ) -> &mut Self {
            self.pair = __vitrina_value;
            self
        }
        /// Sets `pair` and returns `self`.
        #[must_use]
        pub fn with_pair(
            mut self,
            __vitrina_value: super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> >
        ) -> Self {
            self.pair = __vitrina_value;
            self
        }
        /// Updates `pair` in place with `f`.
        pub fn update_pair(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Either< ::core::option::Option<super::app::User> , ::core::option::Option<super::app::Repo> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.pair);
            self
        }
        /// Returns `edge` as an `Option` of a reference.
        pub const fn edge(
            &self,
        ) -> ::core::option::Option< &super::app::Edge< ::core::option::Option<super::app::User> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > >();
            ::core::option::Option::as_ref(&self.edge)
        }
        /// Returns `edge` as an `Option` of a mutable reference.
        pub const fn edge_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::Edge< ::core::option::Option<super::app::User> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > >();
            ::core::option::Option::as_mut(&mut self.edge)
        }
        /// Returns `edge` as an `Option` of a reference.
        pub const fn edge_ref(
            &self,
        ) -> ::core::option::Option< &super::app::Edge< ::core::option::Option<super::app::User> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > >();
            ::core::option::Option::as_ref(&self.edge)
        }
        /// Returns `edge` as an `Option` of a mutable reference.
        pub const fn edge_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::Edge< ::core::option::Option<super::app::User> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > >();
            ::core::option::Option::as_mut(&mut self.edge)
        }
        /// Returns `edge` by value, consuming `self`.
        pub fn into_edge(
            self,
        ) -> ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > {
            self.edge
        }
        /// Sets `edge`.
        pub fn set_edge(
            &mut self,
            __vitrina_value: super::app::Edge< ::core::option::Option<super::app::User> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > >();
            self.edge = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `edge` and returns `self`.
        #[must_use]
        pub fn with_edge(
            mut self,
            __vitrina_value: super::app::Edge< ::core::option::Option<super::app::User> >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > >();
            self.edge = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `edge`.
        pub fn clear_edge(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > >();
            self.edge = ::core::option::Option::None;
            self
        }
        /// Updates `edge` in place with `f`.
        pub fn update_edge(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.edge);
            self
        }
        /// Sets `edge` to `value` (or `None` to clear it).
        pub fn maybe_set_edge(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > >();
            self.edge = __vitrina_value;
            self
        }
        /// Sets `edge` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_edge(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > >();
            self.edge = __vitrina_value;
            self
        }
        /// Clears `edge` and returns `self`.
        #[must_use]
        pub fn without_edge(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > >();
            self.edge = ::core::option::Option::None;
            self
        }
        /// Takes `edge` out, leaving its default value.
        pub fn take_edge(
            &mut self,
        ) -> ::core::option::Option<super::app::Edge< ::core::option::Option<super::app::User> > > {
            ::core::mem::take(&mut self.edge)
        }
    }
    impl ::vitrina::Viewable for Shelf {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Shelf {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Shelf {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Shelf {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Shelf {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Shelf {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
