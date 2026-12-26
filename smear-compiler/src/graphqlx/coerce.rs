//! Coercion: the phase after instantiation, which makes the model's values of the values lowering
//! read, each by the type expected where it stands.
//!
//! It reads no document: it reads the trees lowering answered, the rows written so far, through
//! the builder, and the sources' texts, and it is the one writer of the model's values. Its
//! built-ins are found once, each by its name in its package's root module and never by a spelling
//! a program writes: `core`'s `NonZero`, `TypeRef`, `@oneOf`, `@set` and `@map`, and `alloc`'s
//! `string`, `id` and `bytes`; a primitive is told by its definition, which `core` materialises.
//!
//! # The walk
//!
//! A value is appended when the model's walk reaches it, and never before, so a value's id is its
//! place in that walk: each definition in id order, its applications, every contribution's in
//! order, then each of its direct members in id order, right after each its arguments; a member's
//! default, then its applications; and last the schema's applications. Within a value, a value
//! comes before what it holds, a list before its elements, left to right. An application's
//! arguments are appended all at once, in the order of its directive's arguments.
//!
//! # What a value becomes
//!
//! Each node of a tree is coerced against the type expected where it stands, a member's type for
//! its default and an argument's for its value, with an explicit stack: one row for each node, at
//! the node, typed with that type, its `!` included. In this order:
//!
//! 1. A node whose type can take no value is kept as written, a `Literal`, and nothing is said: a
//!    type that still names a type parameter, inside a generic definition or under an application
//!    with no complete type arguments, which only an instantiation can check, but for a `null`
//!    none takes, as a section below says; the unresolved type, an object type, an interface or a
//!    union, but in an output field's default, as a section below says; a directive; `NonZero` of
//!    what is no nullable integer primitive at least one bit wide; and a collection of another
//!    count of type arguments than its collection has, or one its own package makes both a set and
//!    a map. The type is another rule's or phase's to refuse, and that is asked before `null` is.
//! 2. `null` is `null` where its type is nullable, and does not fit where it is not.
//! 3. By the type, without its `!`: a list takes a list, each element coerced against its
//!    element, and any other node is a lone value, which stands for the one-element list that
//!    holds it, a list for each level of list the type has more than the node, or than the type
//!    written before it, each level one row at the node; a set, a scalar its own package makes one,
//!    an extern one among them, a set literal, each element coerced against the type's one
//!    argument, and a map a map literal, each key coerced against the type's first argument and
//!    each value against its second, a key or an element non-null there however it is written;
//!    `bool` a boolean; `char` a `char` literal (or, under `Options::char_from_string`, a
//!    one-character string); an integer primitive an integer in its width's range, read at any
//!    length (a suffixed integer matching that exact width and signedness alone); `f32` and `f64` a
//!    float of no other suffix, or an unsuffixed integer, whose value, the literal rounded once to
//!    that type, is finite, an `f32` kept widened to an `f64`, which is exact; `string` a string,
//!    cooked; `id` a string, or an unsuffixed integer in `i32`'s range, kept an integer; `bytes` a
//!    string, its UTF-8 encoding,
//!    or a list of unsuffixed or `u8`-suffixed integers from 0 to 255, one value of its bytes
//!    either way; `NonZero` of an integer primitive an integer of that width (unsuffixed or
//!    suffixed with that primitive) in that primitive's range that is not zero; an enum a path
//!    that names one of its values; `core`'s `TypeRef` a path that names a definition, and an
//!    input object an object literal, each read as below. Any other scalar takes any literal, kept
//!    as written, a set or a map literal among them. A collection given any other literal but
//!    `null`, and a set or a map literal given to what is no collection of its shape, does not fit,
//!    with `collection-literal`, but for an extern collection, one its own package binds with
//!    `core`'s `@extern`, under `Options::extern_collections_as_written`: it keeps any literal
//!    that is no collection literal and not `null` as written, a `Literal`.
//!
//! A set literal that holds one element twice, and a map literal that holds one key twice, is
//! `collection-literal`, where it is written, at the later occurrence, with a label at the first;
//! it keeps every element and every entry. Two are one when their coerced values are: a boolean
//! by its value; an integer by its sign and its magnitude, `-0` being `0`; a float by the bits of
//! its value in its type, `-0.0` being `0.0`, so that an `f32` is told by its literal rounded once
//! to `f32` and never by its `f64` rounded again; a string by its cooked text; an `id` by its
//! identifier, an integer's being its decimal digits, so that `"4"` and `4` are one; a byte string
//! by its bytes; an enum value by its member. What has no value of its own, a custom scalar's
//! literal, a list, a set, a map, an input object, and what did not fit, is compared with nothing,
//! and so are a map's values. Each identity is rendered once, and the duplicates are found by the
//! shared kernel. A copy compares nothing: its default was judged where it is written.
//!
//! An enum value's name is looked up among the values of the enum expected, every enum's values
//! being kept by the enum and the name, the first of each name. A bare name is looked up there
//! and nothing else, no scope and no parameter. A qualified one's segments but the last are
//! resolved once, as a type, in the module and the source the value is written in, the generic
//! parameter its first segment names, if any, in scope: they must name the enum expected, through
//! any path or alias, and another enum, a parameter, `NonZero` or a module does not fit. A prefix
//! the resolver refuses is the resolver's to report, at the path, whoever asks first; the value is
//! then unresolved, and nothing more is said. A name that is none of the enum's values does not
//! fit, and its help names the nearest of them, under the analysis's one near-miss budget.
//!
//! A `TypeRef` value's whole path is resolved once, as a type, as a field's type is, in the module
//! and the source the value is written in, the generic parameter its first segment names, if any,
//! in scope; the answer is kept with the path. A definition of any kind is a type value, a generic
//! one named bare; a type parameter, an alias such as `NonZeroU32`, which names an instantiation,
//! and a module do not fit. A path the resolver refuses is the resolver's to report, GraphQL's
//! `undefined-type` for one segment with no root, whoever asks first; the value is then
//! unresolved, and nothing more is said.
//!
//! One path can be read both ways, as the default of a generic input object instantiated with an
//! enum and with `TypeRef` is: a prefix, and a whole path. The path keeps where and why the first
//! of its two readings to fail failed, and the other reading's failure at that place for that
//! reason, whatever it wanted there, is not reported again: `Missing::RED` read both ways is one
//! `unresolved-path`, at `Missing`, which the prefix wants as a type and the whole path as a
//! module. A path past `Limits::max_path_segments` both ways is one `resource-limit` too, over the
//! segments the first reading read, its place in the key being its first segment. A failure at
//! another place, or for another reason, is reported as any other.
//!
//! An object literal against an input object is read once and kept, by the literal and the input
//! object: a field whose name is the name of one of the input object's fields, the first of that
//! name, sets that field; the fields it sets are sorted by the field, one written twice kept twice
//! in written order; and how many fields it writes is kept, unknown ones counted. Its row is an
//! `Object`, whose entries are the fields it sets in the input object's order, each named where its
//! name is written, its value coerced against the field's type as written. Where it is written, a
//! field the input object does not declare is `undefined-input-object-field`, at its name, with the
//! nearest of the input object's fields in its help, and is not kept: its value is no row. A
//! required field, one written non-null with no default, given `null` is
//! `missing-required-input-object-field`, at the `null`, its value one unresolved row; one the
//! literal leaves out is the same code, at the literal, with a label at the field. A later field of
//! a name an earlier one has is never asked for, since no literal can set it. An input object its
//! own package applies `core`'s `@oneOf` to, in its definition or in an extension of its own,
//! takes a literal of exactly one field, unknown ones counted, whose value is not `null`: another
//! literal is refused with the site's code, at the literal, or at the `null`, which is one
//! unresolved row, and is an `Object` all the same, its fields coerced. A field the literal leaves
//! out that has a default is an entry with no name, a copy of the default, where the field stands
//! in the input object's order, but for a OneOf input object, whose fields left out are never
//! filled; a field neither set, defaulted nor required is absent. Where the literal is written, its
//! required fields left out are reported before any default is filled.
//!
//! A node that does not fit is one row, unresolved, typed with its type, and is not descended: an
//! element of a list does not fit on its own, and the list keeps the others. It is reported where
//! it is written, with GraphQL's code for a default or for a directive's argument that does not
//! fit, but for a number out of range of any width but an unsuffixed 32-bit signed one, or out of
//! `f32`'s (or a suffixed `f64`'s), which is `width-overflow`, and a zero where `NonZero` is
//! expected, which is `nonzero-zero`. A
//! required argument, one written non-null with no default, given `null` is
//! `missing-required-directive-argument`, at its name, once. A path whose root lowering does not
//! know was reported there, and does not fit silently. A row made of a written path keeps its
//! path, whatever it becomes.
//!
//! What is read of a literal is read once and kept outside the tree, in a row the node's one slot
//! indexes: its text; a string's cooked text; an integer's count of significant digits, its
//! magnitude once its digits could fit the width asked, and its row; a float's verdict and its row
//! for each of `f64` and `f32`, whose values differ; a literal's row; a path's segments, what its
//! prefix names, and what the whole of it names as a type. A byte string, which only a `bytes`
//! value reads, is kept in a table of its own, by node. An object literal's fields are kept by the
//! literal and the input object.
//!
//! A node's text is a run of its tree's spelling, the text of the tree's root, which the model's
//! text arena keeps once, the first time a text of any node of the tree is kept, each sequence of
//! it that is not UTF-8 replaced by one U+FFFD: a node is written inside its root, so however
//! many nodes of a tree are kept as written, under whatever types, applications and
//! instantiations, the texts the model keeps are bounded by the source written.
//!
//! # An output field's default, and a definition's own
//!
//! An output field's default is coerced as any other value is, but it leans on types' defaults, and
//! so does the default a scalar, an enum or an interface writes of its own, against the
//! definition's own type, non-null: in one, at any depth, an object literal may be of an object
//! type as of an input object, and a field it leaves out is the field's own default, or else its
//! type's. So the literal's row holds the fields it writes, and no copy of another; no field of it
//! is required; and a `null` its field does not take is refused with the site's code. A OneOf input
//! object keeps its own rule there. Each field left out must have a default: otherwise the literal
//! is `missing-default`, once, labelled at the first such field, in the definition's order. Whether
//! a type has a default is the `defaults` module's to say, once the walk has ended, and so is what
//! [`Ty::has_default`] answers, after every type of the model is made. A default whose type names
//! type parameters is judged at each instantiation, as any other is.
//!
//! There, and nowhere else, an interface takes a value: an object type that implements it. `Impl`
//! names the type for its own default, which it must have, its type parameters filled by theirs;
//! `Impl { … }` writes its fields; and `Impl(…)` its value. Each is a `Variant`, and what is
//! written in it its one value. A type a path names so is written at the path, as the `forms`
//! module says. A member's name stands so for its own default where a union is expected.
//!
//! Anywhere else, in an argument, an input field's default or a constant, nothing reads a type's
//! default to fill what a literal leaves out.
//!
//! [`Ty::has_default`]: crate::graphqlx::Ty::has_default
//!
//! # A union's value
//!
//! A value of a union is a value of one of its members: a `Variant`, of the member as the union
//! writes it, over the value read against that member. A union among a union's members is a
//! `Variant` in a `Variant`. The member is the type written before the value, or the one the
//! `choice` module finds for the node, once for the node, the union and the instantiation: the
//! count, the copy, the constants' values and what a default needs all read that one answer. More
//! than one that fits is `ambiguous-union-value`, at the value, with how to write each, and none is
//! refused with the site's code, the members in its help. No lone value stands for a list there.
//!
//! The rows of one written value past its first are paid as a lone value's lists are: a step and a
//! value each. A union that is on a cycle, that has no member or that holds such a union takes no
//! value, and neither does one in a place it may not stand in: a rule refuses each where it is
//! written, and the value is kept as it is written there.
//!
//! # A type written before a value
//!
//! `T(…)` and `T { … }` say which type the value is of, and compute nothing: the type written must
//! be the one expected, an alias read as what it expands to, but for an interface's value above and
//! a union's, whose member it says.
//! Any other does not fit, with the site's code. A typed form is no row of its own: the value
//! inside is, where the whole form stands, and where the author wrote it there it keeps the type. A
//! head that names a constant or a module does not fit; one that names nothing is the resolver's to
//! report, once, where it is first made or when the walk ends, with how two elements of a list are
//! written. Where no value is taken nothing is said: a rule refuses the type.
//!
//! A head may name the type parameters in scope where it is written, so its tree reads differently
//! at each instantiation of the definition it stands in, whatever its own type: the `reading`
//! module keeps the two together. Such a value is kept as it is written there, recorded, and judged
//! at each instantiation.
//!
//! # An application's arguments
//!
//! Before the walk, each directive's arguments that an application leaving them out does something
//! about are listed once, in member order: one with a default, with its default's tree; and one
//! required, written non-null with no default. A later argument of a name an earlier one has is not
//! listed, since no application can write it. An application merges its written arguments, which
//! lowering kept in its directive's order, with that list, by the argument each sets. A written
//! argument is coerced as written, and a required one given `null` is
//! `missing-required-directive-argument`, at its name, and nothing more. A listed argument left
//! out takes a copy of its default: the default's tree coerced again against the argument's type,
//! silently, each row not written and located at the node it copies, what was read of the literal
//! shared; a node that does not fit is unresolved, and the default's own diagnostic, where it is
//! written, says why once. A required one left out is `missing-required-directive-argument`, at the
//! application's path, with a label at the argument. An argument neither written, defaulted nor
//! required is absent.
//!
//! # Under type arguments
//!
//! An application whose type is its directive's instantiation, with its complete type arguments,
//! reads each argument's type under them: a type that names the directive's parameters is rebuilt
//! with the application's type arguments in their place, through the type services' rebuild, and
//! one written closed is the type as written. A rebuild is remembered by the written type and the
//! instantiation's nullable form, what stopped it included, so both nullnesses and every
//! application of one instantiation share it. "Required" is read there: non-null under the
//! arguments, with no default. An argument written as a bare nullable type parameter of its
//! directive, with no default, may be required: left out of an application with complete type
//! arguments, it is required where its type under them is non-null, `@d<Int!>` and not `@d<Int>`.
//! Under an application inside a generic definition, a type that names that definition's
//! parameters is still open, and its value a `Literal`, but for a `null` no instantiation takes,
//! as a section below says. An application with no complete type arguments is read as written.
//!
//! An object literal against an instantiation of a generic input object, `In<i32>`, reads each
//! field's type under that type's arguments, in both modes and in the count alike: a field it sets,
//! a default it leaves out, and its required fields, a field written as a bare nullable type
//! parameter of its input object with no default required where its type under them is non-null,
//! a step each time a written literal leaves it out. A field is found by its definition and its
//! name, whatever the arguments.
//!
//! A type that cannot be built under the arguments, past `Limits::max_generic_depth` or
//! `Limits::max_instantiations`, or whose rebuild is past `Limits::max_value_steps`, makes a
//! written value one unresolved row, typed with the type the argument is written with, with
//! `resource-limit` at it; an application that leaves such an argument out is starved, and
//! `resource-limit` names the limit.
//!
//! A copy made against a type a rebuild made is judged: its count pays a step for each node, and
//! judges whether the copy fits, through the classifier and the reading of literals the written
//! mode uses, with no row written: what the written mode would refuse, `null` where its type is
//! non-null, a leaf its type does not take, an object literal's unknown field, a required field it
//! leaves out, a OneOf literal of other than one field or of `null` for its one, a set or a map
//! literal that holds an element or a key twice, and a judged count it reads that does not fit. A
//! count that is not judged fits: its default was judged where it is written. The copy is made all
//! the same, silently, and who reports it is told by the written node that asked for it:
//!
//! - an application whose type arguments rebuilt the type of an argument it leaves out reports
//!   the first such copy that does not fit, in its directive's order: one `invalid-default-value`,
//!   at its path, labelled at the default;
//! - a written object literal whose type a type occurrence a supplied package writes has, in
//!   either nullness, is silent about a copy of a default that type's check records: that type's
//!   instantiation is checked where it is written, and its check reports the default there, once at
//!   each occurrence. A default a contribution the orphan rule refuses writes is recorded for no
//!   check, so the literal reports the first copy of one that does not fit, as any other literal
//!   does;
//! - any other written object literal reports the first copy of a default it leaves out that does
//!   not fit, in its input object's order: one `invalid-default-value`, at the literal, labelled
//!   at the default. So does one whose type a rebuild made, a field's or an argument's type under
//!   type arguments, and one whose type a type parameter's default filled, such as the value of a
//!   map whose value type no argument gives: no occurrence writes its type, and no check reads it.
//!
//! Which types occurrences write, and which occurrences of type aliases make, is read once, before
//! the walk: the nullable form of each closed instantiation of a generic definition that a supplied
//! package's type occurrence has, or makes, as the check at each instantiation reads them. A
//! literal asks at its first copy that does not fit of a default that check records, once. Whether
//! a rebuild made a type says only whether a copy against it is judged.
//!
//! A copy reports nothing: whether it fits reaches whoever asked for its outermost count. A
//! default whose copy would hold a copy of itself is not copied, and is judged all the same, by
//! what its count reached: one of its nodes that does not fit is reported as a copy's would be.
//!
//! # At each instantiation
//!
//! A value of a generic definition whose expected type names its type parameters stays a `Literal`,
//! but for a default made of empty lists, sets and maps alone, which is a value like any other, of
//! a type that names them; and is recorded under the definition, in the walk's order: of a type, a
//! default of one of its members, an input field's or a field argument's; and an argument of an
//! application on the definition or on one of its members, a directive's arguments among them,
//! whose type, under the application's open type arguments, names them, written or copied from its
//! directive's default. So is an argument such an application leaves out with no default, whose
//! type there is a bare nullable type parameter of the definition: whether it is required is each
//! instantiation's to say. But where that parameter is a collection's key or element, which every
//! instantiation makes non-null however it is written or filled, the argument is required in each:
//! left out, it is the application's own mistake, `missing-required-directive-argument` at its
//! path, with a label at the argument, reported once whatever uses the collection has, and recorded
//! nowhere. Nor is a value no instantiation takes recorded: it is refused at once, as the next
//! section says. Nor is anything a contribution the orphan rule refuses writes, nor an application
//! it refuses, as `rules::accepted` answers: what it writes is coerced where it is written all the
//! same, and judged at no instantiation, written or derived. Its members still shape the definition
//! every check reads, where a value is written and at each instantiation, written or derived alike:
//! an input object's fields and an enum's values are indexed from every contribution, a refused
//! extension's among them. A generic directive's own arguments' defaults are judged where its
//! applications leave them out, but for such a value, and recorded nowhere.
//!
//! Before any instantiation, the definition judges its own defaults of such a type, a directive
//! among them, each once, under its own default type arguments, as the `generic_defaults` module
//! says: a type parameter it needs that has none is `parameter-typed-default`, at the default. A
//! default read as its own definition judges it, wherever it is read, is that definition's to
//! report, and an instantiation passes over it.
//!
//! When the walk has ended, each type
//! occurrence a supplied package writes, in id order, whose type is a closed named type of a
//! definition with recorded rows, and then each application a supplied package writes, in id
//! order, whose type is a closed instantiation of its directive, asks that instantiation's
//! verdict, made once for its nullable form and kept: each recorded row in turn, a step paid
//! before it is asked, its type read under the instantiation's arguments, until one does not
//! hold: a value whose count, judged there, does not fit, or an argument left out whose type
//! there is non-null. An occurrence of a type alias asks it of each closed instantiation it makes,
//! and reports the first that fails. Each occurrence, or application, of an instantiation whose
//! verdict fails is reported once: a value with its site code, `invalid-default-value` or
//! `invalid-directive-argument-value`, labelled at the value; an argument left out
//! `missing-required-directive-argument`, labelled at the application that leaves it out and at the
//! argument. Each one a limit stopped is `resource-limit`. A value stays its definition's
//! `Literal`, and the check makes no row. A count that meets itself is judged by what it reached,
//! as an exact one is: the cycle is reported where the count meets itself, below, and a value that
//! does not fit is reported all the same.
//!
//! Then the instantiations those written ones derive, through the definitions that do not grow, are
//! checked the same way, as the `derived` module says: what a copy of a written instantiation
//! needs, its definition's members' types, `implements` entries, union members and the complete
//! types of its applications, each read under its arguments, and each instantiation of a generic
//! definition they hold that no supplied package writes, in turn, an application only an
//! instantiation reaches among them. Each occurrence, or application, of a written instantiation
//! whose own verdict holds reports the first that fails, with the code the same failure has at a
//! written instantiation, labelled at the type or the application that derives it. Each mistake has
//! one owner (W:979): a written object literal that reports its copy of a default owns that copy's
//! count and each count beneath it that does not fit; an application that reports its copy of one
//! owns each count beneath the default's, whether a copy is made or not, the default's own being
//! its omission alone; a definition that reports its own default owns each count beneath it; and
//! the check of a derived instantiation passes over a row whose value's
//! count, against the type it takes there, is owned, to its next row. A default its declaration
//! refuses, one no instantiation takes, is that declaration's alone, as the next section
//! says: a copy of it reports nothing, and so claims nothing; it makes no copy that holds it not
//! fit, and so no count beneath a claimed one holds it; and it is recorded for none, so no derived
//! instantiation judges it. A derived instantiation of a definition that grows is not checked, nor
//! what only it derives: a value written under such a type is judged where it is written.
//!
//! # A value no instantiation takes
//!
//! A value whose type names type parameters is a whole `null` that no instantiation takes when
//! every instantiation makes its type non-null: written non-null, or a nullable type parameter of
//! the walk's definition that is its collection's key or element, which every instantiation makes
//! non-null. A type parameter some instantiation could make nullable, as a map's value is, is
//! not. Such a `null` fits none of them, so none is left to judge it: the classifier refuses it as
//! `null` for a non-null type, once, where it is coerced, it is one unresolved row, typed with its
//! type, written or copied as the value is, and it is recorded for no instantiation:
//!
//! - an argument an application writes: `missing-required-directive-argument`, at its name, as
//!   above, when the argument is required, and otherwise `invalid-directive-argument-value`, at the
//!   `null`;
//! - a member's default, where it is declared, an input field's or a field argument's of a generic
//!   type, and a generic directive's argument's: `invalid-default-value`, at the `null`, whether or
//!   not anything copies it. The declaration owns every copy of it: a copy, where an application
//!   or an object literal leaves it out or at an instantiation, is judged and charged as any other,
//!   but reports nothing, makes no copy that holds it not fit, and is recorded for none;
//! - any other copy of a directive's default that an application under open type arguments leaves
//!   out: its count finds it, and the copy is `invalid-default-value`, once, at the application's
//!   path, labelled at the default, as one under closed type arguments is.
//!
//! So is a block where a custom scalar is expected, `scalar Meters<T> = const { 0 }`: the scalar
//! keeps a literal as it is written, and a block is none, whatever its type arguments are. It is
//! `invalid-operand` where it is written, once.
//!
//! Two kinds of `null` are left to the instantiations, where they keep the check the section above
//! describes: one nested in a value, in a list, a set or a map literal, or a field an object
//! literal writes; and one a field an object literal leaves out copies, wherever the literal is.
//!
//! # The count of a copy
//!
//! A copy's rows are counted before its first row is made, and the count is what is charged. A
//! default is counted the first time a copy of it is asked for, by an application that leaves its
//! argument out, by a written object literal that leaves its field out, or by another count, and
//! never before; and the count is kept by the default's tree and the type it is counted against.
//! A count goes through the same classifier and the same reading of object literals as the copy:
//! its written nodes, a lone value counted from its type's levels of list, and, for each default
//! an object literal of it leaves out, a read of that default's count. A read is a step, paid
//! before it is read, and spent whether or not the copy it was counted for is made. So is asking
//! again for a count made already, for a later copy of the same default: the asker reads the kept
//! count, a step paid before the count is used, besides the rows the copy then pays.
//!
//! A count under a type its default is not written against is judged, as above: each of its nodes
//! is a step too, paid before it is counted, and what does not fit is kept beside the count. A
//! count still meets itself by its key, the tree and the type: a tree read again under another
//! type is a count of its own.
//!
//! A count is exact, past the budget, or poisoned. A count that reads a count still being made
//! has met itself: the copy would hold a copy of itself, and the count is poisoned, with every
//! count on the way to it, and so is every count that reads a poisoned one. That read is cut: it
//! adds nothing, and nothing more is added up for a poisoned count. One that is not judged has
//! nothing to judge, and stops; a judged one goes on judging what it reaches besides, each node a
//! step as before, so whether what it reached fits is known and kept as an exact count's is: the
//! cycle is reported where the count meets itself, and never clears a value that does not fit. A
//! count whose
//! rows pass `Limits::max_value_steps`, or one of whose reads cannot be paid for, is past it, with
//! every count on the way, and is never added up further. An exact count's rows are added with
//! overflow checked, so it is exact whatever the limit; a default whose count is exact reaches no
//! default twice on one chain. Counting uses explicit stacks, a frame for each default being
//! counted. A read of what is not counted yet is put back under the frame it opens, and made when
//! that frame closes, so that one place alone uses a kept count.
//!
//! A constant is counted the same way, before the walk, in a frame of its own, and so is its value
//! where it is read at another type than its own, as the `constant` module says. While constants
//! are evaluated each frame makes its value besides, and three things differ. A stop ends the
//! nearest constant's frame and those above it, and no more. A poisoned count goes on with every
//! read it has left, so that what a constant is found to need does not turn on the order of the
//! fields. And a default met while it is counted, with a constant's frame between, is no copy of
//! itself: it is a need of that constant's, and poisons nothing.
//!
//! Who asks for a count does what it says, once it has paid for reading a count made already:
//! exact, the count is charged, all of it or none, as steps of `Limits::max_value_steps` and as
//! values of `Limits::max_values` alike, the steps asked first, and the copy is made, or, when
//! either cannot pay, the asker is starved; past the budget, the asker is starved; poisoned, one
//! step is charged, and nothing is made: the argument, or the field, is absent, and the cycle was
//! reported where its count met itself, while what its count reached is judged as a copy is. A read
//! the budget cannot pay for starves the asker too. A copy is whole or absent, and the rows a copy
//! makes are its count's, which the phase asserts when it ends. A copy's count reads its default
//! under the asker's type arguments, and what that reading reports, a path the resolver refuses or
//! a cycle of defaults, is reported as it is read, once, whatever either budget then answers: so a
//! copy a budget keeps from being made can still report its default's error.
//!
//! # A cycle of defaults
//!
//! A count that reads a count still being made has met a cycle: that default's frame and every
//! frame above it, each an input field's default that an object literal of the one below leaves
//! out. The first meeting of a count reports it, `smear::schema::input-object-default-value-cycle`,
//! with GraphQL's label and help, at the name of the field of least id among those defaults, a
//! root package's before a dependency's, once for each field, and as needing a copy of itself
//! under the type arguments a use gives it when one of those frames is judged. A later meeting of
//! the same count, which a judged count going on past its poison may make once for each read it
//! has left, poisons as before and reports nothing; and a read of a poisoned count is no meeting.
//! So a program that holds a cycle among closed types gets at least one report, and not one for
//! each cycle: once a count meets one, every count on its stack ends poisoned, and a second cycle
//! that only reads one of them is never met. No cycle is met through a OneOf's defaulted field,
//! which is never filled and which `one-of-field-has-default` refuses; in the defaults of a
//! derived instantiation of a definition that grows, which is not checked; or in a generic
//! definition no closed instantiation reaches, written or derived. A cycle met only past the
//! budget is `resource-limit`, and nothing more. The report reads the frames above the one met,
//! once for each count, each opened by a read the count paid for, and it charges nothing.
//!
//! # What bounds it
//!
//! A written row is a written literal, which `Limits::max_source_bytes` bounds. What no literal
//! writes is a step of `Limits::max_value_steps`: each list a written lone value stands for; each
//! row of a copy, its whole count charged before its first row; each read of a count while
//! counting, and each count made already that is asked for again; each default asked for that needs
//! itself; each required argument, and each required field of an object literal, found left out;
//! each field an object literal in an output field's default leaves out, each time it is read;
//! each constant; each level of list a lone value stands for in a constant's value, or in a default
//! it leaves out; each part of a constant's value, the first time it is read at another type, a
//! level of list there among them; each row but the first of a written use of a constant; each node
//! of a judged count, those of an expression or a `bytes` list among them the first time it is
//! read; each field an object literal writes, one its input object does not declare included, the
//! first time a count reads the literal against that input object; each identity of a set's element
//! or a map's key a judged count renders to search them for one held twice, a step for each 64
//! bytes of it or part, once for each literal and the type its identities are read against, and
//! each distinct one a constant's use gives a written set or map; each node a rebuild of a member's
//! type under type arguments looks at, its root included, once for each type and instantiation;
//! each argument or field that may be required left out where the type arguments are complete; each
//! pair of a closed instantiation checked, written, applied or derived, and a row recorded under
//! its definition; and, building the closure of derived instantiations, each node a rebuild of a
//! position under an instantiation's arguments looks at, once for each type and instantiation, and
//! each generic named type or list a walk of the closure puts on its stack. So is the one reading
//! that is more than linear: a decimal integer of more than 38 significant digits, the most `u128`
//! arithmetic reads whatever they spell, is converted nine digits at a time over a vector of limbs,
//! and that is charged first, an upper bound of its limb updates; one the budget cannot pay for is
//! `resource-limit` where it is written, and unresolved. A shorter one is read in `u128`
//! arithmetic, and a hexadecimal, octal or binary one in one pass, each for nothing. Past it a lone
//! value is unresolved, and `resource-limit` where it is written; an application is
//! `resource-limit` once, at its path, its written arguments still coerced, a copy made whole or
//! not at all, and the rest of its directive's list not read; and an object literal likewise, once,
//! at the literal, its written fields still coerced and no more of its defaults read. The built-in
//! library's own values are charged nothing, and neither is a copy made for an application it
//! writes, whose count reads nothing and is never stopped at the budget; a copy of one of its
//! defaults made for an application a supplied package writes is charged.
//!
//! `Limits::max_values` bounds the rows themselves, one budget over the whole analysis. Lowering
//! charged each literal a supplied package writes to it before any of its value was read, and a
//! value it could not pay for is one row here, unresolved whatever its type, none of its literals
//! read and nothing said of it. It costs no value, no rebuild and no read: it fits every type, so
//! no instantiation checks it, and no type is rebuilt for it, under an application's type arguments
//! or an object literal's. Where an application or an object literal leaves out the argument or
//! field whose default it is, it is read under no type arguments: a count, a check's among them,
//! counts it as one row that fits, with no read, its visit paying the one step a visit to any
//! default left out pays, and a copy of it is one row of the type that argument or field is written
//! with, charged as any copy is. Two kinds of row no literal writes are charged to the budget here,
//! besides their steps: each list a written lone value stands for, one value each, and each row of
//! a copy, its whole count at once. Each is charged to both budgets, all of it or none, the steps
//! asked first, and a report names the budget that could not pay; the work stops as it stops past
//! the steps, a lone value's level its one unresolved row, an application filled no further and an
//! object literal given no more of its defaults. Nothing else this phase spends a step on makes a
//! row, so the rows it makes are at most the built-in library's own, those `Limits::max_values`
//! paid for, and one for each value lowering refused.
//!
//! # The arenas
//!
//! The model addresses its names and its texts with `u32` offsets, and this phase is the last that
//! writes either: the phases after it, binding and tiers, write none, an extern holding the runs
//! this phase kept for its `lang` and `type` strings. When it ends, a spelling the name arena
//! refused, or a text arena longer than a `u32` addresses, is reported once, as `resource-limit`,
//! at the whole of the root package's package source: otherwise the model would answer a wrong
//! spelling with no diagnostic.

use core::fmt::Write as _;
use std::{
  borrow::Cow,
  boxed::Box,
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec,
  vec::Vec,
};

use crate::kernel::duplicates::Duplicates;
use smear_lexer::{
  decode_string_value_to_string,
  graphqlx::{IntSuffix, LitInt},
};
use tokora::{
  SimpleSpan,
  diagnostic::{Code, Location},
};

use super::{
  builtin::{ALLOC, CORE, DIRECTIVE, TYPE, spelled},
  code::{DiagnosticKind, schema},
  declare::Declarations,
  diagnostic::{DefName, Diagnostic, Excerpt, Message, Reporter},
  id::{
    ApplicationId, DefId, MemberId, PoolRange, SourceId, Sym, TyId, TypeExprId, ValueId, dense,
  },
  instantiate::{Door, applies, binding, own_package},
  model::{
    Applied, Bytes, Collection, ConstantUse, DefKind, Expr, IntPrimitive, Keys, LiteralKind,
    ModelBuilder, NamedTy, ObjectEntry, Origin, Primitive, Resolution, Shape, Text, TyKind,
    TypeParamRef, Written,
  },
  positions::{AliasUse, Derived, Expanded, Expansions},
  raw::{
    FloatSpelling, FloatSuffixKind, Given, IntSpelling, Radix, RawArgument, RawHead, RawKind,
    RawNode, RawPath, RawTree, RawValues, UNREAD,
  },
  resolve::{ParamName, Position, Request, Resolved, Root, Scopes, Segment, Wanted},
  rules::{Accepted, Meanings, accepted, accepts_application},
  set::ROOT,
  source::SourceMap,
  types::{Counter, Limit, Spent, Stop, Types, unions::FlatStep},
};

mod bigint;
mod choice;
mod classify;
mod constant;
mod defaults;
mod derived;
mod expr;
mod forms;
mod generic_defaults;
pub(super) mod number;
mod reading;
mod spelling;

use choice::{ChildrenCount, ChoiceKey, Choices, Collides, Disagree, NameTie, Tie, TryCount};
use classify::{
  AmbiguousUse, Ascribed, At, Class, Forbid, GivenField, ObjectClass, Under, Variant, Way,
};
use constant::{
  ConstField, ConstMismatch, ConstValKind, Constants, KeptRead, MembersCount, ReadAt,
};
use defaults::{Defaults, Leaning, LeaningObject, LeaningPath, Leaves, Missing};
use expr::{ExprState, OperandHead};
use forms::{KeptNode, Paths};
use generic_defaults::GenericDefaults;
use number::{Float, Scanned};
use reading::{Reading, TreeEnv, TreeRead};
use spelling::Growth;

/// The width an integer is read in where a float is expected: an integer longer than one of this
/// many bits is no finite float.
const FLOAT_BITS: u32 = 1024;

/// How many bytes of the identities a judged count searches for one held twice a step of
/// `Limits::max_value_steps` renders.
const RENDERED: usize = 64;

/// What the phase tells the author of an application that leaves out an argument a collection's
/// key or element makes required.
const FORCED_HELP: &str = "a set's element and a map's key are non-null however they are \
                           written: write the argument, give it a default, or do not pass the \
                           key or element to it";

/// What a value of an interface may be.
const INTERFACE_HELP: &str = "a value of an interface is an object type that implements it: \
                              `Impl` for the type's own default, `Impl { … }`, or `Impl(…)`";

/// Makes the model's values of `raw`, the values lowering read, in `builder`, whose declarations
/// are `declarations`, whose scopes are `scopes` and whose sources `sources` numbers, with the type
/// services and limits of `types`, reporting into `reporter`: each member's default and each
/// application's arguments, in the model's walk; then the checks at each instantiation; then
/// `between`, once; and last whether each type has a default. `between` is what makes the last of
/// the model's types: each is asked, whoever made it.
#[allow(
  clippy::too_many_arguments,
  reason = "each is a phase's own answer or a store the phases share"
)]
pub(crate) fn coerce(
  raw: RawValues<'_>,
  declarations: &Declarations<'_, '_>,
  scopes: &Scopes<'_>,
  sources: &SourceMap,
  types: &mut Types,
  builder: &mut ModelBuilder,
  reporter: &mut Reporter,
  between: impl FnOnce(&mut Types, &mut ModelBuilder, &mut Reporter),
) {
  let builtins = Builtins {
    non_zero: binding(declarations, builder, CORE, TYPE, b"NonZero"),
    string: binding(declarations, builder, ALLOC, TYPE, b"string"),
    id: binding(declarations, builder, ALLOC, TYPE, b"id"),
    bytes: binding(declarations, builder, ALLOC, TYPE, b"bytes"),
    type_ref: binding(declarations, builder, CORE, TYPE, b"TypeRef"),
  };
  // What satisfaction is keyed on, as instantiation keys it.
  let keys = Keys {
    map_key: binding(declarations, builder, CORE, TYPE, b"MapKey"),
    non_zero: builtins.non_zero,
    string: builtins.string,
    id: builtins.id,
  };
  let one_of_directive = binding(declarations, builder, CORE, DIRECTIVE, b"oneOf");
  let set_directive = binding(declarations, builder, CORE, DIRECTIVE, b"set");
  let map_directive = binding(declarations, builder, CORE, DIRECTIVE, b"map");
  // `core`'s `@extern`, found only when the switch is on: with it off, no application is read for
  // an extern collection.
  let extern_directive = if types.options().extern_collections_as_written() {
    binding(declarations, builder, CORE, DIRECTIVE, b"extern")
  } else {
    None
  };
  // The model's built-ins answer nothing until it is finished: `core`'s declarations do.
  let meanings = Meanings::declared(declarations, builder);
  // Every enum's values and every input object's fields, the first of each name, and an object
  // type's where an object literal may be of one: what an enum value's name, and an object
  // literal's field, is looked up by.
  let mut members: BTreeMap<(DefId, Sym), MemberId> = BTreeMap::new();
  // The input objects their own package applies `@oneOf` to, in id order.
  let mut one_of: Vec<DefId> = Vec::new();
  // The collections their own package applies both `@set` and `@map` to, in id order, by the test
  // instantiation and the collection arity rule read: each takes no value.
  let mut both: Vec<DefId> = Vec::new();
  // The extern collections, in id order, listed only under the switch
  // `Options::extern_collections_as_written`: the collections their own package applies `@extern`
  // to, but for one that applies both.
  let mut as_written: Vec<DefId> = Vec::new();
  for index in 0..builder.def_count() {
    let def = DefId::new(index);
    let kind = builder.def_kind(def);
    if kind == Some(DefKind::Scalar)
      && builder.def_collection(def).is_some()
      && let (Some(set), Some(map)) = (set_directive, map_directive)
      && let Some(own) = own_package(declarations, def)
      && applies(builder, sources, own, def, set)
      && applies(builder, sources, own, def, map)
    {
      both.push(def);
    }
    if let Some(directive) = extern_directive
      && kind == Some(DefKind::Scalar)
      && builder.def_collection(def).is_some()
      && both.last() != Some(&def)
      && let Some(own) = own_package(declarations, def)
      && applies(builder, sources, own, def, directive)
    {
      as_written.push(def);
    }
    let looked_up = match kind {
      Some(DefKind::Enum | DefKind::InputObject) => true,
      // An object literal is of an object type in a tree that leans on types' defaults alone.
      Some(DefKind::Object) => raw.leans,
      _ => false,
    };
    if !looked_up {
      continue;
    }
    for member in builder.def_members(def) {
      if let Some(name) = builder.member_name(member) {
        members.entry((def, name)).or_insert(member);
      }
    }
    if kind == Some(DefKind::InputObject)
      && let Some(directive) = one_of_directive
      && let Some(own) = own_package(declarations, def)
      && applies(builder, sources, own, def, directive)
    {
      one_of.push(def);
    }
  }
  let max_steps = types.limits().max_value_steps();
  let max_expr_steps = types.limits().max_expression_steps();
  let mut coercion = Coercion {
    builder,
    reporter,
    types,
    scopes,
    sources,
    meanings,
    raw,
    primitives: &declarations.primitives,
    builtins,
    members,
    one_of,
    both,
    as_written,
    defaulted: Vec::new(),
    required: Vec::new(),
    inputs: Vec::new(),
    set_fields: Vec::new(),
    objects: BTreeMap::new(),
    entries: Vec::new(),
    supplied: sources.package_sources(ROOT).start(),
    metered: true,
    values: Counter::new(max_steps),
    expr_steps: Counter::new(max_expr_steps),
    rebuilds: BTreeMap::new(),
    nullables: BTreeMap::new(),
    kept: Vec::new(),
    spellings: BTreeMap::new(),
    growths: Vec::new(),
    magnitudes: Vec::new(),
    limbs: Vec::new(),
    scratch: String::new(),
    octets: Vec::new(),
    byte_strings: BTreeMap::new(),
    char_strings: BTreeMap::new(),
    stack: Vec::new(),
    items: Vec::new(),
    idents: Vec::new(),
    pairs: Vec::new(),
    key_bytes: Vec::new(),
    keyed: Vec::new(),
    twice: Vec::new(),
    children: Vec::new(),
    syms: Vec::new(),
    listed: Vec::new(),
    runs: Vec::new(),
    counts: BTreeMap::new(),
    unfit: BTreeSet::new(),
    mismatches: BTreeMap::new(),
    counting: Vec::new(),
    frames: Vec::new(),
    met: false,
    cycled: BTreeMap::new(),
    cycles: BTreeSet::new(),
    held: Vec::new(),
    searched: BTreeMap::new(),
    owner: None,
    refusing: false,
    refused_applications: Vec::new(),
    refused_members: Vec::new(),
    recorded: Vec::new(),
    checked: BTreeMap::new(),
    written: BTreeSet::new(),
    expansions: Expansions::default(),
    owned_counts: BTreeSet::new(),
    beneath: BTreeMap::new(),
    claimed: BTreeSet::new(),
    paid: 0,
    copied: 0,
    levels: BTreeMap::new(),
    chain: Vec::new(),
    enum_aliases: BTreeMap::new(),
    typed_literals: BTreeMap::new(),
    bare_aliases: None,
    constants: None,
    own_types: BTreeMap::new(),
    keys,
    implementing: BTreeMap::new(),
    choices: Choices::default(),
    paths: Paths::default(),
    written_whole: false,
    defaults: Defaults::default(),
    generic_defaults: GenericDefaults::default(),
    limits_said: 0,
    exprs: None,
    checking_instantiations: false,
  };
  coercion.list_arguments();
  coercion.list_fields();
  coercion.list_cycled();
  coercion.list_written();
  coercion.list_refused();
  coercion.list_owners();
  coercion.list_generic_defaults();
  if !coercion.raw.constants.is_empty() {
    coercion.evaluate_constants();
  }
  for index in 0..coercion.builder.def_count() {
    let def = DefId::new(index);
    coercion.constant(def);
    // A generic definition's values that name its type parameters are recorded under it: a
    // type's, and those of the applications on a directive and on its arguments. A directive's
    // own arguments' defaults are judged where its applications leave them out.
    coercion.owner = (coercion.builder.type_param_count(def) > 0).then_some(def);
    let count = coercion.builder.def_applications(def).len();
    for at in 0..count {
      if let Some(&application) = coercion.builder.def_applications(def).get(at) {
        coercion.refusing = coercion.refused_application(application);
        coercion.application(application);
      }
    }
    for member in coercion.builder.def_members(def) {
      // A member's arguments and applications are its contribution's, refused with it.
      coercion.refusing = coercion.refused_member(member);
      coercion.member(member);
      for argument in coercion.builder.member_arguments(member) {
        coercion.member(argument);
      }
    }
    coercion.refusing = false;
    coercion.own_default(def);
  }
  coercion.owner = None;
  let count = coercion.builder.schema_applications().len();
  for at in 0..count {
    if let Some(&application) = coercion.builder.schema_applications().get(at) {
      coercion.application(application);
    }
  }
  coercion.checking_instantiations = true;
  coercion.metered = true;
  coercion.sweep_nameless();
  coercion.end_written();
  coercion.judge_leaning();
  coercion.judge_generic_defaults();
  coercion.instantiations();
  coercion.derived();
  debug_assert_eq!(
    coercion.paid, coercion.copied,
    "the copies make exactly the rows they were counted to"
  );
  between(
    &mut *coercion.types,
    &mut *coercion.builder,
    &mut *coercion.reporter,
  );
  coercion.mark_defaults();
  #[cfg(feature = "test-support")]
  {
    coercion.types.spent = super::test_support::Spent {
      value_steps: coercion.values.spent(),
      expression_steps: coercion.expr_steps.spent(),
      values: coercion.raw.budget.spent(),
    };
  }
}

/// The built-in definitions coercion keys on, each found by its name in its package's root module.
#[derive(Clone, Copy)]
struct Builtins {
  non_zero: Option<DefId>,
  string: Option<DefId>,
  id: Option<DefId>,
  bytes: Option<DefId>,
  type_ref: Option<DefId>,
}

/// Where a value is written, which says the code it is refused with.
#[derive(Clone, Copy)]
enum Site {
  /// A member's default: GraphQL's code for an invalid default.
  Default,
  /// An application's argument: GraphQL's code for an invalid directive argument.
  Argument,
  /// A constant's value: `smear::graphqlx::invalid-constant-value`.
  Constant,
}

impl Site {
  /// The code of a value written here that does not fit, and its label.
  fn refusal(self) -> (Code, &'static str) {
    match self {
      Self::Default => (schema::INVALID_DEFAULT_VALUE, "invalid default value"),
      Self::Argument => (
        schema::INVALID_DIRECTIVE_ARGUMENT_VALUE,
        "invalid directive argument value",
      ),
      Self::Constant => (
        DiagnosticKind::InvalidConstantValue.code(),
        DiagnosticKind::InvalidConstantValue.title(),
      ),
    }
  }
}

/// How a tree is coerced.
#[derive(Clone, Copy)]
enum Mode {
  /// Where it is written, at this site: its rows are written, what does not fit is reported, and
  /// the lists a lone value stands for are charged.
  Written(Site),
  /// As a copy of a default, for an application that leaves its argument out or an object literal
  /// that leaves its field out: its rows are not written, and nothing is reported, charged or
  /// searched for, the copy's whole count having been charged before its first row.
  Copied,
}

impl Mode {
  /// Whether the rows made are written.
  fn written(self) -> bool {
    matches!(self, Self::Written(_))
  }
}

/// A directive's argument that an application leaving it out does something about.
#[derive(Clone, Copy)]
struct Listed {
  argument: MemberId,
  /// What leaving it out does.
  left: Left,
  /// The first entry of its run, from it on, that is not one that may be required: where an
  /// application with no complete type arguments, which passes those over, goes on from it.
  plain: u32,
}

/// What leaving a listed argument out does.
#[derive(Clone, Copy)]
enum Left {
  /// A copy of its default, whose tree this is, fills it.
  Default(u32),
  /// It is required: written non-null, with no default.
  Required,
  /// It may be required: written as a bare nullable type parameter of its directive, with no
  /// default, it is required where the application's type arguments make its type non-null.
  Maybe,
}

/// An application whose arguments are being merged: its id, its directive's path, and its type with
/// its directive, the instantiation its arguments are read under, when it has its directive's.
#[derive(Clone, Copy)]
struct Applying {
  application: ApplicationId,
  at: Location,
  env: Option<ObjEnv>,
}

/// The instantiation a member's type is read under: a named type, and its definition, the
/// member's own. It is never what a tree is read under.
#[derive(Clone, Copy)]
struct ObjEnv {
  /// The instantiation.
  ty: TyId,
  /// Its definition.
  def: DefId,
}

/// The type a member's value takes, read under an instantiation's arguments.
#[derive(Clone, Copy)]
struct Expected {
  /// The type: as instantiation typed the member's occurrence, or rebuilt under the arguments.
  ty: Option<TyId>,
  /// Whether a rebuild made it.
  rebuilt: bool,
  /// Whether the member is non-null as the value takes it: the rebuilt type's `!`, or else the
  /// `!` the member's type is written with.
  non_null: bool,
}

/// An input object's fields that an object literal leaving them out does something about, each run
/// in member order: its run of the phase's defaulted fields, none for a OneOf input object, and
/// its run of the phase's required fields, each written non-null with no default.
#[derive(Clone, Copy)]
struct Input {
  def: DefId,
  defaults: PoolRange,
  required: PoolRange,
}

/// What a generic definition holds that each closed instantiation of it checks, a type's written
/// or a directive's applied: its definition, and what the instantiation's type arguments are asked
/// of it.
#[derive(Clone, Copy)]
struct Recorded {
  def: DefId,
  owed: Owed,
}

/// What a recorded row asks of an instantiation's type arguments.
#[derive(Clone, Copy)]
enum Owed {
  /// That the value, written at the site that says the code it is refused with, fit the type they
  /// give it, its heads read under them too.
  Value(OwedValue),
  /// That the argument `argument`, which the application `application` leaves out with no
  /// default, its type a bare nullable type parameter of the definition, take no non-null type
  /// from them, which would make it required. Never recorded for a collection's key or element,
  /// which every instantiation makes non-null: that is the application's own mistake, reported
  /// where it is merged.
  Omitted(OmittedArgument),
}

/// A value owed a fit: [`Owed::Value`]'s payload.
#[derive(Clone, Copy)]
struct OwedValue {
  /// The value's reading, open where its definition is.
  reading: Reading,
  /// Where it is written, which says the code it is refused with.
  site: Site,
}

/// An argument an application leaves out: [`Owed::Omitted`]'s payload.
#[derive(Clone, Copy)]
struct OmittedArgument {
  /// The application.
  application: ApplicationId,
  /// The argument it leaves out.
  argument: MemberId,
  /// The argument's type there, a type parameter of the definition.
  ty: TyId,
}

/// What stopped coercion's checking or filling of a value under type arguments.
#[derive(Clone, Copy)]
enum CoerceStop {
  /// `Limits::max_value_steps`.
  ValueSteps,
  /// `Limits::max_expression_steps`.
  ExpressionSteps,
  /// A limit on building types.
  Built(Limit),
}

impl CoerceStop {
  /// The verdict of a count it stops.
  const fn count(self) -> Count {
    match self {
      Self::ValueSteps => Count::Past,
      Self::ExpressionSteps => Count::PastExpr,
      Self::Built(limit) => Count::Unbuilt(limit),
    }
  }

  const fn from_stop(stop: Stop) -> Self {
    match stop {
      Stop::Steps => Self::ValueSteps,
      Stop::Built(limit) => Self::Built(limit),
    }
  }

  const fn spent(self) -> Spent {
    match self {
      Self::ValueSteps => Spent::ValueSteps,
      Self::ExpressionSteps => Spent::ExpressionSteps,
      Self::Built(limit) => Spent::Built(limit),
    }
  }
}

/// What a definition's recorded rows come to under one instantiation's arguments.
#[derive(Clone, Copy)]
enum Checked {
  /// Each holds.
  Fits,
  /// The recorded row at `row`, the first in the walk's order, does not hold: a value that does
  /// not fit as `reading` reads it, or an argument left out that the arguments make required.
  Unfit(UnfitRow),
  /// A limit stopped the check before it was known.
  Stopped(CoerceStop),
}

/// A recorded row that does not hold under an instantiation's arguments: [`Checked::Unfit`]'s
/// payload.
#[derive(Clone, Copy)]
struct UnfitRow {
  /// The recorded row's index.
  row: u32,
  /// The value read under the instantiation's arguments: `None` for an argument left out.
  reading: Option<Reading>,
}

/// What kind of mismatch a suffixed literal met in a judged count.
#[derive(Clone, Copy)]
enum MismatchContext {
  /// A literal given where a non-collection type is expected.
  Value,
  /// An element of a `bytes` list (expected `u8`).
  Byte,
  /// A literal given where a strict set or map is expected.
  Collection(Collection),
  /// A value of more than one member of a union: no suffix, but what a report's help says too.
  Tie(Tie),
  /// The name of a member of a union that is also a value of an enum among them.
  NameTie(NameTie),
}

/// The first suffixed number mismatch, or the first tie among a union's members, that a judged
/// count met: kept beside [`Coercion::unfit`] so a generic instantiation or omitted-default report
/// can name both types, or the members, in its help.
#[derive(Clone, Copy)]
struct SuffixedMismatch {
  /// The failing node.
  node: u32,
  /// The source `node` is written in.
  source: u32,
  /// The type expected at `node`.
  expected: Option<TyId>,
  /// Which refusal context produced the mismatch.
  context: MismatchContext,
}

/// A default's count: how many rows a copy of it makes, or why no copy is made.
#[derive(Clone, Copy)]
enum Count {
  /// It is being counted: a count that reads it now has met itself.
  Counting,
  /// A copy of it makes this many rows, exactly.
  Rows(u32),
  /// Its rows pass `Limits::max_value_steps`, or a read it makes could not be paid for.
  Past,
  /// Evaluating a constant expression in it passed `Limits::max_expression_steps`.
  PastExpr,
  /// It reads its own count: its copy would hold a copy of itself. Judged, what it reaches besides
  /// is judged all the same.
  Poisoned,
  /// A type it reads under type arguments passes this limit, and cannot be built.
  Unbuilt(Limit),
}

/// One entry of a count's stack.
#[derive(Clone, Copy)]
enum Counted {
  /// A node of the tree being counted, against the type it is made against; in a judged count, an
  /// element or a key of a set or a map whose identity goes in the slot `slot` of the elements
  /// being searched. `paid` when its step was charged where it was scheduled, as a child of a
  /// list, a set, a map or an object literal is.
  Node(NodeCount),
  /// A read: the count of a default, judged when the reading is not the one it is written under.
  Fill(FillCount),
  /// In a judged count, the set or the map literal `node`, as `held` says, whose elements or keys,
  /// read against `of`, counted since have their identities from the slot `start` on: searched for
  /// one held twice.
  Held(HeldCount),
  /// The values under a list, a set, a map or an object are made: it gets its kind and its rows.
  Close(CloseCount),
  /// The constants named under an expression or a `bytes` list, which the evaluator reads in one
  /// go.
  Names(NamesCount),
  /// A part of a constant's value, read against another type.
  Part(PartCount),
  /// The members of a union that a constant's value is asked about, one by one.
  Members(MembersCount),
  /// The members of a union that a node is tried against: at the base of its choice's frame.
  Try(TryCount),
  /// What a literal holds, read against a member that is only tried.
  Children(ChildrenCount),
  /// A choice the node under it turns on: its frame is opened, when it is not made yet.
  Open(ChoiceKey),
}

/// A node to count: [`Counted::Node`]'s payload.
#[derive(Clone, Copy)]
struct NodeCount {
  /// The node.
  node: u32,
  /// The type it is made against.
  ty: Option<TyId>,
  /// The slot of the elements being searched that its identity goes in, in a judged count.
  slot: Option<Slot>,
  /// Whether its step was charged where it was scheduled.
  paid: bool,
  /// What it may not be where it stands.
  forbid: Forbid,
  /// Whether its head was read already.
  headed: bool,
  /// The value to make of it, in [`Constants::vals`], where one is made.
  out: Option<u32>,
  /// What is known of the constants named under it, when it is read in one go or a union takes it:
  /// what is counted under one whose names are final is marked so too.
  names: Names,
}

impl NodeCount {
  /// `node` against `ty`, with nothing asked of it and no value made.
  const fn of(node: u32, ty: Option<TyId>) -> Self {
    Self {
      node,
      ty,
      slot: None,
      paid: false,
      forbid: Forbid::Nothing,
      headed: false,
      out: None,
      names: Names::Unread,
    }
  }
}

/// What is known of the constants named under a node that is read in one go, or of which a union's
/// member is chosen.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Names {
  /// They were not gone through.
  Unread,
  /// Each is final.
  Final,
  /// One of them is open: what is read of the node is not kept.
  Open,
}

/// A list, a set, a map or an object whose values are made: [`Counted::Close`]'s payload.
#[derive(Clone, Copy)]
struct CloseCount {
  /// Its value.
  out: u32,
  /// Its kind, with the values under it.
  kind: ConstValKind,
  /// Whether it is refused as a whole, and so is one unresolved value.
  refused: bool,
}

/// The raw nodes to go through for the constants they name: [`Counted::Names`]'s payload.
#[derive(Clone, Copy)]
struct NamesCount {
  /// The next node.
  next: u32,
  /// The first node past them.
  after: u32,
}

/// A part of a constant's value to read: [`Counted::Part`]'s payload.
#[derive(Clone, Copy)]
struct PartCount {
  /// The value read.
  val: u32,
  /// The type it is read against.
  ty: TyId,
  /// The slot its identity goes in, as an element or a key.
  slot: Option<Slot>,
  /// The value to make of it.
  out: u32,
  /// Whether its step was charged where it was scheduled.
  paid: bool,
  /// Whether an object type may be asked of it, and refuses it: at a use, and in the lists, the
  /// sets and the maps under it, whose type takes a constant only where the use's tree leans on
  /// types' defaults. An input object's field of an object type is another rule's to refuse.
  leans: bool,
  /// Whether it is the root of its reading, or stands under the lists and the ways made for the
  /// root alone: what is made over it is written where the constant is used.
  at_root: bool,
}

/// A slot of the elements or the keys being searched, and the member of a union its value is of.
#[derive(Clone, Copy)]
struct Slot {
  /// Its place in [`Coercion::held`].
  at: u32,
  /// The member, nullable, that the innermost union's value over the element's leaf is of so far.
  member: Option<TyId>,
}

impl Slot {
  /// The slot at `at`, no union's value over it.
  const fn of(at: u32) -> Self {
    Self { at, member: None }
  }

  /// The slot for what stands under a value of the member `member`: the innermost member stands.
  const fn within(self, member: TyId) -> Self {
    Self {
      member: Some(member),
      ..self
    }
  }
}

/// An element or a key being searched: what is known of it.
#[derive(Clone, Copy, Default)]
struct HeldSlot {
  /// Its identity, when it has one.
  ident: Option<MemberIdent>,
  /// Whether a constant's use gave it, and not a literal, whose bytes paid.
  given: bool,
  /// Whether it was read under a constant that is still open, so that what is found with it is not
  /// kept.
  open: bool,
}

/// What a search of elements or keys found.
#[derive(Clone, Copy)]
struct Search {
  /// Whether it holds each once.
  once: bool,
  /// Whether one was read under a constant still open.
  open: bool,
}

/// A read of a default to count: [`Counted::Fill`]'s payload.
#[derive(Clone, Copy)]
struct FillCount {
  /// The default, and what it is read as.
  reading: Reading,
  /// Whether it is read otherwise than where it is written.
  judged: bool,
  /// Whether the default's declaration refuses it, and so owns what its copy does not fit.
  owned: bool,
  /// The field its value goes to, in [`Constants::fields`], where one is made.
  out: Option<u32>,
  /// The object literal that leaves it out.
  literal: u32,
}

/// A set or a map literal whose elements or keys are searched: [`Counted::Held`]'s payload.
#[derive(Clone, Copy)]
struct HeldCount {
  /// The first slot the identities of the elements or keys counted since are held in.
  start: u32,
  /// Whether the literal is a set or a map.
  held: Held,
  /// What the answer is kept by: `None` for a constant's value read at another type, whose own
  /// count is kept.
  key: Option<SearchKey>,
}

/// What a frame of the count fills.
#[derive(Clone, Copy, PartialEq, Eq)]
enum FrameKey {
  /// A default left out, as it is read there.
  Default(Reading),
  /// The constant of this entry, against the type it declares.
  Constant(u32),
  /// A constant's value, read at another type than its own.
  Value(ValueRead),
  /// The member of a union that a node is of.
  Choice(ChoiceKey),
}

/// A constant's value to read at a type.
#[derive(Clone, Copy, PartialEq, Eq)]
struct ValueRead {
  /// The value, in [`Constants::vals`].
  val: u32,
  /// The type of the place that reads it.
  ty: TyId,
}

/// A default being counted: what it fills, where its own entries of the count's stack start, and
/// its rows so far; whether it is judged, its type not the one its default is written against, and,
/// judged, whether its copy fits so far; and whether its copy would hold a copy of itself, which no
/// rows are added to.
#[derive(Clone, Copy)]
struct Frame {
  key: FrameKey,
  base: usize,
  rows: u32,
  judged: bool,
  fits: bool,
  mismatch: Option<SuffixedMismatch>,
  poisoned: bool,
  /// Its order among what is open; `u32::MAX` for one that has none.
  opened: u32,
  /// Where its slots of [`Coercion::held`] start.
  held: u32,
  /// The value its root is made in, where one is made.
  out: Option<u32>,
  /// What [`Coercion::met`] was when it was opened, which a constant's frame gives back.
  met: bool,
}

/// What asking for a default left out does, an application's argument or an object literal's
/// field.
#[derive(Clone, Copy)]
enum Asked {
  /// A copy of this many rows is made; under a type its default is not written against, `fits`
  /// says whether each of its nodes takes its type as a written one would.
  Copy(CopiedRows),
  /// Nothing is made: the argument, or the field, is absent, its copy holding a copy of itself;
  /// under a type its default is not written against, `fits` says whether each node its count
  /// reached takes its type as a written one would.
  Absent(AbsentRows),
  /// The budget cannot pay: the asker is past it.
  Starved,
  /// `Limits::max_expression_steps` cannot pay while counting a constant expression in the default.
  ExprStarved,
  /// `Limits::max_values` cannot pay for the copy's values: the asker is past it.
  Full,
  /// A type its count reads under type arguments passes this limit: the asker is past it.
  Unbuilt(Limit),
}

/// A copy of a default, made: [`Asked::Copy`]'s payload.
#[derive(Clone, Copy)]
struct CopiedRows {
  /// How many rows the copy makes.
  rows: u32,
  /// Whether each of its nodes takes its type as a written one would.
  fits: bool,
}

/// A copy of a default that is not made: [`Asked::Absent`]'s payload.
#[derive(Clone, Copy)]
struct AbsentRows {
  /// Whether each node its count reached takes its type as a written one would.
  fits: bool,
}

/// One of the two budgets a row that no literal writes is charged to: what a report of one that
/// could not pay names.
#[derive(Clone, Copy)]
enum Budget {
  /// `Limits::max_value_steps`.
  Steps,
  /// `Limits::max_values`.
  Values,
}

impl Budget {
  /// The kind of `resource-limit` a row this budget could not pay for is.
  const fn spent(self) -> Spent {
    match self {
      Self::Steps => Spent::ValueSteps,
      Self::Values => Spent::Values,
    }
  }
}

/// What leaves out the defaults whose copies `Limits::max_values` could not pay for: what the
/// report names.
#[derive(Clone, Copy)]
enum Asker {
  /// An application, of its arguments.
  Application,
  /// An object literal, of its fields.
  Literal,
}

/// Where a merge of an object literal's fields with its input object's defaults has got to: the
/// next field the literal sets and the next default, each with the end of its run.
#[derive(Clone, Copy)]
struct Merge {
  set: u32,
  set_end: u32,
  default: u32,
  default_end: u32,
}

/// What a merge gives next.
#[derive(Clone, Copy)]
enum Next {
  /// A field the literal sets.
  Set(SetField),
  /// The default of a field the literal leaves out: the field, and the default's tree.
  Default(DefaultedField),
}

/// A field a literal leaves out, and its default: [`Next::Default`]'s payload.
#[derive(Clone, Copy)]
struct DefaultedField {
  /// The field.
  field: MemberId,
  /// The default's tree.
  tree: u32,
}

/// A field an object literal sets: the input object's field, where its name is written, in the
/// literal's source, and its value's node.
#[derive(Clone, Copy)]
struct SetField {
  field: MemberId,
  name: SimpleSpan,
  node: u32,
}

/// What is read of an object literal against an input object: its run of the phase's fields it
/// sets, sorted by the field, and how many fields it writes in all, unknown ones counted.
#[derive(Clone, Copy)]
struct Fields {
  start: u32,
  len: u32,
  written: u32,
}

/// The range of an integer type: the integer primitive `width` bits wide, signed when `signed`,
/// and never zero when `non_zero`.
#[derive(Clone, Copy)]
struct Range {
  signed: bool,
  width: u32,
  non_zero: bool,
}

/// `id`'s integers: `i32`'s.
const ID_RANGE: Range = Range {
  signed: true,
  width: 32,
  non_zero: false,
};

/// What a type alias named as the prefix of a qualified enum value expands to.
#[derive(Clone, Copy)]
enum EnumAlias {
  /// The named definition its expansion points to.
  Enum(DefId),
  /// Its expansion failed (e.g. an alias cycle, missing required type argument or unresolved
  /// target); stay silent.
  Unresolved,
  /// One expanding to a non-named type (e.g. a list): does not fit.
  Other,
}

/// What a named type takes.
#[derive(Clone, Copy)]
enum Base {
  Bool,
  Char,
  /// An integer primitive, or `NonZero` of one.
  Int(Range),
  /// `f32` when `single`, and `f64` otherwise.
  Float(FloatBase),
  String,
  Id,
  Bytes,
  /// This enum.
  Enum(DefId),
  /// This input object; or this object type, in a tree that leans on types' defaults.
  Object(DefId),
  /// This interface, in a tree that leans on types' defaults: an object type that implements it.
  /// `classify` answers every node against one itself, so no leaf is read against it.
  Interface,
  /// This union: a value of one of its members, which `classify` answers for every node too.
  Union,
  /// A set of this element.
  Set(TyId),
  /// A map from this key to this value.
  Map(MapTypes),
  /// `core`'s `TypeRef`: a path that names a definition.
  TypeRef,
  /// Any literal, kept as written: a custom scalar that is no collection, and, under
  /// `Options::extern_collections_as_written`, an extern collection for a literal that is no
  /// collection literal.
  Kept,
}

/// A float type: [`Base::Float`]'s payload.
#[derive(Clone, Copy)]
struct FloatBase {
  /// Whether it is `f32`, and not `f64`.
  single: bool,
}

/// A map's key and value types: [`Base::Map`]'s and [`Class::Map`]'s payload.
#[derive(Clone, Copy)]
struct MapTypes {
  /// The key's type.
  key: TyId,
  /// The value's type.
  value: TyId,
}

/// Why a node does not fit.
#[derive(Clone, Copy)]
enum Why {
  /// `null` where a non-null value is expected.
  Null,
  /// A literal of another kind than the type takes.
  Kind,
  /// An integer out of this range.
  Range(Range),
  /// A float, or an integer where a float is expected, that is not finite as an `f64`.
  Infinite,
  /// A float, or an integer where `f32` is expected, out of `f32`'s range.
  Single,
  /// Zero where `NonZero` is expected.
  Zero,
  /// An element of a `bytes` list that is no integer.
  Byte,
  /// An element of a `bytes` list out of a byte's range.
  ByteRange,
  /// A path that names no value of the enum `def`: `name`, its last segment, is none of its
  /// values.
  NoValue(NoSuchValue),
  /// A decimal integer of this many significant digits whose conversion the budget could not pay
  /// for: it costs [`number::decimal_cost`] steps.
  Costly(u64),
  /// `null` for `field`, a required field of the input object `def`.
  Required(RequiredField),
  /// A literal of the OneOf input object `def` that writes `written` fields, not one.
  OneOf(OneOfCount),
  /// `null` for the one field a literal of the OneOf input object `def` writes.
  OneOfNull(DefId),
  /// A name that is both a constant's and a value of the enum expected.
  Collision(Collision),
  /// Another literal where the collection `expected` is expected; or, with none expected, a
  /// collection literal where no collection of its shape is.
  Collection(Option<Collection>),
  /// A `const { … }` block or a non-constant literal inside one where a custom scalar is expected.
  BlockForKept,
  /// A constant expression inside a `bytes` list failed; payload indexes [`ExprState::fails`].
  ExprFailed(u32),
  /// Failure already reported elsewhere (e.g., ambiguous glob or cyclic constant inside a `bytes`
  /// list); leave the row unresolved without emitting a duplicate diagnostic.
  Silent,
  /// A type it takes under type arguments that cannot be built, as this says.
  Unbuilt(Stop),
  /// It is a value of more than one member of the union expected.
  Tie(Tie),
  /// It is the name of a member of the union expected, and of a value of an enum among them.
  NameTie(NameTie),
  /// It is a value of no member of this union.
  NoMember(TyId),
  /// The operands of an expression say two types, and a union takes neither for the other.
  Disagree(Disagree),
  /// A name under it is both a constant's and a value of an enum that a member's reading expects.
  Collides(Collides),
  /// The type written before the value, this one, is not the one expected, and does not stand for
  /// it.
  Ascription(TyId),
  /// The head of this row names a constant or a module, and no type.
  Head(u32),
  /// The head of this row names nothing.
  Nameless(u32),
}

/// A name that is none of an enum's values: [`Why::NoValue`]'s payload.
#[derive(Clone, Copy)]
struct NoSuchValue {
  /// The enum.
  def: DefId,
  /// The path's last segment.
  name: Sym,
}

/// A required field given `null`: [`Why::Required`]'s payload.
#[derive(Clone, Copy)]
struct RequiredField {
  /// The input object.
  def: DefId,
  /// The field.
  field: MemberId,
}

/// A OneOf literal that writes other than one field: [`Why::OneOf`]'s payload.
#[derive(Clone, Copy)]
struct OneOfCount {
  /// The OneOf input object.
  def: DefId,
  /// How many fields the literal writes.
  written: u32,
}

/// An input object's required fields being passed, for those that a literal or a value leaves out.
#[derive(Clone, Copy)]
struct LeftOut {
  /// The next required field, in [`Coercion::required`], and the end of its run.
  row: u32,
  end: u32,
  /// The fields given.
  given: GivenRun,
}

/// The fields a literal or a value gives, in member order, from the next on.
#[derive(Clone, Copy)]
enum GivenRun {
  /// What a literal sets, a run of [`Coercion::set_fields`].
  Literal(PoolRange),
  /// What a constant's value holds, a run of [`Constants::fields`].
  Value(PoolRange),
}

/// A name that is both a constant's and an enum value's: [`Why::Collision`]'s payload.
#[derive(Clone, Copy)]
struct Collision {
  /// The constant.
  constant: DefId,
  /// The enum.
  of: DefId,
  /// The enum's value of the constant's name.
  member: MemberId,
}

/// The code a node that does not fit is reported with.
#[derive(Clone, Copy)]
enum Coded {
  /// The site's: GraphQL's code for a default, or for a directive's argument, that does not fit.
  Site,
  /// One of smear's own.
  Kind(DiagnosticKind),
  /// One of GraphQL's that is the same at every site, with its label.
  Schema(SchemaCode),
}

/// One of GraphQL's codes that is the same at every site, with its label: [`Coded::Schema`]'s
/// payload.
#[derive(Clone, Copy)]
struct SchemaCode {
  /// The code.
  code: Code,
  /// Its label.
  label: &'static str,
}

/// A node that does not fit, and why: the node may be an element of the value being made.
#[derive(Clone, Copy)]
struct Refused {
  node: u32,
  why: Why,
}

/// What a leaf reads as: what a row of it is given.
#[derive(Clone, Copy)]
enum Scalar {
  Bool(bool),
  Char(char),
  /// An integer: its record in the model, and what tells which types hold it.
  Int {
    /// Its row of the model's integer table.
    row: u32,
    /// Whether it is written below zero.
    negative: bool,
    /// Its magnitude's bit length.
    bits: u64,
    /// Whether its magnitude is a power of two.
    power: bool,
  },
  /// A float: its record in the model, its value there, and whether that is an `f32`'s.
  Float {
    /// Its row of the model's float table.
    row: u32,
    /// Its value there.
    value: f64,
    /// Whether the value is an `f32`'s.
    single: bool,
  },
  String(Text),
  Bytes(Bytes),
  /// An enum's value.
  Enum {
    /// The enum.
    def: DefId,
    /// The value.
    member: MemberId,
  },
  /// The record of a literal a custom scalar keeps as it is written.
  Literal(u32),
  /// The definition a `TypeRef` names.
  Type(DefId),
}

/// What [`Coercion::leaf`] read.
#[derive(Clone, Copy)]
struct Read {
  /// What its row is given; `None` when no record is kept, and for a leaf that something else
  /// already reported, whose row stays unresolved.
  scalar: Option<Scalar>,
  /// Its identity, when it has one: what a set or a map tells its elements or its keys apart by.
  ident: Option<Ident>,
}

impl Read {
  /// Of a leaf something else reported: no scalar and no identity, and nothing more to say.
  const REPORTED: Self = Self {
    scalar: None,
    ident: None,
  };
}

/// Whether what is read is kept in the model.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Keep {
  /// Its records are, for a row that is made of it.
  Rows,
  /// Nothing is: it is judged.
  Nothing,
}

impl Keep {
  /// `scalar`, when a row is made of it.
  fn scalar(self, scalar: Scalar) -> Option<Scalar> {
    match self {
      Self::Rows => Some(scalar),
      Self::Nothing => None,
    }
  }
}

/// What tells a value that fits from another of its type, for a set's elements and a map's keys:
/// two values of one type are one when their identities render alike. A value that is no leaf,
/// a custom scalar's, and one that did not fit have none.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Ident {
  Bool(bool),
  Char(char),
  /// An integer: its sign, kept for a magnitude that is not zero alone, so that `-0` is `0`, and
  /// its magnitude, a run of the phase's own.
  Int(Digits),
  /// An integer backed by an existing `model.ints` row (for constant copies and computed ints).
  IntRow(u32),
  /// An `id`'s integer, read as its decimal digits, so that it is one with the string of them.
  Decimal(Digits),
  /// An `id`'s integer backed by an existing `model.ints` row.
  DecimalRow(u32),
  /// A float's bits, of its value in its type: an `f64`'s, or an `f32`'s, the literal rounded once
  /// to `f32`; `-0.0` is `0.0`.
  Float(u64),
  /// A string's cooked text, or an `id`'s.
  Text(Text),
  Bytes(Bytes),
  /// A byte string a check decoded once the walk had ended, a run of the phase's own pool of
  /// magnitudes.
  ScratchBytes(ByteSpan),
  /// An enum value.
  Member(MemberId),
}

/// What tells an element of a set, or a key of a map, from another: what the value holds, and the
/// member of a union it is of. Two values of a union are one when their members are one and what
/// they hold is one.
///
/// The member is the one the innermost of the union's values over the leaf is of. A flattened
/// union's members are of distinct types, so that one says the whole way down to it; where two are
/// of one type the union was refused, and which of the two a value is of turns no verdict.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct MemberIdent {
  /// The member, nullable; `None` where no union is.
  member: Option<TyId>,
  /// What the value holds.
  ident: Ident,
}

impl MemberIdent {
  /// `ident`, of no union's member.
  const fn of(ident: Ident) -> Self {
    Self {
      member: None,
      ident,
    }
  }

  /// This identity under a value of the member `member`: one further in stands.
  fn within(self, member: TyId) -> Self {
    Self {
      member: self.member.or(Some(member)),
      ..self
    }
  }
}

/// Start and length of a slice inside a scratch byte buffer.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct ByteSpan {
  start: u32,
  len: u32,
}

/// An integer's identity: [`Ident::Int`]'s and [`Ident::Decimal`]'s payload.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Digits {
  /// Whether it is negative, kept for a magnitude that is not zero alone.
  negative: bool,
  /// Where its magnitude's run of the phase's own starts.
  start: u32,
  /// How long the run is.
  len: u32,
}

/// Zero-copy reference to a canonical key payload for duplicate detection in sets and maps.
#[derive(Clone, Copy)]
enum KeyRef {
  /// Small rendered scalar (at most 11 bytes) stored in `Coercion::key_bytes`.
  Small(PoolRange),
  /// Borrowed UTF-8 bytes of a `Text` kept in `ModelBuilder`.
  Text(Text),
  /// Borrowed bytes of a `Bytes` kept in `ModelBuilder`.
  Bytes(Bytes),
  /// Borrowed bytes stored in `Coercion::magnitudes`.
  ScratchBytes(ByteSpan),
  /// Borrowed signed magnitude stored in `Coercion::magnitudes`.
  Int(Digits),
  /// Borrowed signed magnitude stored in `ModelBuilder::int_row`.
  IntRow(u32),
}

/// Borrowed canonical byte representation of a key, compared without copying large payloads.
#[derive(Clone, Copy)]
enum KeySlice<'a> {
  Bytes(&'a [u8]),
  Signed(u8, &'a [u8]),
}

impl KeySlice<'_> {
  fn cmp_bytes_vs_signed(bytes: &[u8], sign: u8, mag: &[u8]) -> core::cmp::Ordering {
    match bytes.split_first() {
      None => core::cmp::Ordering::Less,
      Some((&first, rest)) => first.cmp(&sign).then_with(|| rest.cmp(mag)),
    }
  }
}

impl PartialEq for KeySlice<'_> {
  fn eq(&self, other: &Self) -> bool {
    self.cmp(other).is_eq()
  }
}

impl Eq for KeySlice<'_> {}

impl PartialOrd for KeySlice<'_> {
  fn partial_cmp(&self, other: &Self) -> Option<core::cmp::Ordering> {
    Some(self.cmp(other))
  }
}

impl Ord for KeySlice<'_> {
  fn cmp(&self, other: &Self) -> core::cmp::Ordering {
    match (*self, *other) {
      (Self::Bytes(a), Self::Bytes(b)) => {
        if core::ptr::eq(a.as_ptr(), b.as_ptr()) && a.len() == b.len() {
          core::cmp::Ordering::Equal
        } else {
          a.cmp(b)
        }
      }
      (Self::Signed(sa, a), Self::Signed(sb, b)) => {
        if sa == sb && core::ptr::eq(a.as_ptr(), b.as_ptr()) && a.len() == b.len() {
          core::cmp::Ordering::Equal
        } else {
          sa.cmp(&sb).then_with(|| a.cmp(b))
        }
      }
      (Self::Bytes(a), Self::Signed(sb, b)) => Self::cmp_bytes_vs_signed(a, sb, b),
      (Self::Signed(sa, a), Self::Bytes(b)) => Self::cmp_bytes_vs_signed(b, sa, a).reverse(),
    }
  }
}

/// The canonical bytes of a key, and the member of a union it is of, which is compared first.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct MemberKey<'a> {
  /// The member.
  member: Option<TyId>,
  /// What the key holds.
  key: KeySlice<'a>,
}

/// Where [`Coercion::decode_bytes_into_scratch`] placed the decoded byte payload.
#[derive(Clone, Copy)]
enum DecodedBytes {
  Scratch,
  Octets,
}

/// What a `bytes` literal or list reads as, kept by its node: its type is always `bytes`.
#[derive(Clone, Copy)]
struct KeptBytes {
  /// The steps of `Limits::max_expression_steps` its elements spent.
  steps: u32,
  /// Its bytes, or why it is none.
  read: Result<ByteIdent, Refused>,
}

/// Where the bytes of a `bytes` value read are kept.
#[derive(Clone, Copy)]
enum ByteIdent {
  /// In the model.
  Model(Bytes),
  /// In the phase's own pool of magnitudes: read by a check, which makes no row.
  Scratch(ByteSpan),
}

/// An integer's magnitude once converted: its run of the phase's own magnitudes, its bit length,
/// and whether it is a power of two.
#[derive(Clone, Copy)]
struct Converted {
  start: u32,
  len: u32,
  bits: u64,
  power: bool,
}

/// An integer once converted: whether it is written below zero, and its magnitude.
#[derive(Clone, Copy)]
struct SignedConversion {
  /// Whether it is written with `-`.
  negative: bool,
  /// Its magnitude.
  converted: Converted,
}

impl SignedConversion {
  /// The digits it is told apart by: `-0` is `0`.
  fn digits(self) -> Digits {
    Digits {
      negative: self.negative && self.converted.len != 0,
      start: self.converted.start,
      len: self.converted.len,
    }
  }
}

/// What coercion has read of one node, each part read the first time it is asked for and kept, so
/// that no literal is read twice and no text kept twice.
#[derive(Clone, Copy, Default)]
struct Kept {
  /// Its text as written: a run of its tree's spelling, which the model's text arena keeps once.
  text: Option<Text>,
  /// A string's cooked text, in the model's text arena; `None` inside for a spelling the decoder
  /// refuses.
  cooked: Option<Option<Text>>,
  /// An integer as scanned; `None` inside for a text that is no integer of its radix.
  scanned: Option<Option<Scanned>>,
  /// An integer's magnitude, once converted; `None` inside for a conversion the budget could not
  /// pay for.
  converted: Option<Option<Converted>>,
  /// An integer's row of the model's integer table.
  int: Option<u32>,
  /// What it reads as where a float is expected; `None` inside for a text no float reads.
  float: Option<Option<Float>>,
  /// Its row of the model's float table as an `f64`.
  float_row: Option<u32>,
  /// Its row of the model's float table as an `f32`, of the `f32`'s value.
  single_row: Option<u32>,
  /// Its row of the model's literal table.
  literal: Option<u32>,
}

// A row for each literal read, so its size is a cost per written literal: about 120 bytes, a few
// times the node's 32, since a node read for any kind has room for what every kind reads. What only
// a rare kind reads lives in a table of its own: a `bytes` value's bytes.
const _: () = assert!(core::mem::size_of::<Kept>() <= 128);

/// A tree's spelling, kept once: the copy of its root's span in the model's text arena, where that
/// span starts in its source, and its run of the phase's growths, where the copy grew.
#[derive(Clone, Copy)]
struct Spelling {
  text: Text,
  start: u32,
  growths: PoolRange,
}

/// A node to make: the node, the type it is made against, the tree it is of and what that is read
/// under, how, and what it may not be where it stands.
#[derive(Clone, Copy)]
struct Making {
  node: u32,
  ty: Option<TyId>,
  read: TreeRead,
  mode: Mode,
  forbid: Forbid,
  /// The typed form the node is the value of, which gives its row a place and a type.
  form: Option<TypedForm>,
  /// Whether its head was read already, and gave its type to a row over this one.
  headed: bool,
  /// Whether a type that names a type parameter is read by its shape, as [`At::opens`] says: what a
  /// node holds is made so with it.
  opens: bool,
}

/// A typed form that has no row of its own: the outermost of those around a value.
#[derive(Clone, Copy)]
struct TypedForm {
  /// Its node.
  node: u32,
  /// Its head.
  head: u32,
}

impl Making {
  /// `node` against `ty`, of the same tree and made the same way, forbidden nothing its type
  /// takes.
  fn child(self, node: u32, ty: Option<TyId>) -> Self {
    Self {
      node,
      ty,
      forbid: Forbid::Nothing,
      form: None,
      headed: false,
      ..self
    }
  }
}

/// What a value that holds values is.
#[derive(Clone, Copy)]
enum Held {
  List,
  Set,
  Map,
}

/// One step of making a tree's rows.
#[derive(Clone, Copy)]
enum Task {
  /// Make a node's row, and push what it holds.
  Make(Making),
  /// Make a node's row one unresolved row, and report why, where it is written.
  Refuse(Refusal),
  /// Give `value`, a list, a set or a map as `held` says, the rows made since `from` among the
  /// open values' rows: a map's in pairs, each key and then its value. A set or a map written
  /// where `check` says is first searched for an element or a key held twice.
  Close(CloseTask),
  /// Give the input object `object` its entries: the open entries from `entries` on, each with
  /// its value, the rows made since `from` among the open values' rows, in the same order.
  CloseObject(CloseObjectTask),
  /// Give a union's or an interface's value what it holds, the row made since it opened, if any.
  CloseVariant(CloseVariantTask),
  /// Write a value of a constant: its row, and what it holds.
  Value(WriteValue),
}

/// A union's or an interface's value to give what it holds: [`Task::CloseVariant`]'s payload.
#[derive(Clone, Copy)]
struct CloseVariantTask {
  /// The value.
  value: ValueId,
  /// The member it is of, nullable: a union's, or the object type that stands for an interface.
  member: TyId,
  /// The member's place among the union's, as it writes them; `None` for an interface.
  index: Option<u32>,
  /// The first of the open values' rows made since it opened.
  from: usize,
}

/// A row of a value of a union or of an interface: the member it is of.
#[derive(Clone, Copy)]
struct Step {
  /// The member, nullable.
  member: TyId,
  /// Its place among the union's, as it writes them; `None` for an interface.
  index: Option<u32>,
}

/// A value of a constant to write: [`Task::Value`]'s payload.
#[derive(Clone, Copy)]
struct WriteValue {
  /// The value, in [`Constants::vals`].
  val: u32,
  /// The type of its row: the use's own, taken apart, for the rows at the use, and the value's for
  /// the rest.
  ty: Option<TyId>,
  /// The node of the use.
  node: u32,
  /// For a row at the use, what the use is.
  at_use: Option<AtUse>,
}

/// A constant's use, for the rows made at it: [`WriteValue::at_use`]'s payload.
#[derive(Clone, Copy)]
struct AtUse {
  /// The constant.
  constant: DefId,
  /// How many levels of list the row still has over the constant's root.
  levels: u32,
  /// How the use's rows are made.
  mode: Mode,
  /// Where the use is written, the typed form around it included.
  at: Location,
  /// The type written before it, which its outermost row takes.
  typed: Option<TypeExprId>,
}

/// A node refused, and why: [`Task::Refuse`]'s payload.
#[derive(Clone, Copy)]
struct Refusal {
  /// The node's row.
  making: Making,
  /// Why it does not fit.
  why: Why,
}

/// A list, a set or a map to give its rows: [`Task::Close`]'s payload.
#[derive(Clone, Copy)]
struct CloseTask {
  /// The value.
  value: ValueId,
  /// The first of the open values' rows made since it opened.
  from: usize,
  /// Whether it is a list, a set or a map.
  held: Held,
  /// Where a set or a map is written, which is first searched for an element or a key held twice.
  check: Option<Searched>,
}

/// A set or a map literal, where it is written: what the search of it reports at.
#[derive(Clone, Copy)]
struct Searched {
  /// The tree it is of.
  tree: RawTree,
  /// The literal.
  at: Location,
  /// What a search of it is kept by.
  key: SearchKey,
}

/// An input object to give its entries: [`Task::CloseObject`]'s payload.
#[derive(Clone, Copy)]
struct CloseObjectTask {
  /// The input object.
  object: ValueId,
  /// The first of the open values' rows made since it opened.
  from: usize,
  /// The first of the open entries it takes.
  entries: usize,
  /// Whether this object was coerced for another instantiation and converted to its read type.
  converted: bool,
}

/// A required field of an input object: [`Coercion::required`]'s row.
#[derive(Clone, Copy)]
struct RequiredFlag {
  /// The field.
  field: MemberId,
  /// Whether it may be required, and no more: its type is a bare nullable type parameter of its
  /// input object, required where its type under the object's arguments is non-null.
  may_be_required: bool,
}

/// What is read of an object literal, by its node and the input object it was read against.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct ObjectKey {
  /// The literal's node.
  node: u32,
  /// The input object.
  def: DefId,
}

/// A member's type as it is written, and the instantiation's nullable form it is rebuilt under.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct RebuildKey {
  /// The type the member is written with.
  written: TyId,
  /// The instantiation's nullable form.
  instantiation: TyId,
}

/// A row of an open value, and its node: the row's identity, when it has one.
#[derive(Clone, Copy)]
struct Identity {
  /// The row's identity.
  ident: Option<MemberIdent>,
  /// The node.
  node: u32,
}

/// An element or a key of the set or the map being searched that has an identity.
#[derive(Clone, Copy)]
struct Keyed {
  /// The member of a union it is of.
  member: Option<TyId>,
  /// Zero-copy key reference.
  key: KeyRef,
}

/// An element or a key held twice, and the first that holds it.
#[derive(Clone, Copy)]
struct Twice {
  /// The node of the element or the key that holds it again.
  node: u32,
  /// The node of the first that holds it.
  first: u32,
}

/// A directive that has listed arguments, with its run of [`Coercion::listed`].
#[derive(Clone, Copy)]
struct DirectiveRun {
  /// The directive.
  directive: DefId,
  /// Its run of `listed`.
  run: PoolRange,
}

/// A set or a map literal a judged count searched: its node, the type its identities were read
/// against, and what the heads under it were read under.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct SearchKey {
  /// The literal's node.
  node: u32,
  /// The type its identities were read against.
  ty: TyId,
  /// What the heads under it were read under.
  env: TreeEnv,
}

/// A literal read in one go: its node, and what the heads under it are read under.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct NodeRead {
  /// The literal's node.
  node: u32,
  /// What the heads under it are read under.
  env: TreeEnv,
}

/// How many levels of list a list type is, and the type under them.
#[derive(Clone, Copy)]
struct ListLevels {
  /// How many levels of list it is.
  depth: u32,
  /// The type under them, which is no list.
  element: TyId,
}

/// What a node that stands for the lists around it is read at, below its list's element.
#[derive(Clone, Copy)]
struct LoneLevels {
  /// How many levels of list are between that element and the type it is read at.
  depth: u32,
  /// The type it is read at. `None` for a list type whose element was not interned before it, which
  /// interning never makes.
  under: Option<TyId>,
}

/// The type a member is written with, as instantiation typed it, and whether it is written
/// non-null.
#[derive(Clone, Copy)]
struct MemberOccurrence {
  /// The type, when the member has one.
  ty: Option<TyId>,
  /// Whether it is written with `!`.
  non_null: bool,
}

/// What coercion keeps while it writes.
struct Coercion<'c, 'p, 'x> {
  builder: &'c mut ModelBuilder,
  reporter: &'c mut Reporter,
  /// The type services: the rebuild that reads a member's type under an instantiation's
  /// arguments.
  types: &'c mut Types,
  /// Every module's scope: what a qualified enum value's prefix names.
  scopes: &'c Scopes<'x>,
  /// Each source's package: which package wrote a member, and which a definition.
  sources: &'c SourceMap,
  /// The directives the root package's extension of a built-in may not apply, as `core`'s
  /// declarations bind them: the model's built-ins answer nothing until it is finished.
  meanings: Meanings,
  /// The trees, each source's text, and what lowering left of `Limits::max_values`: what each list
  /// a lone value stands for and each value of a copy is charged to, besides its step.
  raw: RawValues<'p>,
  /// Each primitive `core` materialises, with its definition: the primitive at index `i` is the
  /// definition `i`.
  primitives: &'c [(Primitive, DefId)],
  builtins: Builtins,
  /// Every enum's values and every input object's fields, and every object type's where a tree
  /// leans on types' defaults, by the definition and the name, the first of each name.
  members: BTreeMap<(DefId, Sym), MemberId>,
  /// The input objects their own package applies `core`'s `@oneOf` to, in id order.
  one_of: Vec<DefId>,
  /// The collections their own package applies both `core`'s `@set` and its `@map` to, in id
  /// order: each takes no value.
  both: Vec<DefId>,
  /// The extern collections, in id order: the collections their own package applies `core`'s
  /// `@extern` to, but for one that applies both. Empty unless the analysis runs under
  /// `Options::extern_collections_as_written`, which keeps their literals that are no collection
  /// literal as written.
  as_written: Vec<DefId>,
  /// Each input object's defaulted fields, each with its default's tree, one run each, in member
  /// order.
  defaulted: Vec<DefaultedField>,
  /// Each input object's required fields, one run each, in member order: each field, and whether
  /// it may be required, a bare nullable type parameter of its input object, required where its
  /// type under the object's arguments is non-null.
  required: Vec<RequiredFlag>,
  /// Each input object that has a defaulted or a required field, with its runs, by `DefId`.
  inputs: Vec<Input>,
  /// The fields each object literal read so far sets, one run each, sorted by the field.
  set_fields: Vec<SetField>,
  /// What is read of each object literal read so far, by its node and the input object it was
  /// read against.
  objects: BTreeMap<ObjectKey, Fields>,
  /// The entries of the input objects that are open, each its field, where its name is written,
  /// and its value once its row is made.
  entries: Vec<ObjectEntry>,
  /// The first source of a supplied package: every source below it is the built-in library's.
  supplied: u32,
  /// Whether what is read now is paid for. A written value and an application each set it where
  /// they are entered, by who writes them: the built-in library's cost nothing, and neither does
  /// anything read for them. What is checked once the walk has ended is always paid for.
  metered: bool,
  /// `Limits::max_value_steps`, and the steps spent: completing values, and reading types and
  /// counting under type arguments.
  values: Counter,
  /// `Limits::max_expression_steps`, and the steps spent evaluating operators in `const { … }`
  /// blocks.
  expr_steps: Counter,
  /// Each member's type read under an instantiation's arguments so far, by the type it is written
  /// with and the instantiation's nullable form: the type rebuilt, `None` for a type that is not
  /// rebuilt, or what stopped the rebuild.
  rebuilds: BTreeMap<RebuildKey, Result<Option<TyId>, Stop>>,
  /// Each non-null instantiation read so far, an environment or a written occurrence's type, by
  /// its id: its nullable form, found once off its arguments.
  nullables: BTreeMap<TyId, TyId>,
  /// What has been read of each node read so far: the rows a node's `kept` slot indexes.
  kept: Vec<Kept>,
  /// Each tree a text of a node of which is kept, by its root node: the one copy of its spelling,
  /// which every text kept of its nodes is a run of.
  spellings: BTreeMap<u32, Spelling>,
  /// Where each spelling kept grew, each sequence of it that is not UTF-8 one U+FFFD: the offset in
  /// its root's span just past the sequence, and how much longer the copy is up to there; one run
  /// for each spelling, in offset order.
  growths: Vec<Growth>,
  /// Every integer's magnitude converted so far.
  magnitudes: Vec<u8>,
  /// The limbs of the decimal integer being converted.
  limbs: Vec<u32>,
  /// The text being cooked, or a spelling that is not UTF-8 being copied as UTF-8.
  scratch: String,
  /// The bytes of the list being read as a `bytes` value.
  octets: Vec<u8>,
  /// Each node read as a `bytes` value, by its index and what the heads under it are read under:
  /// its bytes, or why it is none, and what its reading spent.
  byte_strings: BTreeMap<NodeRead, KeptBytes>,
  /// Each string node read as a `char` under `Options::char_from_string`, by its index: the one
  /// character it decodes to, or `None` for any other length or a spelling the decoder refuses.
  char_strings: BTreeMap<u32, Option<char>>,
  /// What making the current tree has still to do.
  stack: Vec<Task>,
  /// The rows made of the values that are open, lists, sets, maps and input objects, each one's
  /// after it.
  items: Vec<ValueId>,
  /// Beside each of `items`, the row's identity, when it has one, and its node.
  idents: Vec<Identity>,
  /// The entries of the map being closed, each a key and its value.
  pairs: Vec<(ValueId, ValueId)>,
  /// The identities of the set or the map being searched, rendered.
  key_bytes: Vec<u8>,
  /// Each element or key of the set or the map being searched that has an identity: its run of
  /// `key_bytes`, and its node.
  keyed: Vec<Keyed>,
  /// Each element or key held twice, and the first that holds it: their nodes.
  twice: Vec<Twice>,
  /// The children of the list being opened.
  children: Vec<u32>,
  /// The segments of the path being kept.
  syms: Vec<Sym>,
  /// Each directive's arguments that an application leaving them out does something about: one
  /// run per directive, in member order.
  listed: Vec<Listed>,
  /// Each directive that has such arguments, with its run of `listed`, by `DefId`: what an
  /// application looks its directive's run up by.
  runs: Vec<DirectiveRun>,
  /// Each default counted so far, by what it is read as: its count.
  counts: BTreeMap<Reading, Count>,
  /// The counts, by the same key, made under a type their default is not written against whose
  /// copy does not fit it.
  unfit: BTreeSet<Reading>,
  /// For each judged count in `unfit` whose failure met a suffixed number mismatch, the earliest
  /// failing suffixed literal and its expected type, so generic reports carry the wrong-type help.
  mismatches: BTreeMap<Reading, SuffixedMismatch>,
  /// What the count being made has still to count: nodes, and reads of other counts.
  counting: Vec<Counted>,
  /// The defaults the count being made is counting: the one asked for first, and each later one
  /// read by the one before it.
  frames: Vec<Frame>,
  /// Whether the count being made has met itself already: its first meeting alone reports.
  met: bool,
  /// Each input field's default listed, by its tree, with the field and its input object: what a
  /// cycle of defaults is reported at.
  cycled: BTreeMap<u32, (MemberId, DefId)>,
  /// The fields a cycle of defaults has been reported at, each once.
  cycles: BTreeSet<MemberId>,
  /// The identities of the elements or the keys of the sets and the maps a judged count is
  /// searching, by slot.
  held: Vec<HeldSlot>,
  /// Each set or map literal a judged count searched for an element or a key held twice, by its
  /// node and the type its identities were read against: whether it holds each once.
  searched: BTreeMap<SearchKey, bool>,
  /// The generic definition whose values the walk is making, when it is in one: a type, or a
  /// directive.
  owner: Option<DefId>,
  /// Whether the walk is in a contribution the orphan rule refuses, or in an application it
  /// refuses: what is written there is coerced where it is written, and recorded for none.
  refusing: bool,
  /// The applications that contributions of generic definitions the orphan rule refuses write,
  /// and those it refuses in the root package's extensions of built-ins, sorted, as
  /// [`list_refused`](Self::list_refused) finds them.
  refused_applications: Vec<ApplicationId>,
  /// The direct members that contributions of generic definitions the orphan rule refuses write,
  /// sorted, as [`list_refused`](Self::list_refused) finds them.
  refused_members: Vec<MemberId>,
  /// Each value of a generic definition whose type names its type parameters, but not a whole
  /// `null` no instantiation takes, and each argument an application in it leaves out whose type is
  /// a bare nullable type parameter of it, but not a collection's key or element, in the walk's
  /// order, and so by its definition: what each closed instantiation of it checks, a type's written
  /// or a directive's applied.
  recorded: Vec<Recorded>,
  /// What the rows recorded under each closed instantiation's definition come to under its
  /// arguments, by the instantiation's nullable form.
  checked: BTreeMap<TyId, Checked>,
  /// Cached expanded enum-alias prefix verdict per written `RawPath` row.
  enum_aliases: BTreeMap<u32, EnumAlias>,
  /// The literal row of each typed object a custom scalar keeps, by its row of the typed objects.
  typed_literals: BTreeMap<u32, u32>,
  /// Lazily initialized bare-alias expander for generic aliases used as qualified enum prefixes.
  bare_aliases: Option<crate::graphqlx::instantiate::BareAliases>,
  /// The nullable form of each closed instantiation of a generic definition that a type occurrence
  /// a supplied package writes has, or, an occurrence of a type alias, makes, read before the walk:
  /// the types `instantiations` reads at type occurrences, checking the rows recorded under each
  /// one's definition, when it records any, where it is written. A written object literal of one of
  /// them leaves a copy that does not fit to that check; of any other type it reports the copy
  /// itself.
  written: BTreeSet<TyId>,
  /// What the occurrences of type aliases supplied packages write make, read with `written`.
  expansions: Expansions,
  /// Each count that does not fit that a report already owns (W:979): the copy a written object
  /// literal reports and each count beneath it that does not fit, as [`claim`](Self::claim) finds
  /// them, and each count beneath the default an application reports. The check of a derived
  /// instantiation passes over a row whose value, counted against the type it takes there, is one
  /// of them.
  owned_counts: BTreeSet<Reading>,
  /// Each judged count that does not fit because a count it reads does not, with each such count:
  /// what a report that owns the first owns too.
  beneath: BTreeMap<Reading, Vec<Reading>>,
  /// Each count whose counts beneath it were claimed: an application's report of the same default
  /// claims them once, however many applications leave it out.
  claimed: BTreeSet<Reading>,
  /// The rows of every count a copy was made of, charged or not.
  paid: u64,
  /// The rows made of copies: what `paid` is when the phase ends, since a copy and its count are
  /// told by one classifier.
  copied: u64,
  /// How many levels of list each list type read so far is, and the type under them: what a lone
  /// value's count reads.
  levels: BTreeMap<TyId, ListLevels>,
  /// The list types whose levels are being read.
  chain: Vec<TyId>,
  /// Evaluated constants and constant copy caches (`None` when the program declares no constant).
  constants: Option<Box<Constants>>,
  /// Each definition's type with its own type parameters for its arguments, for those whose values
  /// write a head that names one.
  own_types: BTreeMap<DefId, TyId>,
  /// What satisfaction is keyed on.
  keys: Keys,
  /// Whether each object type asked about implements an interface, by the two, both nullable, or
  /// what stopped the answer.
  implementing: BTreeMap<(TyId, TyId), Result<bool, Stop>>,
  /// The members of unions chosen so far.
  choices: Choices,
  /// What the paths read as types where an interface's value or a union's is expected name and
  /// make.
  paths: Paths,
  /// Whether [`Coercion::written`] holds every type that is written: nothing asks it of a
  /// definition that grows before, and nothing is added to it after.
  written_whole: bool,
  /// What is known of types' defaults, and of the literals that lean on them.
  defaults: Defaults,
  /// The defaults written under a type parameter, and what their own definitions judge of them.
  generic_defaults: GenericDefaults,
  /// How many times a `resource-limit` was asked for, said or said there before: what tells whether
  /// a constant's own rows said the limit that stopped its value.
  limits_said: u32,
  /// Evaluated constant expressions and caches (`None` when the program evaluates no expression).
  exprs: Option<Box<ExprState>>,
  /// True during the post-walk instantiation checks (`instantiations()` and `derived()`), when
  /// expression evaluation charges `max_expression_steps` and keeps nothing.
  checking_instantiations: bool,
}

impl<'p> Coercion<'_, 'p, '_> {
  /// The values of `member`: its default, then each of its applications' arguments.
  fn member(&mut self, member: MemberId) {
    if let Some(&tree) = self.raw.defaults.get(&member) {
      let ty = self.member_type(member);
      let reading = self.written_reading(tree, ty);
      let opens = self.is_of_empties(tree);
      // A default no instantiation takes is refused as it is made, once, and recorded nowhere: this
      // declaration owns every copy of it.
      if let Some(value) = self.value(reading, Mode::Written(Site::Default), opens) {
        self.builder.set_member_default(member, value);
      }
      // A generic directive's argument's default is judged otherwise where an application leaves
      // the argument out, under that application's type arguments, and is recorded nowhere.
      let argument = self
        .owner
        .is_some_and(|owner: DefId| self.builder.def_kind(owner) == Some(DefKind::Directive));
      if !argument && !self.owned(member, reading) {
        self.record(reading, Site::Default);
      }
    }
    let count = self.builder.member_applications(member).len();
    for at in 0..count {
      if let Some(&application) = self.builder.member_applications(member).get(at) {
        self.application(application);
      }
    }
  }

  /// The value of `def`'s own default, when it writes one, against `def`'s own type, non-null. One
  /// a GraphQL built-in that the root package replaces writes is refused: its default is the
  /// language's.
  fn own_default(&mut self, def: DefId) {
    let Some(&tree) = self.raw.def_defaults.get(&def) else {
      return;
    };
    let reading = self.definition_reading(def, tree);
    if self.builder.def_origin(def) == Some(Origin::BuiltIn) {
      if let Some(value) = self.refused_default(def, reading) {
        self.builder.set_def_default(def, value);
      }
      return;
    }
    let opens = self.is_of_empties(tree);
    if let Some(value) = self.value(reading, Mode::Written(Site::Default), opens) {
      self.builder.set_def_default(def, value);
    }
    if !self.refused_everywhere(tree, reading.ty()) {
      self.record(reading, Site::Default);
    }
  }

  /// The default `tree` that `def` writes of its own, as it is read where it is written: against
  /// `def`'s type with its own type parameters, non-null.
  fn definition_reading(&mut self, def: DefId, tree: u32) -> Reading {
    let own = self.own_type(def);
    let ty = self.builder.intern_nullness(own, true);
    self.reading(tree, Some(ty), Some(own))
  }

  /// The one unresolved row of `reading`, a default that `def`, a GraphQL built-in the root package
  /// replaces, writes of its own, reported where it is written.
  fn refused_default(&mut self, def: DefId, reading: Reading) -> Option<ValueId> {
    let RawTree { root, source, .. } = self.raw_tree(reading.read())?;
    let node = self.raw.nodes.get(root as usize).copied()?;
    let at = Location::new(source, node.span);
    let id = self.builder.push_value(at, true);
    if let Some(ty) = reading.ty() {
      self.builder.set_value_ty(id, ty);
    }
    self.path(id, node.kind);
    let (code, label) = Site::Default.refusal();
    self.reporter.report(
      Diagnostic::builder(code, at)
        .message(format!(
          "`{}` replaces a GraphQL built-in scalar, which declares no default of its own",
          Excerpt(self.builder.def_name(def))
        ))
        .primary_label(label)
        .help("a built-in scalar's default is the language's: remove this one")
        .build(),
    );
    Some(id)
  }

  /// The type `member` is written with, as instantiation typed it, and whether it is written
  /// non-null.
  fn member_occurrence(&self, member: MemberId) -> MemberOccurrence {
    let occurrence = self
      .builder
      .member_ty(member)
      .and_then(|ty: TypeExprId| self.builder.occurrence(ty));
    match occurrence {
      Some(occurrence) => MemberOccurrence {
        ty: occurrence.ty,
        non_null: occurrence.non_null
          || occurrence
            .ty
            .is_some_and(|ty: TyId| self.builder.ty_non_null(ty)),
      },
      None => MemberOccurrence {
        ty: None,
        non_null: false,
      },
    }
  }

  /// The type `member` is written with, as instantiation typed it.
  fn member_type(&self, member: MemberId) -> Option<TyId> {
    self.member_occurrence(member).ty
  }

  /// What `member`'s value takes read under no type arguments: the type it is written with, as
  /// instantiation typed it, and its `!`, nothing rebuilt.
  fn written_expected(&self, member: MemberId) -> Expected {
    let MemberOccurrence { ty, non_null } = self.member_occurrence(member);
    Expected {
      ty,
      rebuilt: false,
      non_null,
    }
  }

  /// The type `member`'s value takes under `env`, when it is given: a named type of `owner`, the
  /// member's own definition, whose arguments the member's type is read under. A type written
  /// closed, or with no `env`, is the type as instantiation typed it, with the `!` it is written
  /// with; one that names `owner`'s parameters is rebuilt with `env`'s arguments in their place,
  /// charged as the meter says, a step of `Limits::max_value_steps` for its root and one for each
  /// argument or element of a node rebuilt, each new type completed as an occurrence's is, with its
  /// own `!`. A rebuild is remembered by the written type and `env`'s nullable form, whose
  /// arguments are its own, what stopped it included: a second costs nothing.
  fn under(&mut self, member: MemberId, env: Option<ObjEnv>) -> Result<Expected, Stop> {
    let unbuilt = self.written_expected(member);
    let (
      Some(written),
      Some(ObjEnv {
        ty: env,
        def: owner,
      }),
    ) = (unbuilt.ty, env)
    else {
      return Ok(unbuilt);
    };
    if self.builder.ty_closed(written) {
      return Ok(unbuilt);
    }
    if !self.is_named(env, owner) {
      return Ok(unbuilt);
    }
    Ok(match self.rebuilt(written, env, owner)? {
      Some(ty) => Expected {
        ty: Some(ty),
        rebuilt: true,
        non_null: self.builder.ty_non_null(ty),
      },
      None => unbuilt,
    })
  }

  /// `written`, a type that names type parameters of `owner`, with the arguments of `env`, a named
  /// type of `owner`, in their place: rebuilt the first time it is asked, charged as the meter
  /// says, a step of `Limits::max_value_steps` for the root and one for each argument or element of
  /// a node rebuilt, and remembered by `written` and `env`'s nullable form, what stopped it
  /// included. `None` when it names no parameter of `owner`. A rebuild remembered reads none of
  /// `env`'s arguments.
  fn rebuilt(&mut self, written: TyId, env: TyId, owner: DefId) -> Result<Option<TyId>, Stop> {
    let nullable = self.nullable(env, owner);
    let key = RebuildKey {
      written,
      instantiation: nullable,
    };
    if let Some(&made) = self.rebuilds.get(&key) {
      return made;
    }
    let made = self.types.derived.rebuild(
      self.builder,
      &mut self.values,
      !self.metered,
      written,
      nullable,
      owner,
    );
    self.rebuilds.insert(key, made);
    made
  }

  /// The nullable form of `ty`, a named type of `def`: itself when it is nullable; otherwise
  /// found off its arguments the first time it is asked, once for each distinct non-null type,
  /// and remembered by its id. A named type's nullable form is interned before its non-null one,
  /// so it is found.
  fn nullable(&mut self, ty: TyId, def: DefId) -> TyId {
    if !self.builder.ty_non_null(ty) {
      return ty;
    }
    if let Some(&found) = self.nullables.get(&ty) {
      return found;
    }
    let builder: &ModelBuilder = &*self.builder;
    let found = builder
      .find_named(def, builder.ty_args(ty), false)
      .unwrap_or(ty);
    self.nullables.insert(ty, found);
    found
  }

  /// Lists what the contributions of each generic definition that the orphan rule refuses write,
  /// as `rules::accepted` answers, each sorted: each application of a contribution it refuses
  /// whole, and each it refuses in the root package's extension of a built-in, as
  /// `rules::accepts_application` answers; and each direct member of a contribution it refuses,
  /// whose arguments and applications are refused with it. A definition of no type parameter
  /// records nothing, and lists nothing. One look at each contribution of each generic definition,
  /// before the walk.
  fn list_refused(&mut self) {
    let model = self.builder.so_far();
    let mut applications: Vec<ApplicationId> = Vec::new();
    let mut members: Vec<MemberId> = Vec::new();
    for index in 0..self.builder.def_count() {
      let def = DefId::new(index);
      if self.builder.type_param_count(def) == 0 {
        continue;
      }
      for part in model.def(def).contributions() {
        let judged = accepted(model, self.sources, def, &part);
        for &application in part.applications() {
          if !accepts_application(model, self.meanings, judged, application) {
            applications.push(application);
          }
        }
        if judged == Accepted::Refused {
          members.extend(part.members());
        }
      }
    }
    applications.sort_unstable();
    members.sort_unstable();
    self.refused_applications = applications;
    self.refused_members = members;
  }

  /// Whether `application` is one the orphan rule refuses, as
  /// [`list_refused`](Self::list_refused) found: nothing it writes is recorded.
  fn refused_application(&self, application: ApplicationId) -> bool {
    self
      .refused_applications
      .binary_search(&application)
      .is_ok()
  }

  /// Whether a contribution the orphan rule refuses wrote `member`, a direct member of a generic
  /// definition, as [`list_refused`](Self::list_refused) found: nothing it writes is recorded, its
  /// default among them, so no check at an instantiation holds a row of that default. The walk
  /// records by this answer, and a written object literal leaves its copy of a default to such a
  /// check by it too: one answer for both.
  fn refused_member(&self, member: MemberId) -> bool {
    self.refused_members.binary_search(&member).is_ok()
  }

  /// Records `reading`, a value written at `site` in the definition the walk is in, when that is a
  /// generic definition and the reading names its type parameters, by its type or by what its heads
  /// are read under: each closed instantiation of it checks the value, a type's written or a
  /// directive's applied. One no instantiation takes is refused instead, and never recorded: its
  /// callers ask first, as [`refused_everywhere`](Self::refused_everywhere) says. Nor is anything a
  /// contribution the orphan rule refuses writes, nor an application it refuses, as `refusing`
  /// says; nor a value lowering refused, which fits every type and was reported where it is
  /// written: checking it could only spend steps.
  fn record(&mut self, reading: Reading, site: Site) {
    let (Some(def), false) = (self.owner, self.refusing) else {
      return;
    };
    if self.is_open(reading) && !self.refused_tree(reading.tree()) {
      self.recorded.push(Recorded {
        def,
        owed: Owed::Value(OwedValue { reading, site }),
      });
    }
  }

  /// Records `argument`, which the application `application` leaves out with no default, its
  /// type there `ty`, when the walk is in a generic definition and `ty` is a bare nullable type
  /// parameter of it: whether the argument is required is each instantiation's to say, and each
  /// closed instantiation of the definition checks it, a type's written or a directive's applied.
  /// A collection's key or element is never recorded: every instantiation makes it non-null, so
  /// [`forced`](Self::forced) finds it first, and the application's own mistake is reported once.
  /// Nor is an argument an application the orphan rule refuses leaves out, as `refusing` says.
  fn owe(&mut self, application: ApplicationId, argument: MemberId, ty: Option<TyId>) {
    let (Some(def), Some(ty), false) = (self.owner, ty, self.refusing) else {
      return;
    };
    let param = matches!(
      self.builder.ty_shape(ty),
      Some(Shape::Param(TypeParamRef { def: named, .. })) if named == def
    );
    if param && !self.builder.ty_non_null(ty) {
      self.recorded.push(Recorded {
        def,
        owed: Owed::Omitted(OmittedArgument {
          application,
          argument,
          ty,
        }),
      });
    }
  }

  /// Lists [`Coercion::written`], before the walk: for each type occurrence in id order whose type
  /// is a closed named type of a generic definition, written by a supplied package, that type's
  /// nullable form; and that of each closed instantiation an occurrence of a type alias makes, as
  /// [`Coercion::expansions`], listed here, holds them. The same types `instantiations` reads at
  /// type occurrences, by the same test. One look at each occurrence, and one at the nullable form
  /// of each distinct non-null type, as `instantiation` makes: linear in the occurrences and in
  /// what those of type aliases make, and paid as the walk over them is, by the source that wrote
  /// them.
  fn list_written(&mut self) {
    for index in 0..self.builder.type_expr_count() {
      let Some(occurrence) = self.builder.occurrence(TypeExprId::new(index)) else {
        continue;
      };
      let (Written::Named(def), Some(ty)) = (occurrence.written, occurrence.ty) else {
        continue;
      };
      if occurrence.location.source() < self.supplied
        || self.builder.type_param_count(def) == 0
        || !self.builder.ty_closed(ty)
        || !self.is_named(ty, def)
      {
        continue;
      }
      let nullable = self.nullable(ty, def);
      self.written.insert(nullable);
    }
    self.expansions = Expansions::of(self.builder.so_far(), self.supplied);
    for at in 0..self.expansions.len() {
      let Some(Expanded { def, ty, .. }) = self.expansions.get(at) else {
        break;
      };
      if self.builder.ty_closed(ty) {
        let nullable = self.nullable(ty, def);
        self.written.insert(nullable);
      }
    }
  }

  /// Whether a written object literal of the input object `def`, made against `ty`, may leave a
  /// copy that does not fit under `ty`'s arguments to the check where `ty` is written: when a type
  /// occurrence a supplied package writes has `ty`, in either nullness. It leaves that check only
  /// the copy of a default the check records: a default a contribution the orphan rule refuses
  /// writes is recorded for none, as [`refused_member`](Self::refused_member) says, and its copy is
  /// reported at the literal. One look at `ty`'s nullable form and one search of
  /// [`Coercion::written`], asked once for each literal, at its first such copy, whose count the
  /// literal paid for.
  fn checked_where_written(&mut self, ty: Option<TyId>, def: DefId) -> bool {
    let Some(ty) = ty else {
      return false;
    };
    let nullable = self.nullable(ty, def);
    self.written.contains(&nullable)
  }

  /// Checks the rows recorded under each generic definition at each closed instantiation of it a
  /// supplied package writes: every type occurrence of a type in id order, then every application
  /// of a directive in id order. One verdict for each instantiation, both nullnesses sharing it,
  /// is made the first time it is asked and kept, and each occurrence, or application, of one
  /// whose verdict fails or that a limit stopped is reported once. So is each closed instantiation
  /// an occurrence of a type alias makes, which reports the first that fails, in its expansion's
  /// order.
  fn instantiations(&mut self) {
    if self.recorded.is_empty() {
      return;
    }
    let mut walk: Derived<(DefId, Checked)> = self.expansions.walk();
    // Whether something an occurrence of a type alias read so far makes failed: until then, no
    // such occurrence has anything to report.
    let mut failed = false;
    for index in 0..self.builder.type_expr_count() {
      let id = TypeExprId::new(index);
      let Some(occurrence) = self.builder.occurrence(id) else {
        continue;
      };
      let Some(ty) = occurrence.ty else {
        continue;
      };
      let at = occurrence.location;
      match occurrence.written {
        Written::Named(def) => self.instantiation(at, def, ty),
        Written::Alias(alias) => {
          let of = AliasUse {
            alias,
            ty,
            written: dense(occurrence.args.len()),
          };
          failed |= self.check_made(id);
          if !failed || at.source() < self.supplied {
            continue;
          }
          // Each instantiation it makes was judged here, or at the occurrence before it that makes
          // it first.
          match self.first_failed(&mut walk, of) {
            Some((def, Checked::Unfit(unfit))) => self.report_unfit(at, def, unfit),
            Some((def, Checked::Stopped(stop))) => self.report_unchecked(at, def, stop),
            Some((_, Checked::Fits)) | None => {}
          }
        }
        Written::Param(_) | Written::List(_) | Written::Unresolved => {}
      }
    }
    for index in 0..self.builder.application_count() {
      let application = ApplicationId::new(index);
      let (
        Some(Applied {
          directive: Resolution::Resolved(def),
          at,
          ..
        }),
        Some(ty),
      ) = (
        self.builder.applied(application),
        self.builder.application_ty(application),
      )
      else {
        continue;
      };
      self.instantiation(at, def, ty);
    }
  }

  /// The first instantiation the occurrence `of` of a type alias makes whose own verdict, made
  /// already, fails, or that a limit stopped: its definition, and the verdict.
  fn first_failed(
    &self,
    walk: &mut Derived<(DefId, Checked)>,
    of: AliasUse,
  ) -> Option<(DefId, Checked)> {
    let model = self.builder.so_far();
    let first = walk.expansion(model, of, |made: TyId| {
      let TyKind::Named(NamedTy { def, .. }) = model.ty(made).kind() else {
        return None;
      };
      let verdict = *self
        .checked
        .get(self.nullables.get(&made).unwrap_or(&made))?;
      (!matches!(verdict, Checked::Fits)).then_some((def, verdict))
    });
    first.map(|(_, found): (TyId, (DefId, Checked))| found)
  }

  /// Judges each closed instantiation that `id`, an occurrence of a type alias, is the first to
  /// make, as one an occurrence writes, and answers whether one is refused, or stopped by a limit.
  fn check_made(&mut self, id: TypeExprId) -> bool {
    let mut failed = false;
    for at in self.expansions.first_at(id) {
      let Some(Expanded { def, ty, .. }) = self.expansions.get(at) else {
        break;
      };
      if self.builder.ty_closed(ty) {
        failed |= !matches!(self.check_instantiation_verdict(def, ty), Checked::Fits);
      }
    }
    failed
  }

  /// Checks one closed instantiation `ty` of `def` against `self.recorded`, reusing `self.checked`
  /// without reporting.
  fn check_instantiation_verdict(&mut self, def: DefId, ty: TyId) -> Checked {
    let start = self
      .recorded
      .partition_point(|row: &Recorded| row.def < def);
    let end = self
      .recorded
      .partition_point(|row: &Recorded| row.def <= def);
    if start >= end {
      return Checked::Fits;
    }
    let nullable = self.nullable(ty, def);
    match self.checked.get(&nullable).copied() {
      Some(verdict) => verdict,
      None => {
        let verdict = self.check(def, nullable, start, end);
        self.checked.insert(nullable, verdict);
        verdict
      }
    }
  }

  /// Checks what `def` records under `ty`, written at `at`, when a supplied package writes it, `ty`
  /// is a closed named type of `def`, and `def` records anything: the verdict of `ty`'s nullable
  /// form, made the first time it is asked and kept, and its one report at `at`.
  fn instantiation(&mut self, at: Location, def: DefId, ty: TyId) {
    if at.source() < self.supplied || !self.builder.ty_closed(ty) || !self.is_named(ty, def) {
      return;
    }
    match self.check_instantiation_verdict(def, ty) {
      Checked::Fits => {}
      Checked::Unfit(unfit) => self.report_unfit(at, def, unfit),
      Checked::Stopped(stop) => self.report_unchecked(at, def, stop),
    }
  }

  /// What the rows recorded at `start..end`, all `def`'s, come to under `ty`, a closed
  /// instantiation of `def`: each in turn, a step paid before it is asked, its type read under
  /// `ty`'s arguments, until one does not hold. A default read there as its own definition judges
  /// it is passed over. A value's count is judged under that type, and an
  /// argument left out holds where that type is nullable. A count that meets itself is judged as an
  /// exact one is, by what it reached: the cycle is reported where the count meets itself, and no
  /// value that does not fit is passed for it. A step that cannot be paid, a count past the budget
  /// and a type that cannot be built stop the check.
  fn check(&mut self, def: DefId, ty: TyId, start: usize, end: usize) -> Checked {
    for row in start..end {
      let Some(recorded) = self.recorded.get(row).copied() else {
        break;
      };
      if !self.charge(1) {
        return Checked::Stopped(CoerceStop::ValueSteps);
      }
      let reading = match recorded.owed {
        Owed::Value(OwedValue { reading, .. }) => match self.read_under(reading, ty, def) {
          Ok(Some(under)) => under,
          Ok(None) => continue,
          Err(stop) => return Checked::Stopped(CoerceStop::from_stop(stop)),
        },
        // Required where the arguments make its type non-null.
        Owed::Omitted(OmittedArgument { ty: written, .. }) => {
          match self.rebuilt(written, ty, def) {
            Ok(Some(under)) if self.builder.ty_non_null(under) => {
              return Checked::Unfit(UnfitRow {
                row: dense(row),
                reading: None,
              });
            }
            Ok(_) => continue,
            Err(stop) => return Checked::Stopped(CoerceStop::from_stop(stop)),
          }
        }
      };
      // As its own definition reads it, a default is that definition's to judge and to report.
      if self.judged_by_definition(reading) {
        continue;
      }
      match self.count(FrameKey::Default(reading), true) {
        Count::Rows(_) | Count::Poisoned | Count::Counting => {
          if self.unfit.contains(&reading) {
            return Checked::Unfit(UnfitRow {
              row: dense(row),
              reading: Some(reading),
            });
          }
        }
        Count::Past => return Checked::Stopped(CoerceStop::ValueSteps),
        Count::PastExpr => return Checked::Stopped(CoerceStop::ExpressionSteps),
        Count::Unbuilt(limit) => return Checked::Stopped(CoerceStop::Built(limit)),
      }
    }
    Checked::Fits
  }

  /// How a report at a use of an instantiation of `def` begins: a type instantiated there, or a
  /// directive applied there.
  fn used(&self, def: DefId) -> String {
    let named = DefName::of(self.builder, def);
    let verb = if named.is_directive() {
      "applied"
    } else {
      "instantiated"
    };
    format!("`{named}` is {verb} here")
  }

  /// Reports, at `at`, a use of an instantiation of `def`, the row recorded at `row` that the
  /// instantiation's type arguments refuse: a value that does not fit the type they give it, with
  /// the code of the site it is written at, labelled at the value; or an argument an application
  /// leaves out that they make required, labelled at the application and at the argument's
  /// declaration.
  fn report_unfit(&mut self, at: Location, def: DefId, unfit: UnfitRow) {
    let Some(recorded) = self.recorded.get(unfit.row as usize).copied() else {
      return;
    };
    let used = self.used(def);
    match recorded.owed {
      Owed::Value(OwedValue { site, .. }) => {
        if let Some(reading) = unfit.reading {
          self.report_value(at, &used, reading, site);
        }
      }
      Owed::Omitted(OmittedArgument {
        application,
        argument,
        ..
      }) => self.report_omitted(at, &used, application, argument),
    }
  }

  /// Reports, at `at`, a use `used` says begins the report with, that the value `reading`, written
  /// at `site`, does not fit the type the use's type arguments give it: with the site's code,
  /// labelled at the value; or `missing-default`, when a literal of it leaves out a field that has
  /// no default there.
  fn report_value(&mut self, at: Location, used: &str, reading: Reading, site: Site) {
    let Some(RawTree { root, source, .. }) = self.raw_tree(reading.read()) else {
      return;
    };
    let Some(node) = self.raw.nodes.get(root as usize).copied() else {
      return;
    };
    if self.report_counted_missing(at, &format!("{used} with type arguments"), reading, None) {
      return;
    }
    let message = format!(
      "{used} with type arguments under which `{}`, a value it holds, does not fit the type it \
       takes",
      Excerpt(self.raw.text(source, node.span))
    );
    let (code, label) = site.refusal();
    let mut report = Diagnostic::builder(code, at)
      .message(message)
      .primary_label(label)
      .label(Location::new(source, node.span), "this value");
    if let Some(help) = self.suffixed_mismatch_help(reading) {
      report = report.help(help);
    }
    self.reporter.report(report.build());
  }

  /// Reports, at `at`, a use `used` says begins the report with, that `argument`, which the
  /// application `application` leaves out, is required under the use's type arguments:
  /// `missing-required-directive-argument`, as the application would be under them, labelled at
  /// the application and at the argument's declaration.
  fn report_omitted(
    &mut self,
    at: Location,
    used: &str,
    application: ApplicationId,
    argument: MemberId,
  ) {
    let Some(Applied {
      directive: resolution,
      at: path,
      ..
    }) = self.builder.applied(application)
    else {
      return;
    };
    let directive: &[u8] = match resolution {
      Resolution::Resolved(def) => self.builder.def_name(def),
      _ => b"",
    };
    let name: &[u8] = match self.builder.member_name(argument) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    let message = format!(
      "{used} with type arguments under which `@{}` requires its argument `{}`, and an \
       application it holds leaves it out",
      Excerpt(directive),
      Excerpt(name)
    );
    let mut report = Diagnostic::builder(schema::MISSING_REQUIRED_DIRECTIVE_ARGUMENT, at)
      .message(message)
      .primary_label("missing required directive argument")
      .label(path, "this application leaves it out");
    if let Some(declared) = self.builder.member_location(argument)
      && !declared.is_entire()
    {
      report = report.label(declared, "required here");
    }
    self.reporter.report(report.build());
  }

  /// Reports, at `at`, a use of an instantiation of `def`, that `stop` kept what `def` holds from
  /// being checked under its arguments.
  fn report_unchecked(&mut self, at: Location, def: DefId, stop: CoerceStop) {
    let named = DefName::of(self.builder, def);
    let verb = if named.is_directive() {
      "applied"
    } else {
      "instantiated"
    };
    let message = match stop {
      CoerceStop::ValueSteps => Message {
        text: format!(
          "the values `{named}` holds could not be checked under the type arguments it is {verb} \
           with here within `Limits::max_value_steps`, {}, the steps the analysis may take to \
           complete values",
          self.values.max()
        ),
        help: Cow::Borrowed(
          "raise the limit with `Limits::with_max_value_steps`, or instantiate fewer types",
        ),
      },
      CoerceStop::ExpressionSteps => Message {
        text: format!(
          "the constant expressions `{named}` holds could not be checked under the type arguments \
           it is {verb} with here within `Limits::max_expression_steps`, {}, the steps evaluating \
           constant expressions may take",
          self.expr_steps.max()
        ),
        help: Cow::Borrowed(
          "raise the limit with `Limits::with_max_expression_steps`, or instantiate fewer types",
        ),
      },
      CoerceStop::Built(limit) => self.stopped(
        Stop::Built(limit),
        &format!("a value `{named}` holds takes"),
      ),
    };
    self.coerce_limit(at, stop, message);
  }

  /// Whether `ty` is a named type of `def`.
  fn is_named(&self, ty: TyId, def: DefId) -> bool {
    matches!(self.builder.ty_shape(ty), Some(Shape::Named(named)) if named == def)
  }

  /// Whether the type `member`, of `owner`, is written with is a bare nullable type parameter of
  /// `owner`: a member that may be required, as its type under an instantiation's arguments says.
  fn bare_param(&self, member: MemberId, owner: DefId) -> bool {
    let MemberOccurrence { ty, non_null } = self.member_occurrence(member);
    !non_null
      && matches!(
        ty.and_then(|ty: TyId| self.builder.ty_shape(ty)),
        Some(Shape::Param(TypeParamRef { def, .. })) if def == owner
      )
  }

  /// The arguments of `application`, in its directive's order: its written run, found by one binary
  /// search, merged with its directive's listed run. A written argument is coerced as written. A
  /// listed one it leaves out is filled with a copy of its default, or, required, reported left
  /// out, each charged first, as the meter says. With no complete type arguments, the listed ones
  /// that may be required are passed over, each run of them at once. Once a charge fails the
  /// application is reported once, at its path, and its written run alone is read on. An
  /// application whose directive did not resolve has no argument.
  fn application(&mut self, application: ApplicationId) {
    let mut written = self
      .raw
      .arguments
      .partition_point(|argument: &RawArgument| argument.application < application);
    let (directive, at) = match self.builder.applied(application) {
      Some(Applied {
        directive: Resolution::Resolved(def),
        at,
        ..
      }) => (Some(def), at),
      _ => (None, Location::entire(0)),
    };
    let (mut listed, end) = directive
      .and_then(|def: DefId| {
        self
          .runs
          .binary_search_by_key(&def, |run: &DirectiveRun| run.directive)
          .ok()
      })
      .and_then(|row: usize| self.runs.get(row).copied())
      .map_or((0, 0), |entry: DirectiveRun| {
        (entry.run.start as usize, entry.run.end as usize)
      });
    self.metered = at.source() >= self.supplied;
    // Its directive's instantiation, when it has one: its arguments are read under it.
    let env = match (directive, self.builder.application_ty(application)) {
      (Some(def), Some(ty)) if self.is_named(ty, def) => Some(ObjEnv { ty, def }),
      _ => None,
    };
    let applying = Applying {
      application,
      at,
      env,
    };
    let mut starved = false;
    // Whether a copy that does not fit under its type arguments is reported: once for it.
    let mut reported = false;
    loop {
      // With no complete type arguments, an argument that may be required is passed over with no
      // step, and a run of them at once: no application walks them for nothing.
      if env.is_none()
        && listed < end
        && let Some(entry) = self.listed.get(listed)
      {
        listed = entry.plain as usize;
      }
      let next_written = self
        .raw
        .arguments
        .get(written)
        .copied()
        .filter(|argument: &RawArgument| argument.application == application);
      let next_listed = if starved || listed >= end {
        None
      } else {
        self.listed.get(listed).copied()
      };
      match (next_written, next_listed) {
        (None, None) => break,
        (Some(argument), None) => {
          self.written_argument(applying, argument);
          written += 1;
        }
        (Some(argument), Some(left)) if argument.argument <= left.argument => {
          if argument.argument == left.argument {
            listed += 1;
          }
          self.written_argument(applying, argument);
          written += 1;
        }
        (_, Some(left)) => {
          listed += 1;
          if !self.left_out(applying, left, &mut reported) {
            starved = true;
          }
        }
      }
    }
  }

  /// Does what `left`, an argument the application `applying` says leaves out, asks, its type read
  /// under the application's type arguments: a copy of its default, as [`ask`](Self::ask) says;
  /// required, a report that it is left out; and one that may be required, a step, then that report
  /// when its type under the arguments is non-null, recorded for each instantiation to check when
  /// that type is a nullable type parameter of the generic definition the walk is in, and passed
  /// over with no step when the application has no complete type arguments. Where that parameter is
  /// a collection's key or element, which every instantiation makes non-null, the argument is
  /// required in each: it is reported at the application, once, and recorded for none. Each is
  /// charged first, as the meter says. A copy under the arguments that does not fit them is
  /// reported at the application, the first of its arguments' copies alone, as `reported` keeps,
  /// and so is a default left absent, its copy holding a copy of itself, whose count reached a node
  /// that does not fit them. Under open type arguments, a copy that is a whole `null` no
  /// instantiation takes does not fit them, and is recorded for none; any other is recorded for
  /// each instantiation to check once it is made, or left absent and judged all the same, and for
  /// none when a budget keeps it from being made, the argument then absent and the application
  /// reported. A copy of a default its declaration refuses, such a `null`, is judged and charged as
  /// any other, but that declaration owns its report, and it is recorded for none. A default
  /// lowering refused is read under no type arguments: its copy is one row of the type the argument
  /// is written with, which fits, and no type is rebuilt for it. Answers `false`, and reports the
  /// application once, when the budget, or `Limits::max_values` for a copy's values, cannot pay, or
  /// when a type the argument takes cannot be built under the arguments.
  fn left_out(&mut self, applying: Applying, left: Listed, reported: &mut bool) -> bool {
    let Applying {
      application,
      at,
      env,
    } = applying;
    let tree = match left.left {
      Left::Default(tree) => tree,
      Left::Required => {
        if !self.charge(1) {
          self.starved(at, Stop::Steps);
          return false;
        }
        self.missing(application, left.argument, at);
        return true;
      }
      Left::Maybe => {
        if env.is_none() {
          return true;
        }
        if !self.charge(1) {
          self.starved(at, Stop::Steps);
          return false;
        }
        return match self.under(left.argument, env) {
          Ok(expected) => {
            if expected.non_null {
              self.missing(application, left.argument, at);
            } else if let Some(forced) = self.forced(expected.ty) {
              // A collection's key or element, non-null in every instantiation: required in each,
              // so the application's own mistake, reported here once and recorded for none.
              self.missing_forced(application, left.argument, at, forced);
            } else {
              // Nullable under type arguments that still name the walk's definition's parameter:
              // required at each instantiation that makes it non-null.
              self.owe(application, left.argument, expected.ty);
            }
            true
          }
          Err(stop) => {
            self.starved(at, stop);
            false
          }
        };
      }
    };
    // A default lowering refused is read under no type arguments, as a written argument lowering
    // refused is: its copy is one row of the type the argument is written with, and no type is
    // rebuilt for it.
    let expected = if self.refused_tree(tree) {
      self.written_expected(left.argument)
    } else {
      match self.under(left.argument, env) {
        Ok(expected) => expected,
        Err(stop) => {
          self.starved(at, stop);
          return false;
        }
      }
    };
    let ty = expected.ty;
    // Its heads name its directive's type parameters, whatever definition the application is on.
    let reading = self.reading(tree, ty, env.map(|env: ObjEnv| env.ty));
    // A default that is its declaration's to report, such a `null`, is judged and charged as any
    // other copy, and reports nothing here.
    let owned = self.owned(left.argument, reading);
    let (rows, fits) = match self.ask(reading, Self::is_judged(reading, expected.rebuilt)) {
      Asked::Copy(CopiedRows { rows, fits }) => (Some(rows), fits),
      // Absent, its copy holding a copy of itself: what its count reached is judged all the same.
      Asked::Absent(AbsentRows { fits }) => (None, fits),
      Asked::Starved => {
        self.starved(at, Stop::Steps);
        return false;
      }
      Asked::ExprStarved => {
        self.starved_expr(at, Asker::Application);
        return false;
      }
      Asked::Full => {
        self.full(at, Asker::Application);
        return false;
      }
      Asked::Unbuilt(limit) => {
        self.starved(at, Stop::Built(limit));
        return false;
      }
    };
    // Recorded for the instantiations only now that the copy is made, or left absent and judged all
    // the same: one a budget kept from being made is absent, and its application was reported. A
    // copy that no instantiation takes is recorded for none either: it is the application's to
    // report, once, or its declaration's.
    if env.is_some() && !self.refused_everywhere(tree, ty) {
      self.record(reading, Site::Default);
    }
    if !fits && !*reported && !owned {
      *reported = true;
      self.unfit_default(at, left.argument, reading);
      // The report owns each count beneath the default's that does not fit, whether or not a copy
      // is made (W:979); the default's own count is this application's omission alone.
      self.claim_beneath(reading);
    }
    let Some(rows) = rows else {
      return true;
    };
    let before = self.builder.value_count();
    if let Some(value) = self.value(reading, Mode::Copied, false) {
      debug_assert_eq!(
        self.builder.value_count().saturating_sub(before),
        rows,
        "a copy makes exactly the rows it was counted to"
      );
      self
        .builder
        .push_application_argument(application, left.argument, None, value);
    }
    true
  }

  /// Lists each directive's arguments that an application leaving them out does something about:
  /// one with a default, with its default's tree; one required, written non-null with no default;
  /// and one that may be required, written as a bare nullable type parameter of the directive with
  /// no default. A later argument of a name an earlier one has is not listed: no application can
  /// write it.
  fn list_arguments(&mut self) {
    let mut names: BTreeSet<Sym> = BTreeSet::new();
    for index in 0..self.builder.def_count() {
      let def = DefId::new(index);
      if self.builder.def_kind(def) != Some(DefKind::Directive) {
        continue;
      }
      let start = dense(self.listed.len());
      names.clear();
      for argument in self.builder.def_members(def) {
        let Some(name) = self.builder.member_name(argument) else {
          continue;
        };
        if !names.insert(name) {
          continue;
        }
        let MemberOccurrence { non_null, .. } = self.member_occurrence(argument);
        let left = match self.raw.defaults.get(&argument).copied() {
          Some(tree) => Left::Default(tree),
          None if non_null => Left::Required,
          None if self.bare_param(argument, def) => Left::Maybe,
          None => continue,
        };
        self.listed.push(Listed {
          argument,
          left,
          plain: start,
        });
      }
      let end = dense(self.listed.len());
      // Each entry's first entry from it on that is not one that may be required, set from the
      // run's end back.
      let mut plain = end;
      for at in (start..end).rev() {
        if let Some(entry) = self.listed.get_mut(at as usize) {
          if !matches!(entry.left, Left::Maybe) {
            plain = at;
          }
          entry.plain = plain;
        }
      }
      if end > start {
        self.runs.push(DirectiveRun {
          directive: def,
          run: PoolRange { start, end },
        });
      }
    }
  }

  /// Lists each input object's fields that an object literal leaving them out does something
  /// about, in member order: each field with a default, with its default's tree, but for a OneOf
  /// input object, whose fields left out are never filled; and each required field, written
  /// non-null with no default, and each that may be required, written as a bare nullable type
  /// parameter of its input object with no default, marked. A later field of a name an earlier one
  /// has is not listed: no literal can set it.
  fn list_fields(&mut self) {
    let mut names: BTreeSet<Sym> = BTreeSet::new();
    for index in 0..self.builder.def_count() {
      let def = DefId::new(index);
      if self.builder.def_kind(def) != Some(DefKind::InputObject) {
        continue;
      }
      let one_of = self.one_of.binary_search(&def).is_ok();
      let defaults = dense(self.defaulted.len());
      let required = dense(self.required.len());
      names.clear();
      for field in self.builder.def_members(def) {
        let Some(name) = self.builder.member_name(field) else {
          continue;
        };
        if !names.insert(name) {
          continue;
        }
        let MemberOccurrence { non_null, .. } = self.member_occurrence(field);
        match self.raw.defaults.get(&field).copied() {
          Some(tree) if !one_of => self.defaulted.push(DefaultedField { field, tree }),
          Some(_) => {}
          None if non_null => self.required.push(RequiredFlag {
            field,
            may_be_required: false,
          }),
          None if self.bare_param(field, def) => self.required.push(RequiredFlag {
            field,
            may_be_required: true,
          }),
          None => {}
        }
      }
      let defaults_end = dense(self.defaulted.len());
      let required_end = dense(self.required.len());
      if defaults_end > defaults || required_end > required {
        self.inputs.push(Input {
          def,
          defaults: PoolRange {
            start: defaults,
            end: defaults_end,
          },
          required: PoolRange {
            start: required,
            end: required_end,
          },
        });
      }
    }
  }

  /// Lists each input field's default listed, by its tree, with the field and its input object:
  /// what a cycle of defaults met while counting is reported at, every frame a read opens being
  /// one of them.
  fn list_cycled(&mut self) {
    for input in &self.inputs {
      let PoolRange { start, end } = input.defaults;
      let run: &[DefaultedField] = self
        .defaulted
        .get(start as usize..end as usize)
        .unwrap_or(&[]);
      for &DefaultedField { field, tree } in run {
        self.cycled.insert(tree, (field, input.def));
      }
    }
  }

  /// The runs of `def`, an input object, when it has any.
  fn input(&self, def: DefId) -> Option<Input> {
    let at = self
      .inputs
      .binary_search_by_key(&def, |input: &Input| input.def)
      .ok()?;
    self.inputs.get(at).copied()
  }

  /// What asking for the default `reading`, where it is left out, does: its count is asked for, and
  /// charged as the meter says. A count made already is read first, a step, as a count's own reads
  /// are, paid before the count is used and apart from the rows a copy then pays; one that cannot
  /// be paid starves the asker. Exact, its rows are charged, all or none, as steps and as values of
  /// `Limits::max_values` alike, the steps asked first, and a copy is made: steps that cannot be
  /// paid starve the asker, and values that cannot leave it full. Past the budget, the asker is
  /// starved; a default that needs itself costs one step and is absent, and makes no value. Steps
  /// its count's reads paid stay spent whatever the copy. `judged` when it is read otherwise than
  /// where it is written: the count then judges whether the copy fits it, and whether what an
  /// absent one's count reached fits it. A default lowering refused is one row, which fits whatever
  /// the type: no count of it is read or made, and its copy's row is charged as every copy's rows
  /// are. Nothing copies a default that leans on types' defaults, an output field's.
  fn ask(&mut self, reading: Reading, judged: bool) -> Asked {
    debug_assert!(
      self
        .raw_tree(reading.read())
        .is_none_or(|tree: RawTree| !tree.leans),
      "an output field's default is copied nowhere"
    );
    let counted = if self.refused_tree(reading.tree()) {
      Count::Rows(1)
    } else {
      if self.counts.contains_key(&reading) && !self.charge(1) {
        return Asked::Starved;
      }
      self.count(FrameKey::Default(reading), judged)
    };
    match counted {
      Count::Rows(rows) => {
        if let Err(budget) = self.charge_rows(rows) {
          return match budget {
            Budget::Steps => Asked::Starved,
            Budget::Values => Asked::Full,
          };
        }
        self.paid = self.paid.saturating_add(u64::from(rows));
        Asked::Copy(CopiedRows {
          rows,
          fits: !self.unfit.contains(&reading),
        })
      }
      Count::Past => Asked::Starved,
      Count::PastExpr => Asked::ExprStarved,
      Count::Unbuilt(limit) => Asked::Unbuilt(limit),
      // A count asked for is never one being made: a count makes no copy and asks for none.
      Count::Poisoned | Count::Counting => {
        if !self.charge(1) {
          return Asked::Starved;
        }
        Asked::Absent(AbsentRows {
          fits: !self.unfit.contains(&reading),
        })
      }
    }
  }

  /// The count of what `key` names: kept once made, by it, and answered as kept when asked again,
  /// its asker having paid for that read ([`ask`](Self::ask)); and made with two stacks of its own,
  /// a frame for each default being counted. A frame counts its tree's written nodes through
  /// [`classify`](Self::classify), as a copy makes them: one row each, a list's elements, a lone
  /// value's levels of list from its type and then the value against the type under them, and the
  /// fields an object literal sets; and for each default an object literal leaves out, a step
  /// charged as the meter says before anything is pushed for it, then a read of that default's
  /// count, or, for a default lowering refused, one row, which fits, with no read and no type
  /// rebuilt for it. A read of a kept count adds its rows; one of a count not kept yet is put back,
  /// to be read when the frame it opens closes.
  ///
  /// A frame with nothing left is exact, kept, and its count handed to the read that opened it, the
  /// one under it on the stack. A verdict is every open frame's, each reading the one above it: a
  /// read of one past the budget, a read that cannot be paid for, and rows that pass `u32::MAX`, or
  /// `Limits::max_value_steps` when what is read is paid for, are past it. So a count past the
  /// budget is never added up further, and an exact one is exact whatever the limit.
  ///
  /// A read of a count being made, or of a poisoned one, poisons the frame that reads it, and
  /// so every frame on the way to it, each when the frame above it ends: its copy would hold a
  /// copy of itself. The read is cut, and nothing more is added to a poisoned frame. A poisoned
  /// frame that is not judged has nothing to judge, and reads nothing more; one that is judged
  /// goes on with what it reaches besides, its reads of defaults whose type is written as it is
  /// passed over, and ends poisoned, what does not fit kept beside it as an exact count's is.
  ///
  /// A count `judged`, against a type its default is not written against, the asker's `ty` a
  /// rebuild made, pays a step for each node before it is scheduled, a frame's root as it is
  /// counted and every other node where its parent pushes it, the fields an object literal sets
  /// all at once before any is looked at; so a verdict that ends the count discards no work it did
  /// not pay for. It judges whether the copy fits: whether each of its nodes takes its type as a
  /// written one would, and each judged count it reads fits; a node whose type names type
  /// parameters, which only an instantiation can judge, fits unless it is a `null` no
  /// instantiation takes, as [`never_null`](Self::never_null) says. A count that is not judged
  /// fits: its default was judged where it is written. A default its declaration refuses is judged
  /// and charged all the same, but what its copy does not fit is that declaration's, and makes no
  /// copy that holds it not fit. What does not fit is kept beside the count.
  fn count(&mut self, key: FrameKey, judged: bool) -> Count {
    if let Some(kept) = self.kept_count(key) {
      return kept;
    }
    debug_assert!(
      self.frames.is_empty(),
      "a count is not entered from one being made, whose entries it would clear"
    );
    self.counting.clear();
    self.frames.clear();
    self.held.clear();
    self.met = false;
    self.open(key, judged, None);
    while let Some(base) = self.frames.last().map(|frame: &Frame| frame.base) {
      self.types.tick();
      let counted = if self.counting.len() > base {
        self.count_entry()
      } else {
        self.close_frame()
      };
      if let Err(stop) = counted {
        self.verdict(stop);
      }
    }
    self.kept_count(key).unwrap_or(Count::Past)
  }

  /// The count kept for `key`, when one is.
  fn kept_count(&mut self, key: FrameKey) -> Option<Count> {
    match key {
      FrameKey::Default(key) => self.counts.get(&key).copied(),
      FrameKey::Constant(entry) => self.constant_count(entry),
      FrameKey::Value(read) => self.kept_read(read).map(|kept: KeptRead| kept.count),
      FrameKey::Choice(key) => self.choice_count(key),
    }
  }

  /// Keeps `count` as the count of what `frame` fills, and what does not fit beside it.
  fn keep(&mut self, frame: &Frame, count: Count) {
    match frame.key {
      FrameKey::Default(key) => {
        self.counts.insert(key, count);
        if !frame.fits {
          self.unfit.insert(key);
          if let Some(mismatch) = frame.mismatch {
            self.mismatches.insert(key, mismatch);
          }
        }
        if let Some(out) = frame.out {
          self.keep_default(key, out);
        }
      }
      FrameKey::Constant(entry) => self.keep_constant(entry, count),
      FrameKey::Value(read) => self.keep_read(read, count),
      FrameKey::Choice(key) => self.keep_choice(key, count),
    }
  }

  /// Counts the entry on top of the count's stack, or fails with the count's verdict.
  fn count_entry(&mut self) -> Result<(), Count> {
    let Some(entry) = self.counting.pop() else {
      return Err(Count::Past);
    };
    match entry {
      Counted::Node(node) => self.count_node(node),
      Counted::Fill(fill) => self.count_fill(fill),
      Counted::Held(HeldCount { start, held, key }) => {
        let Search { once, open } = self.held_once(start, held)?;
        // What a search finds depends on its literal and the type its identities are read against
        // alone, and is kept by the two, unless a constant it read may yet change.
        if let Some(key) = key
          && !open
        {
          self.searched.insert(key, once);
        }
        if !once {
          self.held_unfit(held);
        }
        Ok(())
      }
      Counted::Close(close) => {
        self.close_value(close);
        Ok(())
      }
      Counted::Names(names) => {
        self.count_names(names);
        Ok(())
      }
      Counted::Part(part) => self.count_part(part),
      Counted::Members(members) => self.count_members(members),
      Counted::Try(tried) => self.count_try(tried),
      Counted::Children(children) => self.count_children(children),
      Counted::Open(key) => {
        if self.kept_choice(key).is_none() {
          self.open(FrameKey::Choice(key), false, None);
        }
        Ok(())
      }
    }
  }

  /// Counts `fill`, a read of a default an object literal leaves out: takes the count kept for it,
  /// or puts the read back and opens the default's frame.
  fn count_fill(&mut self, fill: FillCount) -> Result<(), Count> {
    let key = fill.reading;
    if self.evaluating() {
      if self.cut_by_constant(fill, key) {
        return Ok(());
      }
    } else if !fill.judged && self.poisoned() {
      // A poisoned frame makes no copy, and a default its type is written against holds nothing it
      // judges: the read is passed over. While constants are evaluated it is made all the same, so
      // that what a constant is found to read does not turn on the order of the fields.
      return Ok(());
    }
    match self.kept_count(FrameKey::Default(key)) {
      Some(count) => self.take(fill, count),
      None => {
        self.counting.push(Counted::Fill(fill));
        let read = self.fill_read(fill);
        self.open(FrameKey::Default(key), fill.judged, read);
        Ok(())
      }
    }
  }

  /// Closes the frame on top, which has nothing left to count: its count is kept, and a default's
  /// handed to the read that opened it, which was put back under it, unless it was dropped as its
  /// component closed: the read is then made again. A node that opened a constant's frame, a
  /// value's or a choice's was put back as well, and is counted again.
  fn close_frame(&mut self) -> Result<(), Count> {
    let Some(frame) = self.frames.pop() else {
      return Ok(());
    };
    debug_assert_eq!(
      self.held.len(),
      frame.held as usize,
      "a frame leaves no slot of a search behind"
    );
    let done = if frame.poisoned {
      Count::Poisoned
    } else {
      Count::Rows(frame.rows)
    };
    self.keep(&frame, done);
    let stands = self.close_order(&frame);
    match frame.key {
      FrameKey::Default(_) => {
        if stands && let Some(&Counted::Fill(fill)) = self.counting.last() {
          self.counting.pop();
          return self.take(fill, done);
        }
      }
      FrameKey::Constant(_) => self.met = frame.met,
      FrameKey::Value(_) | FrameKey::Choice(_) => {}
    }
    Ok(())
  }

  /// Gives what is counted on top what `fill`, a read of a default, reads: `count`, the count kept
  /// for it, and its value where one is made. A default that would need a copy of itself leaves its
  /// field absent.
  fn take(&mut self, fill: FillCount, count: Count) -> Result<(), Count> {
    let key = fill.reading;
    match count {
      Count::Rows(rows) => {
        self.take_fit(fill, key);
        self.take_value(fill, key);
        self.add_rows(rows)
      }
      // The read is cut: the copy would hold a copy of itself. The count's first meeting reports
      // the cycle.
      Count::Counting => {
        if !self.met {
          self.met = true;
          self.cycle(key);
        }
        self.poison();
        Ok(())
      }
      // One that holds a copy of itself is poisoned, and so is the one that reads it.
      Count::Poisoned => {
        self.take_fit(fill, key);
        self.poison();
        Ok(())
      }
      Count::Past | Count::PastExpr | Count::Unbuilt(_) => Err(count),
    }
  }

  /// A copy that holds one that does not fit does not fit, but for one whose declaration refuses
  /// it, which owns that: what `fill` reads by `key` says so to the default counted on top.
  fn take_fit(&mut self, fill: FillCount, key: Reading) {
    if !fill.owned && self.unfit.contains(&key) {
      self.misfit_by(key);
    }
  }

  /// Opens a frame for what `key` names, judged when `judged`, `read` being the read of it that
  /// opens it, where a cycle may be labelled by it: it is being counted from now on, and its root
  /// is the next entry counted, and for a choice the first of the members. While constants are
  /// evaluated, and for a constant's value at any
  /// time, its value is made too.
  fn open(&mut self, key: FrameKey, judged: bool, read: Option<ReadAt>) {
    let met = self.met;
    let opened = self.open_order(key, read);
    let base = self.counting.len();
    let held = dense(self.held.len());
    let (out, reading) = match key {
      FrameKey::Default(key) => {
        self.counts.insert(key, Count::Counting);
        // Each default a constant's own literal leaves out is a count of its own, and reports the
        // cycle it meets.
        if self.in_constant() {
          self.met = false;
        }
        let out = self.evaluating().then(|| self.reserve());
        (out, Some(key))
      }
      FrameKey::Constant(entry) => {
        let out = self.reserve();
        (Some(out), self.open_constant(entry, opened, out))
      }
      FrameKey::Value(read) => {
        let out = self.reserve();
        self.open_read(read, out);
        (Some(out), None)
      }
      FrameKey::Choice(_) => (None, None),
    };
    self.frames.push(Frame {
      key,
      base,
      rows: 0,
      // What a member that is only tried does not take is no misfit of anything.
      judged: judged && !matches!(key, FrameKey::Choice(_)),
      fits: true,
      mismatch: None,
      poisoned: false,
      opened,
      held,
      out,
      met,
    });
    if let FrameKey::Value(ValueRead { val, ty }) = key
      && let Some(out) = out
    {
      self.counting.push(Counted::Part(PartCount {
        val,
        ty,
        slot: None,
        out,
        paid: false,
        leans: true,
        at_root: true,
      }));
    } else if let FrameKey::Choice(_) = key {
      self.counting.push(Counted::Try(TryCount::of(true)));
    } else if let Some(reading) = reading
      && let Some(RawTree { root, .. }) = self.raw_tree(reading.read())
    {
      self.counting.push(Counted::Node(NodeCount {
        out,
        ..NodeCount::of(root, reading.ty())
      }));
    }
  }

  /// Ends what `stop` stopped: outside the evaluation of constants, every frame, and the count with
  /// them; inside it, the frames down to the nearest constant's, that one included, the frame under
  /// it going on. Each keeps `stop` as its count, and what it had still to count is let go.
  fn verdict(&mut self, stop: Count) {
    while let Some(frame) = self.frames.pop() {
      self.keep(&frame, stop);
      self.close_order(&frame);
      self.counting.truncate(frame.base);
      self.held.truncate(frame.held as usize);
      if matches!(frame.key, FrameKey::Constant(_)) {
        self.met = frame.met;
        return;
      }
    }
  }

  /// The copy of the default counted on top does not fit, when it is judged: one that is not
  /// judged fits, its default judged where it is written.
  fn misfit(&mut self) {
    if let Some(frame) = self.frames.last_mut()
      && frame.judged
    {
      frame.fits = false;
    }
  }

  /// Records `mismatch` on the judged frame on top, keeping the earliest failing node within the
  /// same source.
  fn record_mismatch(&mut self, mismatch: SuffixedMismatch) {
    let Some(frame) = self.frames.last_mut() else {
      return;
    };
    if !frame.judged {
      return;
    }
    let replace = match frame.mismatch {
      None => true,
      Some(prev) => prev.source == mismatch.source && mismatch.node < prev.node,
    };
    if replace {
      frame.mismatch = Some(mismatch);
    }
  }

  /// The copy of the default counted on top does not fit because the one `child` counts does not,
  /// when it is judged: as [`misfit`](Self::misfit), and `child` kept beneath it, so that a report
  /// that owns the top one owns `child` too. Each read is kept once: a count is made once.
  fn misfit_by(&mut self, child: Reading) {
    let child_mismatch = self.mismatches.get(&child).copied();
    let Some(frame) = self.frames.last_mut() else {
      return;
    };
    if !frame.judged || !matches!(frame.key, FrameKey::Default(_)) {
      return;
    }
    frame.fits = false;
    if let Some(mismatch) = child_mismatch {
      let replace = match frame.mismatch {
        None => true,
        Some(prev) => prev.source == mismatch.source && mismatch.node < prev.node,
      };
      if replace {
        frame.mismatch = Some(mismatch);
      }
    }
    let FrameKey::Default(parent) = frame.key else {
      return;
    };
    self.beneath.entry(parent).or_default().push(child);
  }

  /// Claims for an application's report of a default it leaves out each count beneath the
  /// default's own, `key`, that does not fit, as [`claim`](Self::claim) does, but not `key`: a row
  /// that holds that default under a definition is another application's omission, a mistake of its
  /// own, which this report does not own.
  fn claim_beneath(&mut self, key: Reading) {
    // Claimed beneath already, by this report's default or by a claim of the default itself.
    if self.owned_counts.contains(&key) || !self.claimed.insert(key) {
      return;
    }
    let count = self.beneath.get(&key).map_or(0, Vec::len);
    for index in 0..count {
      let Some(&child) = self
        .beneath
        .get(&key)
        .and_then(|below: &Vec<Reading>| below.get(index))
      else {
        break;
      };
      self.claim(child);
    }
  }

  /// Claims for the report just made the count `key` and each count beneath it that does not fit,
  /// as [`misfit_by`](Self::misfit_by) kept them: each mistake has one owner (W:979), and the check
  /// of a derived instantiation passes over a row whose count is claimed. A count claimed already
  /// is not walked again, so all the claims together walk each kept read once.
  fn claim(&mut self, key: Reading) {
    let mut stack: Vec<Reading> = vec![key];
    while let Some(key) = stack.pop() {
      if !self.owned_counts.insert(key) {
        continue;
      }
      if let Some(below) = self.beneath.get(&key) {
        stack.extend_from_slice(below);
      }
    }
  }

  /// The copy of the default counted on top would hold a copy of itself: it is poisoned, and is
  /// never made. One that is not judged has nothing to judge, and what it has still to count is
  /// let go; one that is judged goes on judging what it reaches, and so does any while constants
  /// are evaluated, where what it reads is a need of a constant's.
  fn poison(&mut self) {
    let Some(frame) = self.frames.last_mut() else {
      return;
    };
    // A constant's value holds no copy of itself: the field that would is absent from it.
    if !matches!(frame.key, FrameKey::Default(_)) {
      return;
    }
    frame.poisoned = true;
    let Frame { judged, base, .. } = *frame;
    if !judged && !self.evaluating() {
      self.counting.truncate(base);
    }
  }

  /// Reports the cycle of defaults a read of the default `key` names closes: that count is still
  /// being made, so its frame and each one above it are the cycle, each an input field's default an
  /// object literal of the one below leaves out. It is reported at the field of least id among
  /// them, once for each field, as needing a copy of itself under the type arguments a use gives it
  /// when one of those frames is judged. It reads the frames above the one met, each opened by a
  /// read the count paid for, and charges nothing.
  fn cycle(&mut self, key: Reading) {
    let Some(start) = self
      .frames
      .iter()
      .rposition(|frame: &Frame| frame.key == FrameKey::Default(key))
    else {
      return;
    };
    let mut least: Option<(MemberId, DefId)> = None;
    let mut judged = false;
    for frame in self.frames.get(start..).unwrap_or(&[]) {
      judged |= frame.judged;
      let FrameKey::Default(reading) = frame.key else {
        continue;
      };
      if let Some(&(field, def)) = self.cycled.get(&reading.tree())
        && least.is_none_or(|(first, _): (MemberId, DefId)| field < first)
      {
        least = Some((field, def));
      }
    }
    let Some((field, def)) = least else {
      return;
    };
    if !self.cycles.insert(field) {
      return;
    }
    let Some(at) = self.builder.member_location(field) else {
      return;
    };
    let name: &[u8] = match self.builder.member_name(field) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    let under = if judged {
      ", under the type arguments a use gives it"
    } else {
      ""
    };
    let message = format!(
      "the default of the input field `{}` of `{}` needs a copy of itself: a field its object \
       literals leave out leads back to it{under}",
      Excerpt(name),
      Excerpt(self.builder.def_name(def))
    );
    self.reporter.report(
      Diagnostic::builder(schema::INPUT_OBJECT_DEFAULT_VALUE_CYCLE, at)
        .message(message)
        .primary_label("input object default values form a cycle")
        .help("drop one of the defaults, or give it a value that does not refer back.")
        .build(),
    );
  }

  /// Whether the copy of the default counted on top would hold a copy of itself.
  fn poisoned(&self) -> bool {
    self
      .frames
      .last()
      .is_some_and(|frame: &Frame| frame.poisoned)
  }

  /// Whether what does not fit is noted of what is counted on top: a judged default's, a constant's
  /// and a value's.
  fn judged(&self) -> bool {
    self.frames.last().is_some_and(|frame: &Frame| frame.judged)
  }

  /// Whether each node of what is counted on top is a step: a judged default's alone. A constant's
  /// written nodes are its own literals, whose bytes paid.
  fn pays(&self) -> bool {
    self
      .frames
      .last()
      .is_some_and(|frame: &Frame| frame.judged && matches!(frame.key, FrameKey::Default(_)))
  }

  /// Whether a constant is counted on top.
  fn in_constant(&self) -> bool {
    self
      .frames
      .last()
      .is_some_and(|frame: &Frame| matches!(frame.key, FrameKey::Constant(_)))
  }

  /// The tree of the default, the constant or the node a member is chosen for, counted on top, and
  /// what its heads are read under.
  fn counted_read(&self) -> Option<TreeRead> {
    match self.frames.last()?.key {
      FrameKey::Default(reading) => Some(reading.read()),
      FrameKey::Constant(entry) => Some(self.constant_entry(entry)?.reading.read()),
      FrameKey::Choice(key) => Some(key.read()),
      FrameKey::Value(_) => None,
    }
  }

  /// Adds `rows` to the default being counted on top: a sum past `u32::MAX`, or, when what is read
  /// is paid for, past `Limits::max_value_steps`, is past the budget. A poisoned one adds nothing:
  /// it makes no copy. Nor does a constant, whose own rows its literals pay for, or a value, whose
  /// rows are summed with it.
  fn add_rows(&mut self, rows: u32) -> Result<(), Count> {
    let max = self.values.max();
    let Some(frame) = self.frames.last_mut() else {
      return Ok(());
    };
    if frame.poisoned || !matches!(frame.key, FrameKey::Default(_)) {
      return Ok(());
    }
    match frame.rows.checked_add(rows) {
      Some(sum) if !self.metered || sum <= max => {
        frame.rows = sum;
        Ok(())
      }
      _ => Err(Count::Past),
    }
  }

  /// Counts the node `count` says into what is counted on top, as [`count`](Self::count) says, or
  /// fails with the count's verdict; in a judged count, an element or a key of a set or a map being
  /// searched whose identity goes in its slot; and makes its value in its `out`, where it has one.
  fn count_node(&mut self, count: NodeCount) -> Result<(), Count> {
    let NodeCount {
      node,
      ty,
      slot,
      paid,
      forbid,
      headed,
      out,
      names,
    } = count;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return Ok(());
    };
    let Some(read) = self.counted_read() else {
      return Ok(());
    };
    let Some(tree) = self.raw_tree(read) else {
      return Ok(());
    };
    // Under a type its default is not written against, a node is a step, paid before it is
    // scheduled, and so before it is counted: its source paid for it under that type alone. A
    // frame's root, and a lone value counted again under its lists, are paid here, as they are
    // counted; a child where its parent schedules it, so that no work is queued that a verdict
    // could discard unpaid. A constant is a step, and its root alone comes here unpaid.
    if !paid && (self.pays() || self.in_constant()) && !self.charge(1) {
      return Err(Count::Past);
    }
    let here = Location::new(tree.source, raw.span);
    let at = At {
      node,
      read,
      ty,
      forbid,
      headed,
      trial: false,
      opens: false,
    };
    let evaluating = self.evaluating();
    // Whether a path is `null` decides whether it may stand here, whatever its type.
    if evaluating
      && let Some(constant) = self.asked_for_null(at).map_err(unbuilt_count)?
      && self.opened_first(count, constant, here)
    {
      return Ok(());
    }
    // A constant named under a value that a union takes is a need, whichever member the value turns
    // out to be: each is final before one is chosen. Asked of the type, since what says its member
    // itself names constants all the same.
    if evaluating && ty.is_some_and(|ty: TyId| self.is_union(ty)) {
      match names {
        Names::Unread if raw.after > node.saturating_add(1) => {
          return self.names_first(count, raw);
        }
        Names::Open => {
          // The constant it stands in is on a cycle: nothing is chosen.
          self.add_rows(1)?;
          self.put(out, here, ty, None, ConstValKind::Unresolved);
          self.hold(
            slot,
            HeldSlot {
              ident: None,
              given: false,
              open: true,
            },
          );
          return Ok(());
        }
        Names::Unread | Names::Final => {}
      }
    }
    let class = self.classify(at);
    if let Class::Waits(key) = class {
      self.put_back(count);
      self.open(FrameKey::Choice(key), false, None);
      return Ok(());
    }
    // A constant's use is counted by its value; every other node is one row, and what it holds.
    if let Class::Constant(constant) = class {
      return self.count_constant_use(count, constant, here);
    }
    // The constants under a node the evaluator reads in one go are read before it, once.
    if evaluating && names == Names::Unread && self.reads_names(node, class, read) {
      return self.names_first(count, raw);
    }
    // Asked before the row is added, since what it turns on may put the node back.
    let missing = if tree.leans {
      match self.leaves_out(node, class, ty)? {
        Leaves::Nothing => None,
        Leaves::Missing(missing) => Some(missing),
        Leaves::Wait => {
          self.put_back(count);
          for key in core::mem::take(&mut self.choices.awaited) {
            self.counting.push(Counted::Open(key));
          }
          return Ok(());
        }
      }
    } else {
      None
    };
    // Said before the row is added: under a type that names a parameter the count alone says it.
    if let Class::Ambiguous(AmbiguousUse { row, constant }) = class {
      self.report_ambiguous_constant_once(row, constant);
    }
    self.add_rows(class.rows_here())?;
    if !matches!(class, Class::Ascribed(_)) {
      self.put(out, here, ty, None, ConstValKind::Unresolved);
    }
    match class {
      // A value lowering refused is one row of its copy, and fits whatever the type. A constant's
      // use is answered above.
      Class::Refused | Class::Constant(_) | Class::Ambiguous(_) | Class::Waits(_) => {}
      Class::NoValue => {
        if out.is_some()
          && let Some(row) = self.literal_row(node, tree)
        {
          self.put(
            out,
            here,
            ty,
            None,
            ConstValKind::Scalar(Scalar::Literal(row)),
          );
        }
      }
      Class::Null => self.put(out, here, ty, None, ConstValKind::Null),
      Class::Unfit(Why::Tie(tie)) => {
        self.misfit();
        self.record_tie(node, tree, tie);
      }
      Class::Unfit(Why::NameTie(tie)) => {
        self.misfit();
        self.record_mismatch(SuffixedMismatch {
          node,
          source: tree.source,
          expected: Some(tie.union),
          context: MismatchContext::NameTie(tie),
        });
      }
      // The resolver says that the head names nothing, where it is written, and nothing else does.
      Class::Unfit(Why::Nameless(_)) => {}
      Class::Stopped(stop) => return Err(unbuilt_count(stop)),
      Class::Ascribed(Ascribed { inner, forbid }) => {
        // A node of its own, and its step.
        self.counting.push(Counted::Node(NodeCount {
          paid: !self.pays(),
          forbid,
          slot,
          out,
          names,
          ..NodeCount::of(inner, ty)
        }));
      }
      Class::Variant(variant) => self.count_variant(count, tree, here, variant, missing)?,
      Class::NotNull | Class::Unfit(_) => self.misfit(),
      Class::Expr(base) => self.count_expr(count, base, here)?,
      Class::Leaf(base) => {
        if self.judged() || out.is_some() {
          self.judge_leaf(count, base, here)?;
        }
      }
      Class::List(element) => {
        let types = MapTypes {
          key: element,
          value: element,
        };
        self.count_items(count, raw, types, Held::List)?;
      }
      Class::Set(element) => {
        let types = MapTypes {
          key: element,
          value: element,
        };
        self.count_items(count, raw, types, Held::Set)?;
      }
      Class::Map(types) => self.count_items(count, raw, types, Held::Map)?,
      Class::Lone(element) => {
        let LoneLevels {
          depth: levels,
          under,
        } = self
          .lone_levels(node, read, element)
          .map_err(unbuilt_count)?;
        self.add_rows(levels)?;
        if let Some(under) = under {
          let inner = match (out, ty) {
            (Some(out), Some(ty)) => {
              Some(self.make_levels(out, here, ty, levels.saturating_add(1))?)
            }
            _ => None,
          };
          // Counted next, before anything else is scheduled: a judged default's pays its step as
          // it is counted.
          self.counting.push(Counted::Node(NodeCount {
            paid: !self.pays(),
            out: inner,
            names,
            ..NodeCount::of(node, Some(under))
          }));
        } else {
          // The value is one row more, and nothing is under it.
          self.add_rows(1)?;
        }
      }
      Class::Object(ObjectClass { def, first }) => {
        self.count_object(count, def, first, tree, missing)?;
      }
    }
    Ok(())
  }

  /// Puts the node of `count`, which is `raw`, back, to be counted again once each constant named
  /// under it is final, and goes through those first: where each node is a step, one for each under
  /// it.
  fn names_first(&mut self, count: NodeCount, raw: RawNode) -> Result<(), Count> {
    let NodeCount { node, .. } = count;
    if self.pays() && !self.charge(raw.after.saturating_sub(node).saturating_sub(1)) {
      return Err(Count::Past);
    }
    self.counting.push(Counted::Node(NodeCount {
      paid: true,
      names: Names::Final,
      ..count
    }));
    self.counting.push(Counted::Names(NamesCount {
      next: node.saturating_add(1),
      after: raw.after,
    }));
    Ok(())
  }

  /// What `node`, of the class `class` against `ty` in a tree that leans on types' defaults, leaves
  /// to one that there is none of: an object literal, the first such field; a path that names a
  /// type for its own default, the type.
  fn leaves_out(&mut self, node: u32, class: Class, ty: Option<TyId>) -> Result<Leaves, Count> {
    let (object, ty) = match class {
      Class::Object(object) => (object, ty),
      Class::Variant(Variant { member, under, .. }) => {
        let held = self.builder.intern_nullness(member, true);
        match under {
          Under::Own => return self.missing_own(held).map_err(unbuilt_count),
          Under::Fields(object) => (object, Some(held)),
          // Counted as a node of its own.
          Under::Value(_) | Under::Same => return Ok(Leaves::Nothing),
        }
      }
      _ => return Ok(Leaves::Nothing),
    };
    let ObjectClass { def, first } = object;
    // A OneOf input object keeps its own rule.
    let Some(ty) = ty.filter(|_: &TyId| self.one_of.binary_search(&def).is_err()) else {
      return Ok(Leaves::Nothing);
    };
    let fields = self.fields_of(node, def, first).ok_or(Count::Past)?;
    self.first_missing(def, ty, fields).map_err(unbuilt_count)
  }

  /// Counts what stands under the node of `count`, one of `tree`'s written at `here`, a value of a
  /// union or of an interface as `variant` says: the rows down to the member were added with the
  /// node, and are made here where a value is. A type's own default is kept as `missing` when there
  /// is none.
  fn count_variant(
    &mut self,
    count: NodeCount,
    tree: RawTree,
    here: Location,
    variant: Variant,
    missing: Option<Missing>,
  ) -> Result<(), Count> {
    let NodeCount {
      node,
      ty,
      slot,
      out,
      names,
      ..
    } = count;
    let Variant { way, member, under } = variant;
    debug_assert!(
      out.is_none() || way.implements.is_none(),
      "a constant's value leans on no type's default, and holds no value of an interface"
    );
    let held = self.builder.intern_nullness(member, true);
    let slot = slot.map(|slot: Slot| slot.within(member));
    let out = match (out, ty) {
      (Some(out), Some(ty)) => Some(self.make_way(out, here, ty, way.last)?),
      _ => None,
    };
    let inner = NodeCount {
      slot,
      paid: !self.pays(),
      out,
      names,
      ..NodeCount::of(node, Some(held))
    };
    match under {
      Under::Own => {
        if let Some(missing) = missing {
          self.misfit();
          self.count_missing(node, missing);
        }
      }
      Under::Value(node) => self
        .counting
        .push(Counted::Node(NodeCount { node, ..inner })),
      Under::Same => self.counting.push(Counted::Node(NodeCount {
        headed: true,
        ..inner
      })),
      Under::Fields(ObjectClass { def, first }) => {
        self.count_object(inner, def, first, tree, missing)?;
      }
    }
    Ok(())
  }

  /// Records on the judged frame on top that `node`, one of `tree`'s, is a value of more than one
  /// member of a union, as `tie` says: what a report of the count says in its help.
  fn record_tie(&mut self, node: u32, tree: RawTree, tie: Tie) {
    self.record_mismatch(SuffixedMismatch {
      node,
      source: tree.source,
      expected: Some(tie.union),
      context: MismatchContext::Tie(tie),
    });
  }

  /// Counts what the node of `count`, an object literal of `tree` against `def`, an input object,
  /// or an object type where `tree` leans on types' defaults, holds, its fields' rows of the trees
  /// starting at `first`: the fields it sets, and a read of each default it leaves out, but where
  /// `tree` leans, which copies none, and `missing` is the first field it leaves out that has none.
  fn count_object(
    &mut self,
    count: NodeCount,
    def: DefId,
    first: u32,
    tree: RawTree,
    missing: Option<Missing>,
  ) -> Result<(), Count> {
    let NodeCount {
      node,
      ty,
      out,
      names,
      ..
    } = count;
    let constant = self.in_constant();
    // Each field the literal writes is a step the first time it is read against `def`, but where a
    // constant writes it.
    let fields = if constant {
      self.fields_unpaid(node, def, first)
    } else {
      self.fields_of(node, def, first)
    }
    .ok_or(Count::Past)?;
    // Each field the literal sets is a node this count schedules below: in a judged count its
    // step is paid here, all of them at once and before any is looked at, so that neither the
    // search for the required fields nor a field whose type cannot be built leaves work done
    // that no step paid for.
    if self.pays() && !self.charge(fields.len) {
      return Err(Count::Past);
    }
    // Each field's type is read under the object's type arguments, as the copy reads it.
    let env = ty.map(|ty: TyId| ObjEnv { ty, def });
    let one_of = self.one_of.binary_search(&def).is_ok();
    // Nothing is filled there, as where the literal is written.
    let leans = tree.leans && !one_of;
    let mut refused = false;
    if constant {
      refused = fields.written > fields.len || (one_of && fields.written != 1);
      // Each it leaves out is a step here too, as where the constant's own rows are made.
      let mut left = self.left_out_of(def, fields);
      while self
        .next_left_out(&mut left, env)
        .map_err(unbuilt_count)?
        .is_some()
      {
        refused = true;
      }
    } else if leans {
      if fields.written > fields.len {
        self.misfit();
      }
      // Each field left out must have a default, under the object's type arguments.
      if let Some(missing) = missing {
        self.misfit();
        self.count_missing(node, missing);
      }
    } else if self.judged() && !self.object_fits(def, fields, env)? {
      self.misfit();
    }
    let alone = one_of && fields.written == 1;
    let close = self.open_value(out, refused);
    let row = self.field_count();
    let mut merge = self.merge(def, fields);
    if leans {
      merge.default = merge.default_end;
    }
    while let Some(next) = self.next(&mut merge) {
      match next {
        Next::Set(set) => {
          let expected = self.under(set.field, env).map_err(unbuilt_count)?;
          let value = out.map(|_: u32| self.reserve());
          if out.is_some() {
            self.push_field(ConstField {
              field: set.field,
              name: Some(Location::new(tree.source, set.name)),
              val: value,
            });
          }
          self.counting.push(Counted::Node(NodeCount {
            paid: true,
            forbid: Forbid::Field(GivenField {
              def,
              field: set.field,
              non_null: expected.non_null && !tree.leans,
              alone,
            }),
            out: value,
            names,
            ..NodeCount::of(set.node, expected.ty)
          }));
        }
        Next::Default(DefaultedField { field, tree }) => {
          // Each default left out is a step, paid before anything is pushed or added for it:
          // no charge covers work done before it, and a count's walk is bounded by its steps
          // however many defaults it passes.
          if !self.charge(1) {
            return Err(Count::Past);
          }
          let absent = ConstField {
            field,
            name: None,
            val: None,
          };
          if self.refused_tree(tree) {
            // A default lowering refused is one row of the copy, which fits whatever the type:
            // counted here, with no read and no type rebuilt for it, as the copy makes it
            // under no type arguments.
            self.add_rows(1)?;
            if out.is_some() {
              let value = self.reserve();
              let written = self.written_expected(field).ty;
              let at = self.root_location(tree);
              self.put(Some(value), at, written, None, ConstValKind::Unresolved);
              self.push_field(ConstField {
                val: Some(value),
                ..absent
              });
            }
          } else {
            let expected = self.under(field, env).map_err(unbuilt_count)?;
            let place = out.map(|_: u32| self.push_field(absent));
            // Its heads name the type parameters of the definition it is a field of.
            let reading = self.reading(tree, expected.ty, ty);
            let owned = self.owned(field, reading);
            self.counting.push(Counted::Fill(FillCount {
              reading,
              judged: Self::is_judged(reading, expected.rebuilt),
              owned,
              out: place,
              literal: node,
            }));
          }
        }
      }
    }
    let fields = PoolRange {
      start: row,
      end: self.field_count(),
    };
    self.give_children(
      close,
      ConstValKind::Object {
        def,
        fields,
        converted: false,
      },
    );
    Ok(())
  }

  /// Where the root of the tree `tree` is written.
  fn root_location(&self, tree: u32) -> Location {
    self
      .raw
      .trees
      .get(tree as usize)
      .and_then(|tree: &RawTree| {
        let root = self.raw.nodes.get(tree.root as usize)?;
        Some(Location::new(tree.source, root.span))
      })
      .unwrap_or_else(|| Location::entire(0))
  }

  /// Judges `node`, a leaf of the default counted on top, against `base`, as the written mode reads
  /// it and writing no row: one it refuses does not fit, but for a node lowering reported, as
  /// [`reported_by_lowering`](Self::reported_by_lowering) says. A conversion the budget cannot pay
  /// for is past it. Its identity, an element's or a key's, goes in its slot, and its value, `here`
  /// being where it is written, in its `out`. What was read under a constant still open is not
  /// kept.
  fn judge_leaf(&mut self, count: NodeCount, base: Base, here: Location) -> Result<(), Count> {
    let NodeCount {
      node,
      ty,
      out,
      names,
      ..
    } = count;
    let Some(read) = self.counted_read() else {
      return Ok(());
    };
    let Some(tree) = self.raw_tree(read) else {
      return Ok(());
    };
    let kept = NodeRead {
      node,
      env: self.env_at(node, read),
    };
    // A `bytes` list is a leaf that holds nodes: in a count that is the first to read it, each is a
    // step, as every other node is.
    if names == Names::Unread
      && self.pays()
      && matches!(base, Base::Bytes)
      && let Some(raw) = self.raw.nodes.get(node as usize).copied()
      && matches!(raw.kind, RawKind::List)
      && !self.byte_strings.contains_key(&kept)
      && !self.charge(raw.after.saturating_sub(node).saturating_sub(1))
    {
      return Err(Count::Past);
    }
    let keep = if out.is_some() {
      Keep::Rows
    } else {
      Keep::Nothing
    };
    let open = names == Names::Open;
    let read = self.leaf(node, read, base, keep);
    if open {
      self.byte_strings.remove(&kept);
    }
    self.hold(
      count.slot,
      HeldSlot {
        ident: None,
        given: false,
        open,
      },
    );
    match read {
      Ok(Read { scalar, ident }) => {
        self.hold(
          count.slot,
          HeldSlot {
            ident: ident.map(MemberIdent::of),
            given: false,
            open,
          },
        );
        if let Some(scalar) = scalar {
          self.put(out, here, ty, ident, ConstValKind::Scalar(scalar));
        }
      }
      Err(Refused {
        why: Why::Costly(_),
        ..
      }) => return Err(Count::Past),
      Err(Refused {
        why: Why::Unbuilt(stop),
        ..
      }) => return Err(unbuilt_count(stop)),
      Err(Refused {
        why: Why::Silent, ..
      }) => {}
      Err(Refused {
        why: Why::ExprFailed(fail_idx),
        ..
      }) => {
        if self.is_expr_limit(fail_idx) {
          return Err(Count::PastExpr);
        }
        if self.is_expr_value_limit(fail_idx) {
          return Err(Count::Past);
        }
        if let Some(stop) = self.expr_stop(fail_idx) {
          return Err(unbuilt_count(stop));
        }
        if !self.is_expr_silent(fail_idx) {
          self.misfit();
        }
      }
      Err(refused) => {
        if !self.reported_by_lowering(refused.node) {
          self.misfit();
          let context = match refused.why {
            Why::Kind => Some(MismatchContext::Value),
            Why::Byte => Some(MismatchContext::Byte),
            Why::Collection(Some(collection)) => Some(MismatchContext::Collection(collection)),
            _ => None,
          };
          if let Some(context) = context
            && self.literal_suffix(refused.node, tree.source).is_some()
          {
            self.record_mismatch(SuffixedMismatch {
              node: refused.node,
              source: tree.source,
              expected: ty,
              context,
            });
          }
        }
      }
    }
    Ok(())
  }

  /// Whether the object literal of the input object `def` that sets `fields` is refused nothing
  /// where it is written, as a judged count reads it, its fields' types under `env`: no field `def`
  /// does not declare; for a OneOf input object, one field; and every required field set, each
  /// passed left out a step, one that may be required read under `env`, the first that is missing
  /// ending the walk. A `null` where none may stand is its own node's to answer, as
  /// [`classify`](Self::classify) says.
  fn object_fits(
    &mut self,
    def: DefId,
    fields: Fields,
    env: Option<ObjEnv>,
  ) -> Result<bool, Count> {
    if fields.written > fields.len {
      return Ok(false);
    }
    if self.one_of.binary_search(&def).is_ok() && fields.written != 1 {
      return Ok(false);
    }
    let mut left = self.left_out_of(def, fields);
    let missing = self.next_left_out(&mut left, env).map_err(unbuilt_count)?;
    Ok(missing.is_none())
  }

  /// The required fields of the input object `def`, to pass for those `fields`, what a literal
  /// sets, leaves out.
  fn left_out_of(&self, def: DefId, fields: Fields) -> LeftOut {
    self.left_out_by(
      def,
      GivenRun::Literal(PoolRange {
        start: fields.start,
        end: fields.start.saturating_add(fields.len),
      }),
    )
  }

  /// The required fields of the input object `def`, to pass for those `given` leaves out.
  fn left_out_by(&self, def: DefId, given: GivenRun) -> LeftOut {
    let PoolRange { start, end } = self
      .input(def)
      .map_or(PoolRange { start: 0, end: 0 }, |input: Input| {
        input.required
      });
    LeftOut {
      row: start,
      end,
      given,
    }
  }

  /// The next required field that `walk`'s literal or value leaves out: each passed is a step
  /// first, one that may be required then read under `env`, the type arguments, and passed when its
  /// type there is nullable. `Err` when a step cannot be paid, or the type cannot be built.
  fn next_left_out(
    &mut self,
    walk: &mut LeftOut,
    env: Option<ObjEnv>,
  ) -> Result<Option<MemberId>, Stop> {
    while walk.row < walk.end {
      self.types.tick();
      let Some(&RequiredFlag {
        field,
        may_be_required,
      }) = self.required.get(walk.row as usize)
      else {
        break;
      };
      walk.row = walk.row.saturating_add(1);
      // The fields given are in member order too: those before this one are passed.
      while self
        .next_given(walk.given)
        .is_some_and(|given: MemberId| given < field)
      {
        self.types.tick();
        walk.given = match walk.given {
          GivenRun::Literal(PoolRange { start, end }) => GivenRun::Literal(PoolRange {
            start: start.saturating_add(1),
            end,
          }),
          GivenRun::Value(PoolRange { start, end }) => GivenRun::Value(PoolRange {
            start: start.saturating_add(1),
            end,
          }),
        };
      }
      if self.next_given(walk.given) == Some(field) {
        continue;
      }
      if !self.charge(1) {
        return Err(Stop::Steps);
      }
      if may_be_required && !self.under(field, env)?.non_null {
        continue;
      }
      return Ok(Some(field));
    }
    Ok(None)
  }

  /// The next field `given` gives, `None` past its end.
  fn next_given(&self, given: GivenRun) -> Option<MemberId> {
    match given {
      GivenRun::Literal(PoolRange { start, end }) if start < end => self
        .set_fields
        .get(start as usize)
        .map(|set: &SetField| set.field),
      GivenRun::Value(PoolRange { start, end }) if start < end => {
        self.const_field(start).map(|held: ConstField| held.field)
      }
      GivenRun::Literal(_) | GivenRun::Value(_) => None,
    }
  }

  /// Whether the elements of a set, or the keys of a map, as `held` says, whose identities are the
  /// slots from `start` on, hold none twice: each identity rendered once, the shared kernel finding
  /// the first of each. Each rendering pays, as the meter says, a step of `Limits::max_value_steps`
  /// for each `RENDERED` bytes it renders, or part of them, before it is made, and one the budget
  /// cannot pay for ends the search past it. The slots are let go.
  ///
  /// The comparisons are paid for by the renderings. Two identities compared read no more than the
  /// shorter of the two, and an identity is compared with at most the sixty-four before it while
  /// the kernel scans, and in a number of comparisons logarithmic in the list's length once it
  /// sorts: a bounded multiple of the bytes rendered. A literal is searched once against each type
  /// its identities are read against, its verdict kept by the two, so no comparison is made again
  /// without its renderings.
  ///
  /// In a constant's frame the literal is its own, whose bytes paid for what they write: what a
  /// constant's use gives alone is charged, once for each distinct identity, as
  /// [`held_twice`](Self::held_twice) charges it.
  fn held_once(&mut self, start: u32, held: Held) -> Result<Search, Count> {
    let step = match held {
      Held::Map => 2,
      Held::List | Held::Set => 1,
    };
    let own = self.in_constant();
    let mut idents: Vec<MemberIdent> = Vec::new();
    let mut given: Vec<MemberIdent> = Vec::new();
    let mut open = false;
    let mut at = start as usize;
    while let Some(&slot) = self.held.get(at) {
      self.types.tick();
      at = at.saturating_add(step);
      open |= slot.open;
      let Some(ident) = slot.ident else {
        continue;
      };
      if !own && !self.charge(self.rendering(ident.ident)) {
        self.held.truncate(start as usize);
        return Err(Count::Past);
      }
      if own && slot.given {
        given.push(ident);
      }
      idents.push(ident);
    }
    self.held.truncate(start as usize);
    if idents.len() < 2 {
      return Ok(Search { once: true, open });
    }
    given.sort_unstable();
    given.dedup();
    for ident in given {
      if !self.charge(self.rendering(ident.ident)) {
        return Err(Count::Past);
      }
    }
    let once = !self.idents_have_duplicate(&mut idents);
    Ok(Search { once, open })
  }

  /// Puts `held` in the slot `slot` of the elements or keys being searched, when there is one: of
  /// the member the slot says, unless its identity says one further in.
  fn hold(&mut self, slot: Option<Slot>, held: HeldSlot) {
    if let Some(Slot { at, member }) = slot
      && let Some(place) = self.held.get_mut(at as usize)
    {
      *place = HeldSlot {
        ident: held.ident.map(|ident: MemberIdent| match member {
          Some(member) => ident.within(member),
          None => ident,
        }),
        ..held
      };
    }
  }

  /// What is counted on top holds a set or a map, as `held` says, with an element or a key held
  /// twice: it does not fit, and in a constant or in a value read at another type the set, or the
  /// map, is one unresolved value.
  fn held_unfit(&mut self, held: Held) {
    self.misfit();
    match self.frames.last().map(|frame: &Frame| frame.key) {
      Some(FrameKey::Default(_) | FrameKey::Choice(_)) | None => return,
      Some(FrameKey::Constant(_)) => {}
      Some(FrameKey::Value(ValueRead { ty, .. })) => {
        self.unfit_read(ConstMismatch::DuplicateHeld { held }, ty);
      }
    }
    if let Some(Counted::Close(close)) = self.counting.last_mut() {
      close.refused = true;
    }
  }

  /// The steps rendering `ident` is: one for each `RENDERED` bytes, or part of them.
  fn rendering(&self, ident: Ident) -> u32 {
    dense(self.rendered_len(ident).div_ceil(RENDERED))
  }

  /// Whether `idents` holds a value twice: first by identical handles, which reads no byte, then by
  /// the members and the payloads of distinct ones, through zero-copy [`MemberKey`]s. Whoever asks
  /// has paid.
  fn idents_have_duplicate(&mut self, idents: &mut [MemberIdent]) -> bool {
    if idents.len() < 2 {
      return false;
    }
    idents.sort_unstable();
    if idents.windows(2).any(|w| w[0] == w[1]) {
      return true;
    }
    self.key_bytes.clear();
    self.keyed.clear();
    for &MemberIdent { member, ident } in idents.iter() {
      let key = self.render_key_ref(ident);
      self.keyed.push(Keyed { member, key });
    }
    let key_bytes: &[u8] = &self.key_bytes;
    let keyed: &[Keyed] = &self.keyed;
    let builder: &ModelBuilder = &*self.builder;
    let magnitudes: &[u8] = &self.magnitudes;
    let mut duplicates: Duplicates<MemberKey<'_>> =
      Duplicates::over(keyed.len(), |position: usize| {
        member_key_at(key_bytes, keyed, builder, magnitudes, position)
      });
    (0..keyed.len()).any(|position: usize| {
      duplicates
        .first(
          position,
          member_key_at(key_bytes, keyed, builder, magnitudes, position),
        )
        .is_some()
    })
  }

  /// How many bytes [`render`](Self::render) appends for `ident`, read before it renders them.
  fn rendered_len(&self, ident: Ident) -> usize {
    match ident {
      Ident::Bool(_) => 1,
      Ident::Char(_) => 4,
      Ident::Int(Digits { len, .. }) => (len as usize).saturating_add(1),
      Ident::IntRow(row) => self
        .builder
        .int_row(row)
        .map_or(1, |(_, mag, _)| mag.len().saturating_add(1)),
      // An `id`'s integer is in `i32`'s range: a sign and at most ten digits.
      Ident::Decimal(_) | Ident::DecimalRow(_) => 11,
      Ident::Float(_) => 8,
      Ident::Text(text) => self.builder.kept_text(text).len(),
      Ident::Bytes(bytes) => self.builder.kept_bytes(bytes).len(),
      Ident::ScratchBytes(ByteSpan { len, .. }) => len as usize,
      Ident::Member(_) => 4,
    }
  }

  /// Whether lowering reported `node`, so that no refusal at it says anything more: a path whose
  /// root lowering does not know, or a value lowering refused whole. [`classify`](Self::classify)
  /// answers the second before any reading, but a reader that reads a child directly meets one
  /// unasked: a `bytes` list reads each of its elements as an integer, and lowering reports a
  /// suffixed integer of an unavailable width inside one.
  fn reported_by_lowering(&self, node: u32) -> bool {
    self.unknown_root(node) || matches!(self.kind(node), RawKind::Refused)
  }

  /// Whether `node` is a path whose root lowering does not know, which lowering reported.
  fn unknown_root(&self, node: u32) -> bool {
    match self.kind(node) {
      RawKind::Path(row) => self
        .raw
        .paths
        .get(row as usize)
        .is_some_and(|path: &RawPath| path.written.is_none()),
      _ => false,
    }
  }

  /// Pushes each child of the node of `count`, a list, a set or a map as `held` says, whose node is
  /// `raw`, to be counted: those at even places against `types.key`, and those at odd places
  /// against `types.value`, a last key with no value dropped; for a list or a set, both are the
  /// element's. In a judged count each child of a set or a map has a slot for its identity, under
  /// the entry that searches them; unless a search of the node against that type was made already,
  /// whose verdict is read instead. Where each node is a step, each child's is charged before it is
  /// looked at, and it is pushed paid: a budget that cannot pay is past it, and nothing more is
  /// pushed. Where a value is made of the node, one is reserved for each child, all together.
  fn count_items(
    &mut self,
    count: NodeCount,
    raw: RawNode,
    types: MapTypes,
    held: Held,
  ) -> Result<(), Count> {
    let NodeCount {
      node, out, names, ..
    } = count;
    let pays = self.pays();
    let close = self.open_value(out, false);
    let first = self.value_count();
    let mut slots = false;
    if self.judged() && !matches!(held, Held::List) {
      let Some(read) = self.counted_read() else {
        return Ok(());
      };
      let key = SearchKey {
        node,
        ty: types.key,
        env: self.env_at(node, read),
      };
      match self.searched.get(&key).copied() {
        Some(true) => {}
        Some(false) => self.held_unfit(held),
        None => {
          self.counting.push(Counted::Held(HeldCount {
            start: dense(self.held.len()),
            held,
            key: Some(key),
          }));
          slots = true;
        }
      }
    }
    let mut pushed: u32 = 0;
    let mut child = node.saturating_add(1);
    while child < raw.after {
      self.types.tick();
      if pays && !self.charge(1) {
        return Err(Count::Past);
      }
      let ty = if pushed % 2 == 1 {
        types.value
      } else {
        types.key
      };
      let slot = slots.then(|| {
        let slot = dense(self.held.len());
        self.held.push(HeldSlot::default());
        Slot::of(slot)
      });
      let value = out.map(|_: u32| self.reserve());
      self.counting.push(Counted::Node(NodeCount {
        slot,
        paid: true,
        out: value,
        names,
        ..NodeCount::of(child, Some(ty))
      }));
      pushed = pushed.saturating_add(1);
      let next = self
        .raw
        .nodes
        .get(child as usize)
        .map_or(raw.after, |held: &RawNode| held.after);
      if next <= child {
        break;
      }
      child = next;
    }
    if matches!(held, Held::Map) && pushed % 2 == 1 {
      // Looked at, the dropped key is paid for.
      self.counting.pop();
      pushed -= 1;
    }
    let range = PoolRange {
      start: first,
      end: first.saturating_add(pushed),
    };
    let kind = match held {
      Held::List => ConstValKind::List(range),
      Held::Set => ConstValKind::Set(range),
      Held::Map => ConstValKind::Map(range),
    };
    self.give_children(close, kind);
    Ok(())
  }

  /// The merge of `fields`, what an object literal sets, with the defaults of the input object
  /// `def`.
  fn merge(&self, def: DefId, fields: Fields) -> Merge {
    let PoolRange {
      start: default,
      end: default_end,
    } = self
      .input(def)
      .map_or(PoolRange { start: 0, end: 0 }, |input: Input| {
        input.defaults
      });
    Merge {
      set: fields.start,
      set_end: fields.start.saturating_add(fields.len),
      default,
      default_end,
    }
  }

  /// What `merge` gives next, in the input object's order: of the next field the literal sets and
  /// the next default, the one of the lesser field, a field set before the default of the same
  /// field, which is then passed by.
  fn next(&self, merge: &mut Merge) -> Option<Next> {
    let set = if merge.set < merge.set_end {
      self.set_fields.get(merge.set as usize).copied()
    } else {
      None
    };
    let default = if merge.default < merge.default_end {
      self.defaulted.get(merge.default as usize).copied()
    } else {
      None
    };
    match (set, default) {
      (Some(set), Some(DefaultedField { field, .. })) if set.field <= field => {
        merge.set = merge.set.saturating_add(1);
        if set.field == field {
          merge.default = merge.default.saturating_add(1);
        }
        Some(Next::Set(set))
      }
      (Some(set), None) => {
        merge.set = merge.set.saturating_add(1);
        Some(Next::Set(set))
      }
      (_, Some(default)) => {
        merge.default = merge.default.saturating_add(1);
        Some(Next::Default(default))
      }
      (None, None) => None,
    }
  }

  /// What `node`, which `read` reads and which stands for a list of `element`, is read at: the type
  /// under every level of list, or the list that the type written before it is.
  fn lone_levels(&mut self, node: u32, read: TreeRead, element: TyId) -> Result<LoneLevels, Stop> {
    if let Some(head) = self.head_of(node)
      && let Some(written) = self.head_ty(head, read)?
      && self.is_list(written)
    {
      let mut depth: u32 = 0;
      let mut at = element;
      loop {
        self.types.tick();
        if self.same_type(written, at) {
          return Ok(LoneLevels {
            depth,
            under: Some(at),
          });
        }
        match self.builder.ty_shape(at) {
          Some(Shape::List(under)) if under < at => {
            depth = depth.saturating_add(1);
            at = under;
          }
          _ => break,
        }
      }
    }
    let ListLevels {
      depth,
      element: under,
    } = self.list_levels(element);
    Ok(LoneLevels {
      depth,
      under: (!self.is_list(under)).then_some(under),
    })
  }

  /// How many levels of list `ty` is before its element is no list, and the type under them: 0
  /// and `ty` itself for a type that is no list. Each list type's answer is kept once read, so the
  /// types of one program are walked once in all.
  fn list_levels(&mut self, ty: TyId) -> ListLevels {
    self.chain.clear();
    let mut at = ty;
    let ListLevels {
      depth: mut levels,
      element: under,
    } = loop {
      if let Some(&kept) = self.levels.get(&at) {
        break kept;
      }
      match self.builder.ty_shape(at) {
        // An element is interned before its list, so the walk goes down and ends.
        Some(Shape::List(element)) if element < at => {
          self.chain.push(at);
          at = element;
        }
        _ => {
          break ListLevels {
            depth: 0,
            element: at,
          };
        }
      }
    };
    while let Some(list) = self.chain.pop() {
      levels = levels.saturating_add(1);
      self.levels.insert(
        list,
        ListLevels {
          depth: levels,
          element: under,
        },
      );
    }
    ListLevels {
      depth: levels,
      element: under,
    }
  }

  /// Whether `ty` is a list type.
  fn is_list(&self, ty: TyId) -> bool {
    matches!(self.builder.ty_shape(ty), Some(Shape::List(_)))
  }

  /// The walk's definition and the collection it stands for, when `ty` is that definition's first
  /// type parameter, nullable: its key or element, which every instantiation makes non-null,
  /// however it is written or filled. `None` otherwise.
  fn forced(&self, ty: Option<TyId>) -> Option<(DefId, Collection)> {
    let owner = self.owner?;
    let collection = self.builder.def_collection(owner)?;
    let ty = ty?;
    let key = matches!(
      self.builder.ty_shape(ty),
      Some(Shape::Param(TypeParamRef { def, index: 0 })) if def == owner
    );
    (key && !self.builder.ty_non_null(ty)).then_some((owner, collection))
  }

  /// Whether every instantiation makes `ty`, a type that names type parameters, non-null, so that
  /// `null` fits none of them: `ty` written non-null, or a nullable type parameter of the walk's
  /// definition that is its collection's key or element, as [`forced`](Self::forced) finds it. A
  /// type parameter some instantiation could make nullable is not, a map's value among them. The
  /// one test the module's section on such a `null` describes; a closed type is its value's own
  /// coercion's to judge, and is not one.
  fn never_null(&self, ty: TyId) -> bool {
    !self.builder.ty_closed(ty) && (self.builder.ty_non_null(ty) || self.forced(Some(ty)).is_some())
  }

  /// Whether the tree `tree` is a value lowering refused: one node, which fits every type and was
  /// reported where it is written.
  fn refused_tree(&self, tree: u32) -> bool {
    self
      .raw
      .trees
      .get(tree as usize)
      .and_then(|tree: &RawTree| self.raw.nodes.get(tree.root as usize))
      .is_some_and(|node: &RawNode| matches!(node.kind, RawKind::Refused))
  }

  /// Whether no instantiation takes the tree `tree`, of the type `ty`, which names type parameters:
  /// a whole `null`, as [`never_null`](Self::never_null) says, or a block where a custom scalar is
  /// expected, which takes none whatever its type arguments are.
  fn refused_everywhere(&self, tree: u32, ty: Option<TyId>) -> bool {
    let Some(open) = ty.filter(|&ty: &TyId| !self.builder.ty_closed(ty)) else {
      return false;
    };
    let Some(root) = self
      .raw
      .trees
      .get(tree as usize)
      .map(|tree: &RawTree| tree.root)
    else {
      return false;
    };
    (matches!(self.kind(root), RawKind::Null) && self.never_null(open))
      || (self.raw.is_block(root) && self.is_kept_scalar_ty(ty))
  }

  /// Whether what does not fit of `reading`, a read of `member`'s default, is the default's own
  /// declaration to report: no instantiation takes the default, against the type `member` is
  /// written with, or it is read as its own definition judges it. A copy of it is judged and charged
  /// as any other, but reports nothing again, and makes no copy that holds it not fit.
  fn owned(&mut self, member: MemberId, reading: Reading) -> bool {
    self.refused_everywhere(reading.tree(), self.member_type(member))
      || self.judged_by_definition(reading)
  }

  /// Reports `argument`, which `application`, whose path is at `at`, leaves out, as required by
  /// the key or element of `forced`'s collection: once, at the application, whatever uses the
  /// collection has, with a label at the argument's declaration.
  fn missing_forced(
    &mut self,
    application: ApplicationId,
    argument: MemberId,
    at: Location,
    forced: (DefId, Collection),
  ) {
    let (collection, kind) = forced;
    let directive: &[u8] = match self.builder.applied(application) {
      Some(Applied {
        directive: Resolution::Resolved(def),
        ..
      }) => self.builder.def_name(def),
      _ => b"",
    };
    let name: &[u8] = match self.builder.member_name(argument) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    let parameter: &[u8] = match self.builder.type_param(collection, 0) {
      Some(param) => self.builder.spelling(param.name),
      None => b"",
    };
    let (part, what) = match kind {
      Collection::Set => ("element", "set"),
      Collection::Map => ("key", "map"),
    };
    let message = format!(
      "`{}`, the {part} of the {what} `{}`, is non-null in every instantiation, so `@{}` requires \
       its argument `{}`, and this application leaves it out",
      Excerpt(parameter),
      Excerpt(self.builder.def_name(collection)),
      Excerpt(directive),
      Excerpt(name)
    );
    let mut report = Diagnostic::builder(schema::MISSING_REQUIRED_DIRECTIVE_ARGUMENT, at)
      .message(message)
      .primary_label("missing required directive argument");
    if let Some(declared) = self.builder.member_location(argument)
      && !declared.is_entire()
    {
      report = report.label(declared, "required here");
    }
    self.reporter.report(report.help(FORCED_HELP).build());
  }

  /// Reports `argument`, required, as left out by `application`, whose path is at `at`, with a
  /// label at the argument's declaration.
  fn missing(&mut self, application: ApplicationId, argument: MemberId, at: Location) {
    let directive: &[u8] = match self.builder.applied(application) {
      Some(Applied {
        directive: Resolution::Resolved(def),
        ..
      }) => self.builder.def_name(def),
      _ => b"",
    };
    let name: &[u8] = match self.builder.member_name(argument) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    let message = format!(
      "`@{}` requires its argument `{}`, and this application leaves it out",
      Excerpt(directive),
      Excerpt(name)
    );
    let mut report = Diagnostic::builder(schema::MISSING_REQUIRED_DIRECTIVE_ARGUMENT, at)
      .message(message)
      .primary_label("missing required directive argument");
    if let Some(declared) = self.builder.member_location(argument)
      && !declared.is_entire()
    {
      report = report.label(declared, "required here");
    }
    self.reporter.report(report.build());
  }

  /// Reports that the arguments the application whose path is at `at` leaves out are past the
  /// budget, or, as `stop` says, take a type that cannot be built under its type arguments.
  fn starved(&mut self, at: Location, stop: Stop) {
    let message = match stop {
      Stop::Steps => Message {
        text: format!(
          "the arguments this application leaves out pass `Limits::max_value_steps`, {}, the \
           steps the analysis may take to complete values, and are not filled",
          self.values.max()
        ),
        help: Cow::Borrowed(
          "raise the limit with `Limits::with_max_value_steps`, or write the arguments",
        ),
      },
      Stop::Built(_) => self.stopped(stop, "the arguments this application leaves out take"),
    };
    self.limit(at, stop, message);
  }

  /// Reports that evaluating constant expressions inside omitted defaults at `at` passed
  /// `Limits::max_expression_steps`.
  fn starved_expr(&mut self, at: Location, asker: Asker) {
    let (left, what) = match asker {
      Asker::Application => ("arguments", "application"),
      Asker::Literal => ("fields", "literal"),
    };
    let message = Message {
      text: format!(
        "the {left} this {what} leaves out pass `Limits::max_expression_steps`, {}, the steps \
         evaluating constant expressions may take, and are not filled",
        self.expr_steps.max()
      ),
      help: Cow::Owned(format!(
        "raise the limit with `Limits::with_max_expression_steps`, or write the {left}"
      )),
    };
    self.report_limit(at, Spent::ExpressionSteps, message);
  }

  /// Reports `resource-limit` at `at`, where `stop` stopped what is reported, saying `message`,
  /// with its help: once for each place and kind of limit, whichever phase or path met it there
  /// first. Each phase's steps are a kind of their own, and a limit on types is one kind across
  /// the phases.
  fn limit(&mut self, at: Location, stop: Stop, message: Message) {
    self.report_limit(at, stop.spent(Spent::ValueSteps), message);
  }

  /// Reports `resource-limit` at `at` for a [`CoerceStop`].
  fn coerce_limit(&mut self, at: Location, stop: CoerceStop, message: Message) {
    self.report_limit(at, stop.spent(), message);
  }

  /// Reports `resource-limit` of the kind `spent` at `at`, saying `message`, with its help, unless
  /// one of that kind was said there already, as [`limit`](Self::limit) says. A report of
  /// `Limits::max_values`, which no `Stop` names, is of the kind `Spent::Values`.
  fn report_limit(&mut self, at: Location, spent: Spent, message: Message) {
    self.limits_said = self.limits_said.saturating_add(1);
    if !self.types.say_limit(at, spent) {
      return;
    }
    let kind = DiagnosticKind::ResourceLimit;
    self.reporter.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message.text)
        .primary_label(kind.title())
        .help(message.help)
        .build(),
    );
  }

  /// What a report says, and its help, of a type `what` names, followed by its verb, that `stop`
  /// kept from being read under type arguments.
  fn stopped(&self, stop: Stop, what: &str) -> Message {
    let limits = self.types.limits();
    match stop {
      Stop::Steps => Message {
        text: format!(
          "{what} a type that could not be read under these type arguments within \
           `Limits::max_value_steps`, {}, the steps the analysis may take to complete values",
          self.values.max()
        ),
        help: Cow::Borrowed("raise the limit with `Limits::with_max_value_steps`"),
      },
      Stop::Built(Limit::Depth) => Message {
        text: format!(
          "{what} a type that, under these type arguments, nests deeper than \
           `Limits::max_generic_depth`, {}, admits",
          limits.max_generic_depth()
        ),
        help: Cow::Borrowed(
          "raise the bound with `Limits::with_max_generic_depth`, or nest types less deeply",
        ),
      },
      Stop::Built(Limit::Instantiations) => Message {
        text: format!(
          "{what} a type that, under these type arguments, is one more instantiation of a \
           generic definition than `Limits::max_instantiations`, {}, admits",
          limits.max_instantiations()
        ),
        help: Cow::Borrowed(
          "raise the bound with `Limits::with_max_instantiations`, or instantiate fewer types",
        ),
      },
      // The match's arm alone: a rebuild fills nothing, and never draws on this limit.
      Stop::Built(Limit::Substitutions) => Message {
        text: format!(
          "{what} a type that could not be read under these type arguments within \
           `Limits::max_substitutions`, {}",
          limits.max_substitutions()
        ),
        help: Cow::Borrowed("raise the bound with `Limits::with_max_substitutions`"),
      },
    }
  }

  /// Reports, at the object literal `at` that leaves `field` out, whose type a rebuild under type
  /// arguments made, that the copy of its default, `reading`, does not fit the type those arguments
  /// give it, labelled at the default: the one diagnostic of that copy.
  fn unfit_field(&mut self, at: Location, field: MemberId, reading: Reading) {
    let Some(RawTree { root, source, .. }) = self.raw_tree(reading.read()) else {
      return;
    };
    let Some(node) = self.raw.nodes.get(root as usize).copied() else {
      return;
    };
    let name: &[u8] = match self.builder.member_name(field) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    let name = Excerpt(name);
    let message = format!(
      "this literal leaves out `{name}`, whose default `{}` does not fit the type `{name}` takes \
       under these type arguments",
      Excerpt(self.raw.text(source, node.span))
    );
    let (code, label) = Site::Default.refusal();
    let mut report = Diagnostic::builder(code, at)
      .message(message)
      .primary_label(label)
      .label(Location::new(source, node.span), "this default");
    if let Some(help) = self.suffixed_mismatch_help(reading) {
      report = report.help(help);
    }
    self.reporter.report(report.build());
  }

  /// Reports, at the path `at` of an application that leaves `argument` out, that the copy of its
  /// default, `reading`, does not fit the type the application's type arguments give it, labelled
  /// at the default: the one diagnostic of that copy.
  fn unfit_default(&mut self, at: Location, argument: MemberId, reading: Reading) {
    let Some(RawTree { root, source, .. }) = self.raw_tree(reading.read()) else {
      return;
    };
    let Some(node) = self.raw.nodes.get(root as usize).copied() else {
      return;
    };
    let name: &[u8] = match self.builder.member_name(argument) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    let name = Excerpt(name);
    let message = format!(
      "under this application's type arguments, the default `{}` of `{name}` does not fit the \
       type `{name}` takes",
      Excerpt(self.raw.text(source, node.span))
    );
    let (code, label) = Site::Default.refusal();
    let mut report = Diagnostic::builder(code, at)
      .message(message)
      .primary_label(label)
      .label(Location::new(source, node.span), "this default");
    if let Some(help) = self.suffixed_mismatch_help(reading) {
      report = report.help(help);
    }
    self.reporter.report(report.build());
  }

  /// The argument `argument` of the application `applying` says, as written: its value coerced
  /// against the argument's type under the application's type arguments. A required argument,
  /// with no default and non-null there or a collection's key or element, which every
  /// instantiation makes non-null, given `null` is reported as left out, at its name, once, and
  /// its value is unresolved and recorded for no instantiation. Any other whole `null` no
  /// instantiation takes is refused at it, once, as `null` for a non-null type is, and recorded
  /// for none, as the module's section on such a `null` says. A value whose type cannot be built
  /// under the arguments is one unresolved row, typed with the type the argument is written with,
  /// `resource-limit` at it. A value lowering refused is one unresolved row of that type too, read
  /// under no type arguments: no type is rebuilt for it, no step spent, and nothing said, lowering
  /// having reported it.
  ///
  /// A value the argument quotes is not judged here: it is the default of the field the application
  /// stands on, and is read there, against that field's type.
  fn written_argument(&mut self, applying: Applying, argument: RawArgument) {
    let application = applying.application;
    let tree = match argument.given {
      Given::Read(tree) => tree,
      Given::Quoted(tree) => {
        if let Some(value) = self.quotation(tree, self.member_type(argument.argument)) {
          self.builder.push_application_argument(
            application,
            argument.argument,
            Some(argument.name),
            value,
          );
        }
        return;
      }
    };
    if self.refused_tree(tree) {
      let written = self.member_type(argument.argument);
      let reading = self.written_reading(tree, written);
      if let Some(value) = self.value(reading, Mode::Written(Site::Argument), false) {
        self.builder.push_application_argument(
          application,
          argument.argument,
          Some(argument.name),
          value,
        );
      }
      return;
    }
    let expected = match self.under(argument.argument, applying.env) {
      Ok(expected) => expected,
      Err(stop) => {
        let written = self.member_type(argument.argument);
        if let Some(value) = self.unbuilt_value(tree, written, stop) {
          self.builder.push_application_argument(
            application,
            argument.argument,
            Some(argument.name),
            value,
          );
        }
        return;
      }
    };
    let (ty, non_null) = (expected.ty, expected.non_null);
    // Its heads name the type parameters of the definition the application is on, where it is
    // written, and never its directive's.
    let reading = self.written_reading(tree, ty);
    let required = (non_null || self.forced(ty).is_some())
      && !self.raw.defaults.contains_key(&argument.argument);
    // What stops the asking stops the making of the value, which says it.
    let null = self.raw_tree(reading.read()).is_some_and(|tree: RawTree| {
      let root = At {
        node: tree.root,
        read: reading.read(),
        ty,
        forbid: Forbid::Nothing,
        headed: false,
        trial: false,
        opens: false,
      };
      matches!(self.reads_as_null(root), Ok(true))
    });
    let value = if required && null {
      // Required under the application's own arguments, open or not, is required under every
      // instantiation of them, and so is a collection's key or element, which every
      // instantiation makes non-null: refused here once, and recorded nowhere, so that no
      // instantiation reports it again.
      self.null_for_required(application, argument, tree, ty)
    } else {
      // Any other value no instantiation takes is refused as it is made, as `null` for a non-null
      // type is, once, and recorded nowhere: a default stands in for the argument only
      // where it is left out.
      // With no complete type arguments, a type that is open names the directive's own parameters,
      // which no instantiation of the walk's definition fills; a closed one names none.
      let judged = applying.env.is_some() || ty.is_some_and(|ty: TyId| self.builder.ty_closed(ty));
      if judged && !self.refused_everywhere(tree, ty) {
        self.record(reading, Site::Argument);
      }
      self.value(reading, Mode::Written(Site::Argument), false)
    };
    if let Some(value) = value {
      self.builder.push_application_argument(
        application,
        argument.argument,
        Some(argument.name),
        value,
      );
    }
  }

  /// The value of an argument that quotes the tree `tree`, of the type `ty` the argument is written
  /// with: one row, the literal the tree's root is as it is written, whatever form it is, or, for a
  /// tree lowering refused, one unresolved. No step is spent, nothing is recorded, and nothing is
  /// said.
  fn quotation(&mut self, tree: u32, ty: Option<TyId>) -> Option<ValueId> {
    let refused = self.refused_tree(tree);
    let tree = self.raw.trees.get(tree as usize).copied()?;
    let node = self.raw.nodes.get(tree.root as usize).copied()?;
    let id = self
      .builder
      .push_value(Location::new(tree.source, node.span), true);
    if let Some(ty) = ty {
      self.builder.set_value_ty(id, ty);
    }
    if !refused {
      self.literal(id, tree.root, tree);
      self.path(id, node.kind);
    }
    Some(id)
  }

  /// The value of the tree `tree`, written where it takes a type that `stop` kept from being read
  /// under type arguments: one unresolved row at its root, typed `ty`, the type it is written
  /// against, with the path its root is written as when it is one, and `resource-limit` at it.
  fn unbuilt_value(&mut self, tree: u32, ty: Option<TyId>, stop: Stop) -> Option<ValueId> {
    let RawTree { root, source, .. } = self.raw.trees.get(tree as usize).copied()?;
    let node = self.raw.nodes.get(root as usize).copied()?;
    let at = Location::new(source, node.span);
    let id = self.builder.push_value(at, true);
    if let Some(ty) = ty {
      self.builder.set_value_ty(id, ty);
    }
    self.path(id, node.kind);
    let message = self.stopped(stop, "this value takes");
    self.limit(at, stop, message);
    Some(id)
  }

  /// The value of `argument`, a required argument of `application` given `null` (or a `null`
  /// constant) by the tree `tree`, of type `ty`: one unresolved row, and one diagnostic (at the
  /// argument's name for literal `null`, or at the constant use labelled at the constant
  /// definition).
  fn null_for_required(
    &mut self,
    application: ApplicationId,
    argument: RawArgument,
    tree: u32,
    ty: Option<TyId>,
  ) -> Option<ValueId> {
    let tree = self.raw.trees.get(tree as usize).copied()?;
    let RawTree { root, source, .. } = tree;
    let node = self.raw.nodes.get(root as usize).copied()?;
    let use_at = Location::new(source, node.span);
    let id = self.builder.push_value(use_at, true);
    if let Some(ty) = ty {
      self.builder.set_value_ty(id, ty);
    }
    self.path(id, node.kind);
    let const_def = self.constant_at(root, tree);
    if let Some(const_def) = const_def {
      self
        .builder
        .set_value_expr(id, Expr::Constant(ConstantUse::new(const_def)));
    }
    let directive: &[u8] = match self.builder.applied(application) {
      Some(Applied {
        directive: Resolution::Resolved(def),
        ..
      }) => self.builder.def_name(def),
      _ => b"",
    };
    let name = argument.name;
    let written: &[u8] = match name.span() {
      Some(span) => self.raw.text(name.source(), span),
      None => b"",
    };
    let message = format!(
      "the argument `{}` of `@{}` is required, and `null` is given",
      Excerpt(written),
      Excerpt(directive)
    );
    let primary = if const_def.is_some() { use_at } else { name };
    let mut report = Diagnostic::builder(schema::MISSING_REQUIRED_DIRECTIVE_ARGUMENT, primary)
      .message(message)
      .primary_label("missing required directive argument");
    if let Some(const_def) = const_def {
      let const_loc = self.builder.def_location(const_def);
      if !const_loc.is_entire() {
        report = report.label(const_loc, "constant defined here");
      }
    }
    self.reporter.report(report.build());
    Some(id)
  }

  /// Makes the rows of `reading`, as `mode` says: the value, then what it holds, in pre-order.
  /// Answers the value's id, `None` for a tree lowering did not make. `opens` for a default made of
  /// empty lists, sets and maps alone, whose type is read by its shape though it names a type
  /// parameter.
  fn value(&mut self, reading: Reading, mode: Mode, opens: bool) -> Option<ValueId> {
    let tree = self.raw_tree(reading.read())?;
    // A copy is its asker's to pay for, whoever wrote the default.
    if mode.written() {
      self.metered = tree.source >= self.supplied;
    }
    let base = self.items.len();
    self.stack.push(Task::Make(Making {
      node: tree.root,
      ty: reading.ty(),
      read: reading.read(),
      mode,
      forbid: Forbid::Nothing,
      form: None,
      headed: false,
      opens,
    }));
    while let Some(task) = self.stack.pop() {
      match task {
        Task::Make(making) => self.make(making),
        Task::Refuse(Refusal { making, why }) => self.unfit(making, why),
        Task::Close(CloseTask {
          value,
          from,
          held,
          check,
        }) => self.close(value, from, held, check),
        Task::CloseObject(CloseObjectTask {
          object,
          from,
          entries,
          converted,
        }) => self.close_object(object, from, entries, converted),
        Task::CloseVariant(close) => self.close_variant(close),
        Task::Value(write) => self.write_value(write),
      }
    }
    let value = self.items.get(base).copied();
    self.items.truncate(base);
    self.idents.truncate(base);
    value
  }

  /// Gives a value of a union or of an interface, as `close` says, the row made since it opened, if
  /// any: it is told apart, in a set or among a map's keys, by what it holds and its member.
  fn close_variant(&mut self, close: CloseVariantTask) {
    let CloseVariantTask {
      value,
      member,
      index,
      from,
    } = close;
    let held = self.items.get(from).copied();
    let ident = self
      .idents
      .get(from)
      .and_then(|held: &Identity| held.ident)
      .map(|ident: MemberIdent| ident.within(member));
    self.builder.set_variant(value, member, index, held);
    self.items.truncate(from);
    self.idents.truncate(from);
    if let Some(own) = self.idents.last_mut() {
      own.ident = ident;
    }
  }

  /// Makes the row of `making`'s node, as it says, and pushes what it holds: the row's id goes to
  /// the open values' rows.
  fn make(&mut self, making: Making) {
    let Making {
      node,
      ty,
      read,
      mode,
      forbid,
      form,
      headed,
      opens,
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let Some(tree) = self.raw_tree(read) else {
      return;
    };
    let at = At {
      node,
      read,
      ty,
      forbid,
      headed,
      trial: false,
      opens,
    };
    let mut class = self.classify(at);
    if let Class::Waits(key) = class {
      debug_assert!(
        mode.written(),
        "a copy makes what its count read: the member was chosen there"
      );
      self.count(FrameKey::Choice(key), false);
      class = self.classify(at);
    }
    // A constant's use makes the rows of its value, and a node that does not fit is reported with
    // its one row.
    if let Class::Constant(constant) = class {
      self.make_constant_use(making, constant);
      return;
    }
    if let Class::Unfit(why) = class {
      self.unfit(making, why);
      return;
    }
    if let Class::Stopped(stop) = class {
      self.unfit(making, Why::Unbuilt(stop));
      return;
    }
    #[cfg(debug_assertions)]
    let (before, limits) = (self.builder.value_count(), self.limits_said);
    if let Class::Ascribed(Ascribed { inner, forbid }) = class {
      // The outer of two forms gives the row its place and its type.
      let form = form.or_else(|| self.head_of(node).map(|head: u32| TypedForm { node, head }));
      self.stack.push(Task::Make(Making {
        node: inner,
        forbid,
        form,
        ..making
      }));
      return;
    }
    if let Class::Variant(variant) = class {
      self.make_variant(making, tree, variant);
      #[cfg(debug_assertions)]
      debug_assert!(
        self.limits_said != limits
          || self.builder.value_count().saturating_sub(before) == class.rows_here(),
        "a value of a union or of an interface makes the rows its class says"
      );
      return;
    }
    // One kept as it is written keeps the type written before it with it. A list that stands around a
    // lone value is none of that type: the row inside takes it.
    let at = self.form_at(making, tree);
    let own = !matches!(class, Class::NoValue | Class::Lone(_));
    let id = self.push_formed(making, tree, own);
    #[cfg(debug_assertions)]
    debug_assert!(
      matches!(class, Class::Waits(_))
        || self.builder.value_count().saturating_sub(before) == class.rows_here(),
      "a node makes the rows its class says"
    );
    match class {
      Class::NoValue => {
        // A path it writes may be read as a type once an instantiation gives it one: kept because
        // the type expected, or a head's, names a type parameter. One kept for any other reason is
        // never read again.
        if tree.leans
          && (ty.is_some_and(|ty: TyId| !self.builder.ty_closed(ty))
            || self.is_unknown_under(node, read))
        {
          self.paths.kept.push(KeptNode { node, ty });
        }
        self.literal(id, node, tree);
        self.path(id, raw.kind);
      }
      Class::Null => self.builder.set_null(id),
      Class::NotNull => self.refuse(
        Refused {
          node,
          why: Why::Null,
        },
        tree,
        ty,
        mode,
      ),
      Class::List(element) => self.open_items(
        id,
        making,
        Held::List,
        MapTypes {
          key: element,
          value: element,
        },
      ),
      Class::Set(element) => self.open_items(
        id,
        making,
        Held::Set,
        MapTypes {
          key: element,
          value: element,
        },
      ),
      Class::Map(types) => self.open_items(id, making, Held::Map, types),
      Class::Lone(element) => {
        // A level is a step and a value, where it is written; a copy's levels are among the rows
        // its count charged.
        let paid = if mode.written() {
          self.charge_rows(1)
        } else {
          Ok(())
        };
        if let Err(budget) = paid {
          self.path(id, raw.kind);
          self.leave_unread(making, tree);
          self.lone_limit(at, budget);
        } else {
          let from = self.items.len();
          self.stack.push(Task::Close(CloseTask {
            value: id,
            from,
            held: Held::List,
            check: None,
          }));
          self
            .stack
            .push(Task::Make(making.child(node, Some(element))));
        }
      }
      Class::Object(ObjectClass { def, first }) => self.object(id, making, def, first),
      Class::Expr(base) => self.make_expr(id, making, base),
      Class::Leaf(base) => {
        self.path(id, raw.kind);
        match self.leaf(node, read, base, Keep::Rows) {
          Ok(Read { scalar, ident }) => {
            if let Some(scalar) = scalar {
              self.give(id, scalar);
            }
            if let Some(last) = self.idents.last_mut() {
              last.ident = ident.map(MemberIdent::of);
            }
          }
          Err(refused) => self.refuse(refused, tree, ty, mode),
        }
      }
      Class::Ambiguous(AmbiguousUse { row, constant }) => {
        self.path(id, raw.kind);
        self.report_ambiguous_constant_once(row, constant);
      }
      // It was refused elsewhere, which said why: the row stays unresolved, and holds nothing. A
      // choice is made above, whatever it comes to.
      Class::Refused | Class::Waits(_) => {}
      // Each made its own rows above.
      Class::Constant(_)
      | Class::Unfit(_)
      | Class::Stopped(_)
      | Class::Ascribed(_)
      | Class::Variant(_) => {}
    }
  }

  /// Where the row of `making`'s node, one of `tree`'s, stands: at the outermost typed form around
  /// it, whole, or at the node.
  fn form_at(&self, making: Making, tree: RawTree) -> Location {
    let node = making.form.map_or(making.node, |form: TypedForm| form.node);
    let span = self
      .raw
      .nodes
      .get(node as usize)
      .map_or(SimpleSpan::new(0, 0), |raw: &RawNode| raw.span);
    Location::new(tree.source, span)
  }

  /// The type that the author wrote before the value of `making`'s node: the outermost typed form's
  /// around it, or, when `own`, the one the node writes itself, unless a row over it took that.
  /// `None` in a copy.
  fn form_type(&self, making: Making, own: bool) -> Option<TypeExprId> {
    if !making.mode.written() {
      return None;
    }
    let own = if own && !making.headed {
      self.head_of(making.node)
    } else {
      None
    };
    let head = making.form.map(|form: TypedForm| form.head).or(own)?;
    self
      .raw
      .heads
      .get(head as usize)
      .map(|head: &RawHead| head.occurrence)
  }

  /// Appends the row of `making`'s node, one of `tree`'s, with its type, where the typed form
  /// around it stands, and with the type the author wrote before it, as
  /// [`form_type`](Self::form_type) says: its id.
  fn push_formed(&mut self, making: Making, tree: RawTree, own: bool) -> ValueId {
    let at = self.form_at(making, tree);
    let id = self.push(at, making.mode, making.node);
    if let Some(ty) = making.ty {
      self.builder.set_value_ty(id, ty);
    }
    if let Some(typed) = self.form_type(making, own) {
      self.builder.set_value_typed(id, typed);
    }
    id
  }

  /// Makes the rows of `making`'s node, one of `tree`'s, a value of a union or of an interface as
  /// `variant` says, one for each step down to its member, and pushes what stands under them. The
  /// typed form around it gives the first its type, and then the type the node writes is the next
  /// row's, or that of what it holds.
  ///
  /// The author wrote one row: each other of the one node, the one that stands under them for it
  /// included, is a step and a value, all paid before any is made. When they cannot be, the first
  /// stands alone, unresolved. A type's name alone needs its default, which is asked when the walk
  /// has ended.
  fn make_variant(&mut self, making: Making, tree: RawTree, variant: Variant) {
    let Variant { way, member, under } = variant;
    let Way {
      last, implements, ..
    } = way;
    let Making {
      node, mode, headed, ..
    } = making;
    let mut steps: Vec<Step> = last
      .map(|last: u32| self.types.flat_way(last))
      .unwrap_or_default()
      .into_iter()
      .map(|step: FlatStep| Step {
        member: step.ty,
        index: Some(step.index),
      })
      .collect();
    steps.extend(implements.map(|member: TyId| Step {
      member,
      index: None,
    }));
    let mut id = self.push_formed(making, tree, true);
    let again = match under {
      Under::Same | Under::Fields(_) => 1,
      Under::Own | Under::Value(_) => 0,
    };
    let more = dense(steps.len()).saturating_sub(1).saturating_add(again);
    if mode.written()
      && more > 0
      && let Err(budget) = self.charge_rows(more)
    {
      let at = self.form_at(making, tree);
      self.leave_unread(making, tree);
      self.variant_limit(at, budget);
      return;
    }
    // The head the node writes, for the first row under one an outer form gives a type.
    let mut form = making
      .form
      .filter(|_: &TypedForm| !headed)
      .and_then(|_: TypedForm| self.head_of(node))
      .map(|head: u32| TypedForm { node, head });
    let mut ty = making.ty;
    for (index, step) in steps.into_iter().enumerate() {
      let Step {
        member,
        index: place,
      } = step;
      if index > 0 {
        let row = Making {
          ty,
          form: form.take(),
          forbid: Forbid::Nothing,
          ..making
        };
        id = self.push_formed(row, tree, false);
      }
      self.stack.push(Task::CloseVariant(CloseVariantTask {
        value: id,
        member,
        index: place,
        from: self.items.len(),
      }));
      ty = Some(self.builder.intern_nullness(member, true));
    }
    let held = Making {
      ty,
      forbid: Forbid::Nothing,
      form,
      headed: false,
      ..making
    };
    match under {
      Under::Own => {
        self.path(id, self.kind(node));
        if mode.written() {
          let member = self.builder.intern_nullness(member, true);
          self.lean(Leaning::Own(LeaningPath { node, member }));
        }
      }
      Under::Value(node) => self.stack.push(Task::Make(Making { node, ..held })),
      Under::Same => self.stack.push(Task::Make(Making {
        headed: true,
        ..held
      })),
      Under::Fields(ObjectClass { def, first }) => {
        let value = self.push_formed(held, tree, false);
        self.object(value, held, def, first);
      }
    }
  }

  /// Notes that a limit keeps what is under `making`'s node, one of `tree`'s, from being made: a
  /// path there may still be read as a type, by what asks which types have a default, and what it
  /// could make counts as written, as under a node kept as it was written.
  fn leave_unread(&mut self, making: Making, tree: RawTree) {
    let Making { node, ty, .. } = making;
    if tree.leans {
      self.paths.kept.push(KeptNode { node, ty });
    }
  }

  /// Reports, at `at`, that the rows a value of a union or of an interface is, more than the one
  /// written, cannot be made within `budget`: once for each place, as every `resource-limit`.
  fn variant_limit(&mut self, at: Location, budget: Budget) {
    let (limit, max, what) = match budget {
      Budget::Steps => (
        "max_value_steps",
        self.values.max(),
        "the steps the analysis may take to complete values",
      ),
      Budget::Values => (
        "max_values",
        self.raw.budget.max(),
        "the values the analysis may read and make",
      ),
    };
    let message = Message {
      text: format!(
        "a value of a union or of an interface is one value more for each member it is of, and \
         here passes `Limits::{limit}`, {max}, {what}"
      ),
      help: Cow::Owned(format!("raise the limit with `Limits::with_{limit}`")),
    };
    self.report_limit(at, budget.spent(), message);
  }

  /// Pushes the task that closes `id`, the row of `making`'s node, a list, a set or a map as `held`
  /// says, then a task for each of the node's children over it, so that the first is made first:
  /// each against `types.key`; in a map, each key against `types.key` and each value against
  /// `types.value`, a last key with no value dropped. For a list or a set, both are the element's.
  fn open_items(&mut self, id: ValueId, making: Making, held: Held, types: MapTypes) {
    let Some(raw) = self.raw.nodes.get(making.node as usize).copied() else {
      return;
    };
    let Some(tree) = self.raw_tree(making.read) else {
      return;
    };
    let from = self.items.len();
    let check = match held {
      Held::Set | Held::Map if making.mode.written() => Some(Searched {
        tree,
        at: Location::new(tree.source, raw.span),
        key: SearchKey {
          node: making.node,
          ty: types.key,
          env: self.env_at(making.node, making.read),
        },
      }),
      Held::List | Held::Set | Held::Map => None,
    };
    self.stack.push(Task::Close(CloseTask {
      value: id,
      from,
      held,
      check,
    }));
    self.children.clear();
    let mut child = making.node.saturating_add(1);
    while child < raw.after {
      self.children.push(child);
      let next = self
        .raw
        .nodes
        .get(child as usize)
        .map_or(raw.after, |node: &RawNode| node.after);
      if next <= child {
        break;
      }
      child = next;
    }
    let MapTypes {
      key: first,
      value: second,
    } = types;
    let made = match held {
      Held::Map => self.children.len() - self.children.len() % 2,
      Held::List | Held::Set => self.children.len(),
    };
    for (index, &child) in self.children.iter().enumerate().take(made).rev() {
      let ty = if matches!(held, Held::Map) && index % 2 == 1 {
        second
      } else {
        first
      };
      self.stack.push(Task::Make(making.child(child, Some(ty))));
    }
  }

  /// Gives `value`, a list, a set or a map as `held` says, the rows made since `from` among the
  /// open values' rows: a map's in pairs, each key and then its value. A set or a map written where
  /// `check` says is first searched for an element, or a key, held twice.
  fn close(&mut self, value: ValueId, from: usize, held: Held, check: Option<Searched>) {
    if let Some(searched) = check {
      self.held_twice(from, held, searched);
    }
    let made = self.items.get(from..).unwrap_or_default();
    match held {
      Held::List => self.builder.set_list(value, made),
      Held::Set => self.builder.set_set(value, made),
      Held::Map => {
        self.pairs.clear();
        let mut rest = made;
        while let [key, item, tail @ ..] = rest {
          self.pairs.push((*key, *item));
          rest = tail;
        }
        self.builder.set_map(value, &self.pairs);
      }
    }
    self.items.truncate(from);
    self.idents.truncate(from);
  }

  /// Reports each element of the set, or each key of the map, as `held` says, whose rows are those
  /// made since `from` among the open values' rows, written where `searched` says, that an earlier
  /// one holds already: at the later, with a label at the first. Each identity is rendered once
  /// into one buffer, and the shared kernel finds the first of each key, by a scan up to its narrow
  /// width and by one sort above it. An element or a key with no identity is compared with nothing.
  ///
  /// What a literal writes its bytes paid for, but a constant's use names a long text in a few of
  /// them: so each distinct identity such a use gives pays a step of `Limits::max_value_steps` for
  /// each `RENDERED` bytes of it, or part of them, before any is compared. One the budget cannot
  /// pay for is `resource-limit` at the literal, which is not searched. Nor is one a count searched
  /// already, against the same type, and found to hold each once.
  fn held_twice(&mut self, from: usize, held: Held, searched: Searched) {
    if self.searched.get(&searched.key) == Some(&true) {
      return;
    }
    self.key_bytes.clear();
    self.keyed.clear();
    self.twice.clear();
    let step = match held {
      Held::Map => 2,
      Held::List | Held::Set => 1,
    };
    let mut entries: Vec<(MemberIdent, u32)> = Vec::new();
    let mut at = from;
    while let Some(&Identity { ident, node }) = self.idents.get(at) {
      self.types.tick();
      at = at.saturating_add(step);
      if let Some(ident) = ident {
        entries.push((ident, node));
      }
    }
    let count = entries.len();
    if count < 2 {
      return;
    }

    // Group identical `Ident` handles first so repeated references to one large constant are
    // compared by handle alone and each distinct byte payload enters `Duplicates` at most once.
    let mut by_ident: Vec<(MemberIdent, usize)> = entries
      .iter()
      .enumerate()
      .map(|(i, &(ident, _))| (ident, i))
      .collect();
    by_ident.sort_unstable();
    let mut same_ident_first: Vec<usize> = vec![0; count];
    let mut run_head = by_ident[0];
    same_ident_first[run_head.1] = run_head.1;
    for &entry in &by_ident[1..] {
      if entry.0 != run_head.0 {
        run_head = entry;
      }
      same_ident_first[entry.1] = run_head.1;
    }

    if self.constants.is_some() {
      let mut given: Vec<bool> = vec![false; count];
      for (i, &(ident, node)) in entries.iter().enumerate() {
        self.types.tick();
        let Some(given) = given.get_mut(same_ident_first[i]) else {
          continue;
        };
        if *given || self.constant_at(node, searched.tree).is_none() {
          continue;
        }
        *given = true;
        if !self.charge(self.rendering(ident.ident)) {
          self.search_limit(searched.at, held);
          return;
        }
      }
    }

    let mut distinct_entry: Vec<usize> = Vec::new();
    let mut entry_distinct: Vec<usize> = vec![0; count];
    for (i, &(ident, _)) in entries.iter().enumerate() {
      if same_ident_first[i] == i {
        let d = distinct_entry.len();
        distinct_entry.push(i);
        entry_distinct[i] = d;
        let MemberIdent { member, ident } = ident;
        let key = self.render_key_ref(ident);
        self.keyed.push(Keyed { member, key });
      }
    }

    let mut distinct_first_entry: Vec<usize> = distinct_entry.clone();
    if distinct_entry.len() >= 2 {
      let key_bytes: &[u8] = &self.key_bytes;
      let keyed: &[Keyed] = &self.keyed;
      let builder: &ModelBuilder = &*self.builder;
      let magnitudes: &[u8] = &self.magnitudes;
      let mut duplicates: Duplicates<MemberKey<'_>> =
        Duplicates::over(keyed.len(), |position: usize| {
          member_key_at(key_bytes, keyed, builder, magnitudes, position)
        });
      for (d, first) in distinct_first_entry
        .iter_mut()
        .enumerate()
        .take(keyed.len())
      {
        self.types.tick();
        if let Some(earlier_d) =
          duplicates.first(d, member_key_at(key_bytes, keyed, builder, magnitudes, d))
        {
          *first = distinct_entry[earlier_d];
        }
      }
    }

    for (i, &(_, node)) in entries.iter().enumerate() {
      let d = entry_distinct[same_ident_first[i]];
      let first_entry = distinct_first_entry[d];
      if first_entry < i {
        self.twice.push(Twice {
          node,
          first: entries[first_entry].1,
        });
      }
    }
    for index in 0..self.twice.len() {
      if let Some(&Twice { node: later, first }) = self.twice.get(index) {
        self.held_again(later, first, held, searched.tree.source);
      }
    }
  }

  /// Produces a zero-copy [`KeyRef`] for `ident`, appending only small (<= 11 byte) scalars to
  /// `self.key_bytes` and referencing `Text`, `Bytes`, `ScratchBytes`, `Int`, and `IntRow` payloads
  /// directly without copying.
  fn render_key_ref(&mut self, ident: Ident) -> KeyRef {
    match ident {
      Ident::Text(text) => KeyRef::Text(text),
      Ident::Bytes(bytes) => KeyRef::Bytes(bytes),
      Ident::ScratchBytes(span) => KeyRef::ScratchBytes(span),
      Ident::Int(digits) => KeyRef::Int(digits),
      Ident::IntRow(row) => KeyRef::IntRow(row),
      Ident::Bool(flag) => {
        let start = dense(self.key_bytes.len());
        self.key_bytes.push(u8::from(flag));
        KeyRef::Small(PoolRange {
          start,
          end: dense(self.key_bytes.len()),
        })
      }
      Ident::Char(ch) => {
        let start = dense(self.key_bytes.len());
        self
          .key_bytes
          .extend_from_slice(&u32::from(ch).to_le_bytes());
        KeyRef::Small(PoolRange {
          start,
          end: dense(self.key_bytes.len()),
        })
      }
      Ident::Decimal(Digits {
        negative,
        start: mag_start,
        len,
      }) => {
        // An `id`'s integer is in `i32`'s range: at most four bytes, eleven characters.
        let start = dense(self.key_bytes.len());
        let mut value: u64 = 0;
        for (place, byte) in run_of(&self.magnitudes, mag_start, len)
          .iter()
          .enumerate()
          .take(8)
        {
          value |= u64::from(*byte) << (8 * place);
        }
        if negative {
          self.key_bytes.push(b'-');
        }
        let digits = self.key_bytes.len();
        loop {
          self
            .key_bytes
            .push(b'0'.saturating_add(u8::try_from(value % 10).unwrap_or_default()));
          value /= 10;
          if value == 0 {
            break;
          }
        }
        if let Some(written) = self.key_bytes.get_mut(digits..) {
          written.reverse();
        }
        KeyRef::Small(PoolRange {
          start,
          end: dense(self.key_bytes.len()),
        })
      }
      Ident::DecimalRow(row) => {
        let start = dense(self.key_bytes.len());
        if let Some((negative, magnitude, _)) = self.builder.int_row(row) {
          let mut value: u64 = 0;
          for (place, byte) in magnitude.iter().enumerate().take(8) {
            value |= u64::from(*byte) << (8 * place);
          }
          if negative && !magnitude.is_empty() {
            self.key_bytes.push(b'-');
          }
          let digits = self.key_bytes.len();
          loop {
            self
              .key_bytes
              .push(b'0'.saturating_add(u8::try_from(value % 10).unwrap_or_default()));
            value /= 10;
            if value == 0 {
              break;
            }
          }
          if let Some(written) = self.key_bytes.get_mut(digits..) {
            written.reverse();
          }
        }
        KeyRef::Small(PoolRange {
          start,
          end: dense(self.key_bytes.len()),
        })
      }
      Ident::Float(bits) => {
        let start = dense(self.key_bytes.len());
        self.key_bytes.extend_from_slice(&bits.to_le_bytes());
        KeyRef::Small(PoolRange {
          start,
          end: dense(self.key_bytes.len()),
        })
      }
      Ident::Member(member) => {
        let start = dense(self.key_bytes.len());
        self
          .key_bytes
          .extend_from_slice(&member.get().to_le_bytes());
        KeyRef::Small(PoolRange {
          start,
          end: dense(self.key_bytes.len()),
        })
      }
    }
  }

  /// Reports the element or the key of node `later`, of a set or a map as `held` says, written in
  /// the source `source`, that the one of node `first` holds already.
  fn held_again(&mut self, later: u32, first: u32, held: Held, source: u32) {
    let (Some(at), Some(before)) = (
      self.raw.nodes.get(later as usize).copied(),
      self.raw.nodes.get(first as usize).copied(),
    ) else {
      return;
    };
    let literal = Excerpt(self.raw.text(source, at.span));
    let message = match held {
      Held::Map => format!("this map holds the key `{literal}` twice"),
      Held::List | Held::Set => format!("this set holds `{literal}` twice"),
    };
    let kind = DiagnosticKind::CollectionLiteral;
    self.reporter.report(
      Diagnostic::builder(kind.code(), Location::new(source, at.span))
        .severity(kind.severity())
        .message(message)
        .primary_label(kind.title())
        .label(Location::new(source, before.span), "first held here")
        .help("a set holds each element once, and a map each key once")
        .build(),
    );
  }

  /// Makes `id`, the row of `making`'s node, an object literal against `def`, an input object, or
  /// an object type where the tree leans on types' defaults, whose fields' rows of the trees start
  /// at `first`, and pushes its entries in `def`'s order, then the task that closes it: each field
  /// it sets, and each default it leaves out, a copy. Where the tree leans on types' defaults
  /// nothing is copied, and no field is required, but for a OneOf input object's. Where it is
  /// written, its unknown fields are reported, a OneOf input object's count of fields, and the
  /// required fields it leaves out, before any default is filled; a default is asked for as
  /// [`ask`](Self::ask) says, one left absent judged as a copy is, and once the budget, or
  /// `Limits::max_values` for a copy's values, cannot pay, the literal is reported once and its
  /// written fields alone are read on. A default lowering refused is read under no type arguments:
  /// its copy is one row of the type its field is written with, which fits, and no type is rebuilt
  /// for it. In a copy each default it leaves out is copied with nothing asked and no count read:
  /// the count the copy was charged for read each of their counts and found it exact, so their rows
  /// are among those it paid for.
  fn object(&mut self, id: ValueId, making: Making, def: DefId, first: u32) {
    let Making {
      node, read, mode, ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let Some(tree) = self.raw_tree(read) else {
      return;
    };
    let source = tree.source;
    let at = Location::new(source, raw.span);
    // Where the literal is written its bytes pay for its reading, and in a copy the count the copy
    // was charged for read it already: uncharged, the reading is always made.
    let Some(fields) = self.fields_unpaid(node, def, first) else {
      return;
    };
    let one_of = self.one_of.binary_search(&def).is_ok();
    // A field left out there is its default, its own or its type's, and is no copy; a OneOf input
    // object keeps its own rule.
    let leans = tree.leans && !one_of;
    let mut merge = self.merge(def, fields);
    if leans {
      merge.default = merge.default_end;
    }
    // Each field's type is read under the object's type arguments.
    let env = making.ty.map(|ty: TyId| ObjEnv { ty, def });
    if mode.written() {
      self.unknown_fields(node, def, first, source);
      if one_of && fields.written != 1 {
        let why = Why::OneOf(OneOfCount {
          def,
          written: fields.written,
        });
        self.refuse(Refused { node, why }, tree, making.ty, mode);
      }
      if leans {
        // Whether each field it leaves out has a default is asked when the walk has ended.
        if let Some(ty) = making.ty {
          self.lean(Leaning::Object(LeaningObject {
            node,
            def,
            ty,
            fields,
          }));
        }
      } else if !self.required_left_out(def, fields, at, env) {
        merge.default = merge.default_end;
      }
    }
    let from = self.items.len();
    let entries = self.entries.len();
    self.stack.push(Task::CloseObject(CloseObjectTask {
      object: id,
      from,
      entries,
      converted: false,
    }));
    // The entries' tasks are pushed in order, then reversed, so that the first is made first.
    let tasks = self.stack.len();
    let alone = one_of && fields.written == 1;
    // Whether a copy that does not fit under the object's type arguments was reported here: once
    // for the literal.
    let mut met = false;
    // Whether a type occurrence a supplied package writes has the object's type: asked at the
    // first copy that does not fit of a default the check there records, and kept.
    let mut written: Option<bool> = None;
    while let Some(next) = self.next(&mut merge) {
      let (field, default) = match next {
        Next::Set(set) => {
          let task = self.entry_task(making, tree, def, set, alone, env);
          self.stack.push(task);
          continue;
        }
        Next::Default(DefaultedField {
          field,
          tree: default,
        }) => (field, default),
      };
      // A default lowering refused is read under no type arguments, as a written argument lowering
      // refused is: one row of the type its field is written with, which fits, no type rebuilt for
      // it, as its count reads it. In a copy the type is the one its count read, and read already:
      // the count would have stopped at a type that cannot be built, and no copy would be made.
      let expected = if self.refused_tree(default) {
        self.written_expected(field)
      } else {
        match self.under(field, env) {
          Ok(expected) => expected,
          Err(stop) => {
            if mode.written() {
              self.object_starved(at, stop);
              merge.default = merge.default_end;
            }
            continue;
          }
        }
      };
      // Its heads name the type parameters of the definition it is a field of, and never those of
      // the definition the literal is written in.
      let reading = self.reading(default, expected.ty, making.ty);
      let Some(default_tree) = self.raw_tree(reading.read()) else {
        continue;
      };
      // In a copy nothing is asked and no count is read: the count the copy was charged for read
      // this default's count, through this same reading of the literal, and it was exact, or no
      // copy would be made. So its rows are among those already paid for.
      if mode.written() {
        let (fits, made) = match self.ask(reading, Self::is_judged(reading, expected.rebuilt)) {
          Asked::Copy(CopiedRows { fits, .. }) => (fits, true),
          // Absent, its copy holding a copy of itself: what its count reached is judged all the
          // same.
          Asked::Absent(AbsentRows { fits }) => (fits, false),
          Asked::Starved => {
            self.object_starved(at, Stop::Steps);
            merge.default = merge.default_end;
            continue;
          }
          Asked::ExprStarved => {
            self.starved_expr(at, Asker::Literal);
            merge.default = merge.default_end;
            continue;
          }
          Asked::Full => {
            self.full(at, Asker::Literal);
            merge.default = merge.default_end;
            continue;
          }
          Asked::Unbuilt(limit) => {
            self.object_starved(at, Stop::Built(limit));
            merge.default = merge.default_end;
            continue;
          }
        };
        // A literal whose type a type occurrence a supplied package writes has leaves its copy that
        // does not fit of a default the check there records to that occurrence's check, which
        // reports it there; it reports here the first other, as any other literal does, whether a
        // rebuild or a fill made its type. A copy of a default its declaration refuses, judged and
        // charged as any other, is that declaration's to report.
        if !fits && !met && !self.owned(field, reading) {
          let left = !self.refused_member(field)
            && *written.get_or_insert_with(|| self.checked_where_written(making.ty, def));
          if !left {
            met = true;
            self.unfit_field(at, field, reading);
            // The literal owns the default's count, and each one beneath it that does not fit
            // (W:979).
            self.claim(reading);
          }
        }
        if !made {
          continue;
        }
      }
      self.entries.push(ObjectEntry {
        field,
        name: None,
        value: ValueId::new(0),
      });
      self.stack.push(Task::Make(Making {
        node: default_tree.root,
        ty: reading.ty(),
        read: reading.read(),
        mode: Mode::Copied,
        forbid: Forbid::Nothing,
        form: None,
        headed: false,
        opens: false,
      }));
    }
    if let Some(tail) = self.stack.get_mut(tasks..) {
      tail.reverse();
    }
  }

  /// The task that makes the value of `set`, a field an object literal of `tree`, made against
  /// `def` as `making` says, sets, and its entry, now open: the field's value against its type under
  /// `env`, which may be no `null` when the field is required there, or when it is the one field,
  /// `alone`, of a OneOf input object's literal. A type that cannot be built under `env` makes the
  /// value one unresolved row, typed with the type the field is written with.
  fn entry_task(
    &mut self,
    making: Making,
    tree: RawTree,
    def: DefId,
    set: SetField,
    alone: bool,
    env: Option<ObjEnv>,
  ) -> Task {
    let name = Location::new(tree.source, set.name);
    self.entries.push(ObjectEntry {
      field: set.field,
      name: Some(name),
      value: ValueId::new(0),
    });
    let expected = match self.under(set.field, env) {
      Ok(expected) => expected,
      Err(stop) => {
        let written = self.member_type(set.field);
        let value = making.child(set.node, written);
        return Task::Refuse(Refusal {
          making: value,
          why: Why::Unbuilt(stop),
        });
      }
    };
    Task::Make(Making {
      forbid: Forbid::Field(GivenField {
        def,
        field: set.field,
        non_null: expected.non_null && !tree.leans,
        alone,
      }),
      ..making.child(set.node, expected.ty)
    })
  }

  /// What [`fields_of`](Self::fields_of) reads, for nothing: where the literal is written its bytes
  /// paid.
  fn fields_unpaid(&mut self, node: u32, def: DefId, first: u32) -> Option<Fields> {
    let metered = core::mem::replace(&mut self.metered, false);
    let fields = self.fields_of(node, def, first);
    self.metered = metered;
    fields
  }

  /// What the object literal `node` sets of the input object `def`, its fields' rows of the trees
  /// starting at `first`: read the first time it is asked for, and kept by the node and `def`. A
  /// field whose name is a symbol that names one of `def`'s fields sets the first field of that
  /// name, and the fields it sets are sorted by the field, one set twice kept in written order.
  ///
  /// Where a literal is written, its bytes pay for its reading. A count reads a default's literals
  /// against each input object a type argument makes their type, which no byte pays for: so a
  /// count's reading not kept yet pays, as the meter says, a step of `Limits::max_value_steps` for
  /// each field it looks at, one its input object does not declare included, before it looks at it,
  /// and `None` is the budget that cannot pay, nothing kept. A reading kept costs nothing more.
  fn fields_of(&mut self, node: u32, def: DefId, first: u32) -> Option<Fields> {
    if let Some(&kept) = self.objects.get(&ObjectKey { node, def }) {
      return Some(kept);
    }
    let start = self.set_fields.len();
    let after = self
      .raw
      .nodes
      .get(node as usize)
      .map_or(node, |raw: &RawNode| raw.after);
    let mut written: u32 = 0;
    let mut child = node.saturating_add(1);
    let mut row = first;
    while child < after {
      self.types.tick();
      if !self.charge(1) {
        self.set_fields.truncate(start);
        return None;
      }
      written = written.saturating_add(1);
      if let Some(field) = self.raw.fields.get(row as usize).copied()
        && let Some(name) = field.name
        && let Some(&member) = self.members.get(&(def, name))
      {
        self.set_fields.push(SetField {
          field: member,
          name: field.at,
          node: child,
        });
      }
      let next = self
        .raw
        .nodes
        .get(child as usize)
        .map_or(after, |held: &RawNode| held.after);
      if next <= child {
        break;
      }
      child = next;
      row = row.saturating_add(1);
    }
    // A stable sort: two of one field keep their written order.
    if let Some(tail) = self.set_fields.get_mut(start..) {
      tail.sort_by_key(|set: &SetField| set.field);
    }
    let kept = Fields {
      start: dense(start),
      len: dense(self.set_fields.len().saturating_sub(start)),
      written,
    };
    self.objects.insert(ObjectKey { node, def }, kept);
    Some(kept)
  }

  /// Reports each field the object literal `node`, written in the source `source`, writes that
  /// `def` does not declare, its fields' rows of the trees starting at `first`: at its name.
  fn unknown_fields(&mut self, node: u32, def: DefId, first: u32, source: u32) {
    let after = self
      .raw
      .nodes
      .get(node as usize)
      .map_or(node, |raw: &RawNode| raw.after);
    let mut child = node.saturating_add(1);
    let mut row = first;
    while child < after {
      if let Some(field) = self.raw.fields.get(row as usize).copied() {
        let known = field
          .name
          .is_some_and(|name: Sym| self.members.contains_key(&(def, name)));
        if !known {
          self.unknown_field(def, field.at, source);
        }
      }
      let next = self
        .raw
        .nodes
        .get(child as usize)
        .map_or(after, |held: &RawNode| held.after);
      if next <= child {
        break;
      }
      child = next;
      row = row.saturating_add(1);
    }
  }

  /// Reports the field whose name is written at `at`, in the source `source`, that `def`, an input
  /// object or an object type, does not declare: with the nearest of `def`'s fields in the help,
  /// when one is within reach and the analysis's budget for near misses lasts. GraphQL's code is an
  /// input object's; an object type's literal stands in a field's default alone, whose code it is.
  fn unknown_field(&mut self, def: DefId, at: SimpleSpan, source: u32) {
    let builder: &ModelBuilder = &*self.builder;
    let written: &[u8] = self.raw.text(source, at);
    let first = (def, Sym::new(0));
    let last = (def, Sym::new(u32::MAX));
    let mut candidates = self
      .members
      .range(first..=last)
      .map(|(&(_, sym), _): (&(DefId, Sym), &MemberId)| builder.spelling(sym));
    let near: Option<String> = self
      .scopes
      .nearest(written, &mut candidates)
      .map(|spelled: &[u8]| format!("did you mean `{}`?", Excerpt(spelled)));
    let (what, (code, label)) = if builder.def_kind(def) == Some(DefKind::Object) {
      ("object", Site::Default.refusal())
    } else {
      (
        "input object",
        (
          schema::UNDEFINED_INPUT_OBJECT_FIELD,
          "undefined input object field",
        ),
      )
    };
    let message = format!(
      "the {what} `{}` declares no field named `{}`",
      Excerpt(builder.def_name(def)),
      Excerpt(written)
    );
    let mut report = Diagnostic::builder(code, Location::new(source, at))
      .message(message)
      .primary_label(label);
    if let Some(near) = near {
      report = report.help(near);
    }
    self.reporter.report(report.build());
  }

  /// Reports each required field of the input object `def` that the object literal at `at` leaves
  /// out, its fields set being `fields`, each a step charged first, as the meter says; one that may
  /// be required is reported when its type under `env` is non-null. Answers `false`, once it has
  /// reported the literal past the budget, when the budget cannot pay, or a type cannot be built
  /// under `env`: the rest is not read.
  fn required_left_out(
    &mut self,
    def: DefId,
    fields: Fields,
    at: Location,
    env: Option<ObjEnv>,
  ) -> bool {
    let mut left = self.left_out_of(def, fields);
    loop {
      match self.next_left_out(&mut left, env) {
        Ok(Some(field)) => self.missing_field(def, field, at),
        Ok(None) => return true,
        Err(stop) => {
          self.object_starved(at, stop);
          return false;
        }
      }
    }
  }

  /// Reports `field`, a required field of the input object `def`, as left out by the object
  /// literal at `at`, with a label at the field's declaration.
  fn missing_field(&mut self, def: DefId, field: MemberId, at: Location) {
    let name: &[u8] = match self.builder.member_name(field) {
      Some(sym) => self.builder.spelling(sym),
      None => b"",
    };
    let message = format!(
      "`{}` requires its field `{}`, and this literal leaves it out",
      Excerpt(self.builder.def_name(def)),
      Excerpt(name)
    );
    let mut report = Diagnostic::builder(schema::MISSING_REQUIRED_INPUT_OBJECT_FIELD, at)
      .message(message)
      .primary_label("missing required input object field");
    if let Some(declared) = self.builder.member_location(field)
      && !declared.is_entire()
    {
      report = report.label(declared, "required here");
    }
    self.reporter.report(report.build());
  }

  /// Reports that the fields the object literal at `at` leaves out are past the budget, or, as
  /// `stop` says, take a type that cannot be built under its input object's type arguments.
  fn object_starved(&mut self, at: Location, stop: Stop) {
    let message = match stop {
      Stop::Steps => Message {
        text: format!(
          "the fields this literal leaves out pass `Limits::max_value_steps`, {}, the steps the \
           analysis may take to complete values, and are not filled",
          self.values.max()
        ),
        help: Cow::Borrowed(
          "raise the limit with `Limits::with_max_value_steps`, or write the fields",
        ),
      },
      Stop::Built(_) => self.stopped(stop, "the fields this literal leaves out take"),
    };
    self.limit(at, stop, message);
  }

  /// Reports that `Limits::max_values` cannot pay for the copies of the defaults `asker`, at `at`,
  /// leaves out, which are not filled: an application's arguments, at its path, or an object
  /// literal's fields, at the literal. Once for each place, as every `resource-limit`.
  fn full(&mut self, at: Location, asker: Asker) {
    let (left, what) = match asker {
      Asker::Application => ("arguments", "application"),
      Asker::Literal => ("fields", "literal"),
    };
    let message = Message {
      text: format!(
        "the {left} this {what} leaves out pass `Limits::max_values`, {}, the values the \
         analysis may read and make, and are not filled",
        self.raw.budget.max()
      ),
      help: Cow::Owned(format!(
        "raise the limit with `Limits::with_max_values`, or write the {left}"
      )),
    };
    self.report_limit(at, Spent::Values, message);
  }

  /// Makes the row of `making`'s node one unresolved row, typed with its type, with the path the
  /// node is written as when it is one, and reports why, `why`, where it is written: it holds
  /// nothing.
  fn unfit(&mut self, making: Making, why: Why) {
    let Making {
      node,
      ty,
      read,
      mode,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let Some(tree) = self.raw_tree(read) else {
      return;
    };
    let id = self.push_formed(making, tree, true);
    // A row of a written path keeps its path, whatever it becomes.
    self.path(id, raw.kind);
    if matches!(
      why,
      Why::OneOfNull(_) | Why::Required(_) | Why::Collision(_)
    ) && let Some(const_def) = self.constant_at(node, tree)
    {
      self
        .builder
        .set_value_expr(id, Expr::Constant(ConstantUse::new(const_def)));
    }
    self.refuse(Refused { node, why }, tree, ty, mode);
  }

  /// Appends the row of `node`, located at `at`, made as `mode` says, to the model's values and to
  /// the open values' rows, with no identity yet: its id. A copy's rows are tallied.
  fn push(&mut self, at: Location, mode: Mode, node: u32) -> ValueId {
    let id = self.builder.push_value(at, mode.written());
    self.items.push(id);
    self.idents.push(Identity { ident: None, node });
    if !mode.written() {
      self.copied = self.copied.saturating_add(1);
    }
    id
  }

  /// Gives the input object `object` its entries: the open entries from `entries` on, each with
  /// its value, the rows made since `from` among the open values' rows.
  fn close_object(&mut self, object: ValueId, from: usize, entries: usize, converted: bool) {
    let made = self.items.get(from..).unwrap_or_default();
    let open = self.entries.get_mut(entries..).unwrap_or_default();
    let filled = open.len().min(made.len());
    for (entry, &value) in open.iter_mut().zip(made) {
      entry.value = value;
    }
    self.builder.set_object(
      object,
      self
        .entries
        .get(entries..entries.saturating_add(filled))
        .unwrap_or_default(),
    );
    if converted {
      self.builder.set_object_converted(object);
    }
    self.items.truncate(from);
    self.idents.truncate(from);
    self.entries.truncate(entries);
  }

  /// What the named type `ty`, of `def`, takes, in a tree that leans on types' defaults when
  /// `leans`, where an object type takes an object literal: `None` when it can take no value. A
  /// collection is asked first: a set of its one argument, or a map from its first to its second,
  /// the type's first argument non-null there however it is written; one of another count of
  /// arguments, or one its own package makes both, takes no value, the collection's arity being
  /// another rule's. A union alone may be stopped, by the budget its members are flattened within.
  fn base(&mut self, def: DefId, ty: TyId, leans: bool) -> Result<Option<Base>, Stop> {
    if self.builder.def_kind(def) == Some(DefKind::Union) {
      return self.union_base(ty, leans);
    }
    Ok(self.plain_base(def, ty, leans))
  }

  /// What [`base`](Self::base) answers for a definition that is no union.
  fn plain_base(&self, def: DefId, ty: TyId, leans: bool) -> Option<Base> {
    if let Some(collection) = self.builder.def_collection(def) {
      if self.both.binary_search(&def).is_ok() {
        return None;
      }
      return match (collection, self.builder.ty_args(ty)) {
        (Collection::Set, &[element]) => Some(Base::Set(element)),
        (Collection::Map, &[key, value]) => Some(Base::Map(MapTypes { key, value })),
        _ => None,
      };
    }
    if let Some(primitive) = self.primitive(def) {
      return Some(match primitive {
        Primitive::Bool => Base::Bool,
        Primitive::Char => Base::Char,
        Primitive::F32 => Base::Float(FloatBase { single: true }),
        Primitive::F64 => Base::Float(FloatBase { single: false }),
        Primitive::Int(IntPrimitive { signed, width }) => Base::Int(Range {
          signed,
          width,
          non_zero: false,
        }),
      });
    }
    let builtins = self.builtins;
    if Some(def) == builtins.string {
      return Some(Base::String);
    }
    if Some(def) == builtins.id {
      return Some(Base::Id);
    }
    if Some(def) == builtins.bytes {
      return Some(Base::Bytes);
    }
    if Some(def) == builtins.non_zero {
      return self.non_zero(ty).map(Base::Int);
    }
    if Some(def) == builtins.type_ref {
      return Some(Base::TypeRef);
    }
    match self.builder.def_kind(def)? {
      DefKind::Enum => Some(Base::Enum(def)),
      DefKind::InputObject => Some(Base::Object(def)),
      DefKind::Scalar => Some(Base::Kept),
      DefKind::Object if leans => Some(Base::Object(def)),
      DefKind::Interface if leans => Some(Base::Interface),
      DefKind::Object
      | DefKind::Interface
      | DefKind::Union
      | DefKind::Directive
      | DefKind::Constant
      | DefKind::Alias => None,
    }
  }

  /// The range `ty`, a named type of `NonZero`, takes: its one argument's, never zero, when that is
  /// a nullable named type, with no argument of its own, of an integer primitive at least one bit
  /// wide. `None` otherwise: the type takes no value, and `nonzero-argument` refuses it.
  fn non_zero(&self, ty: TyId) -> Option<Range> {
    let builder: &ModelBuilder = &*self.builder;
    let &[argument] = builder.ty_args(ty) else {
      return None;
    };
    if builder.ty_non_null(argument) || !builder.ty_args(argument).is_empty() {
      return None;
    }
    let Some(Shape::Named(def)) = builder.ty_shape(argument) else {
      return None;
    };
    match self.primitive(def)? {
      Primitive::Int(IntPrimitive { signed, width }) if width >= 1 => Some(Range {
        signed,
        width,
        non_zero: true,
      }),
      _ => None,
    }
  }

  /// The primitive `def` is, when `core` materialised it.
  fn primitive(&self, def: DefId) -> Option<Primitive> {
    self
      .primitives
      .get(def.get() as usize)
      .filter(|&&(_, at): &&(Primitive, DefId)| at == def)
      .map(|&(primitive, _): &(Primitive, DefId)| primitive)
  }

  /// Reads `node`, a leaf of the tree `read` reads, as what `base` takes of it, and writes no row:
  /// its scalar, with its records in the model when `keep` says a row is made of it, and its
  /// identity, when it has one. Whoever asks reads the node through the same kept reads; what does
  /// not fit is told by what tells it where the node is written.
  fn leaf(&mut self, node: u32, read: TreeRead, base: Base, keep: Keep) -> Result<Read, Refused> {
    let refused = move |why: Why| Refused { node, why };
    let tree = self.raw_tree(read).ok_or(refused(Why::Silent))?;
    let source = tree.source;
    let kind = self.kind(node);
    match (base, kind) {
      (Base::Kept, _) => {
        if self.raw.in_block(node) {
          return Err(refused(Why::BlockForKept));
        }
        if let Some(after) = self.raw.nodes.get(node as usize).map(|r| r.after)
          && let Some(nested) = self.raw.first_block_in(node, after)
        {
          return Err(Refused {
            node: nested,
            why: Why::BlockForKept,
          });
        }
        let scalar = match keep {
          Keep::Rows => self.kept_row(node, tree).map(Scalar::Literal),
          Keep::Nothing => None,
        };
        Ok(Read {
          scalar,
          ident: None,
        })
      }
      (Base::Enum(def), RawKind::Path(row)) => self.enum_value(node, row, def, tree, keep),
      (Base::TypeRef, RawKind::Path(row)) => self.type_value(node, row, tree, keep),
      (Base::Bool, RawKind::Boolean(flag)) => Ok(Read {
        scalar: keep.scalar(Scalar::Bool(flag)),
        ident: Some(Ident::Bool(flag)),
      }),
      (Base::Char, RawKind::Char(ch)) => Ok(Read {
        scalar: keep.scalar(Scalar::Char(ch)),
        ident: Some(Ident::Char(ch)),
      }),
      (Base::Char, RawKind::String) if self.types.options().char_from_string() => {
        let ch = self.single_char(node, source).ok_or(refused(Why::Kind))?;
        Ok(Read {
          scalar: keep.scalar(Scalar::Char(ch)),
          ident: Some(Ident::Char(ch)),
        })
      }
      (Base::String | Base::Id, RawKind::String) | (Base::Id, RawKind::Id) => {
        let text = self.cooked(node, source).ok_or(refused(Why::Kind))?;
        Ok(Read {
          scalar: keep.scalar(Scalar::String(text)),
          ident: Some(Ident::Text(text)),
        })
      }
      (Base::Int(range), RawKind::Int(IntSpelling { radix, suffix_len })) => {
        if suffix_len > 0
          && self.int_suffix(node, source, suffix_len)
            != Some(IntPrimitive::new(range.signed, range.width))
        {
          return Err(refused(Why::Kind));
        }
        self.int(node, tree, radix, range, keep, Ident::Int)
      }
      (
        Base::Id,
        RawKind::Int(IntSpelling {
          radix,
          suffix_len: 0,
        }),
      ) => self.int(node, tree, radix, ID_RANGE, keep, Ident::Decimal),
      (Base::Float(FloatBase { single }), RawKind::Float(FloatSpelling { suffix, .. })) => {
        if let Some(suffix) = suffix {
          let expected = if single {
            FloatSuffixKind::F32
          } else {
            FloatSuffixKind::F64
          };
          if suffix != expected {
            return Err(refused(Why::Kind));
          }
        }
        self.float(node, tree, single, keep)
      }
      (Base::Float(FloatBase { single }), RawKind::Int(IntSpelling { suffix_len: 0, .. })) => {
        self.float(node, tree, single, keep)
      }
      (Base::Bytes, RawKind::String | RawKind::Bytes | RawKind::List) => {
        let (scalar, ident) = match self.read_bytes(node, read)? {
          ByteIdent::Model(bytes) => (keep.scalar(Scalar::Bytes(bytes)), Ident::Bytes(bytes)),
          ByteIdent::Scratch(span) => (None, Ident::ScratchBytes(span)),
        };
        Ok(Read {
          scalar,
          ident: Some(ident),
        })
      }
      // Every literal a base does not take: a collection takes its own literal alone, and a
      // collection literal is a value of its collection alone.
      _ => {
        if let RawKind::Path(row) = kind
          && let Some(resolved) = self.check_non_constant_qualified_path(row, tree)
        {
          return resolved.map(|ident: Option<Ident>| Read {
            scalar: None,
            ident,
          });
        }
        let expected = match base {
          Base::Set(_) => Some(Collection::Set),
          Base::Map(..) => Some(Collection::Map),
          _ => None,
        };
        if expected.is_some() || matches!(kind, RawKind::Set | RawKind::Map) {
          Err(refused(Why::Collection(expected)))
        } else {
          Err(refused(Why::Kind))
        }
      }
    }
  }

  /// Gives the row `id` what `scalar` says.
  fn give(&mut self, id: ValueId, scalar: Scalar) {
    match scalar {
      Scalar::Bool(flag) => self.builder.set_bool(id, flag),
      Scalar::Char(ch) => self.builder.set_char(id, ch),
      Scalar::Int { row, .. } => self.builder.give_int(id, row),
      Scalar::Float { row, .. } => self.builder.give_float(id, row),
      Scalar::String(text) => self.builder.give_string(id, text),
      Scalar::Bytes(bytes) => self.builder.give_bytes(id, bytes),
      Scalar::Enum { def, member } => self.builder.set_enum(id, def, member),
      Scalar::Literal(row) => self.builder.give_literal(id, row),
      Scalar::Type(def) => self.builder.set_type_value(id, def),
    }
  }

  /// The integer `node`, one of `tree`'s, of `radix`, as [`integer`](Self::integer) reads it in
  /// `range`, its identity made of its digits by `ident`.
  fn int(
    &mut self,
    node: u32,
    tree: RawTree,
    radix: Radix,
    range: Range,
    keep: Keep,
    ident: fn(Digits) -> Ident,
  ) -> Result<Read, Refused> {
    let read = self.integer(node, tree.source, radix, range)?;
    let SignedConversion {
      negative,
      converted,
    } = read;
    let scalar = match keep {
      Keep::Rows => Some(Scalar::Int {
        row: self.int_row(node, tree, negative, converted),
        negative,
        bits: converted.bits,
        power: converted.power,
      }),
      Keep::Nothing => None,
    };
    Ok(Read {
      scalar,
      ident: Some(ident(read.digits())),
    })
  }

  /// The integer `node`, written in `source` in `radix`, when it is in `range`, with no record made
  /// of it. Its digits are counted first, and a count past what the width holds refuses it
  /// unconverted.
  fn integer(
    &mut self,
    node: u32,
    source: u32,
    radix: Radix,
    range: Range,
  ) -> Result<SignedConversion, Refused> {
    let refused = move |why: Why| Refused { node, why };
    let scanned = self
      .scanned(node, source, radix)
      .ok_or(refused(Why::Kind))?;
    if range.non_zero && scanned.significant == 0 {
      return Err(refused(Why::Zero));
    }
    let out = Why::Range(range);
    if scanned.significant > number::max_digits(radix, range.width) {
      return Err(refused(out));
    }
    let Some(converted) = self.converted(node, source, radix, scanned) else {
      return Err(refused(Why::Costly(scanned.significant)));
    };
    if !number::fits(
      scanned.negative,
      converted.bits,
      converted.power,
      range.signed,
      range.width,
    ) {
      return Err(refused(out));
    }
    Ok(SignedConversion {
      negative: scanned.negative,
      converted,
    })
  }

  /// The float `node`, one of `tree`'s, a float or an integer, reads as in `f32` when `single` and
  /// in `f64` otherwise, when it is finite there: an `f32` is the literal rounded once to `f32`,
  /// never its `f64` rounded again, and is kept widened to an `f64`, which is exact. Its identity
  /// is the bits of its value in its type, `-0.0` made `0.0`.
  fn float(&mut self, node: u32, tree: RawTree, single: bool, keep: Keep) -> Result<Read, Refused> {
    let refused = move |why: Why| Refused { node, why };
    let read = self
      .float_read(node, tree.source)
      .ok_or(refused(Why::Kind))?;
    // Adding `0.0` makes `-0.0` `0.0`, and leaves every other value as it is.
    let (value, bits) = if single {
      let narrow = read.single.ok_or(refused(Why::Single))?;
      (f64::from(narrow), u64::from((narrow + 0.0).to_bits()))
    } else {
      let value = read.value.ok_or(refused(Why::Infinite))?;
      (value, (value + 0.0).to_bits())
    };
    let scalar = match keep {
      Keep::Rows => Some(Scalar::Float {
        row: self.float_row(node, tree, value, single),
        value,
        single,
      }),
      Keep::Nothing => None,
    };
    Ok(Read {
      scalar,
      ident: Some(Ident::Float(bits)),
    })
  }

  /// The bytes `node`, a string, a `b"…"` literal, or a list, is as a `bytes` value: a string's
  /// cooked text's UTF-8 encoding, a `b"…"` literal's decoded bytes, or a list's elements, each an
  /// integer from 0 to 255. Read the first time it is asked, and kept: in the model while the walk
  /// is on, for the copy that follows a count, and in the phase's own pool by a check, which comes
  /// after it and makes no row. A check pays again for a kept one the steps its elements spent, as
  /// [`read_expr`](Self::read_expr) says of an expression.
  fn read_bytes(&mut self, node: u32, read: TreeRead) -> Result<ByteIdent, Refused> {
    let key = NodeRead {
      node,
      env: self.env_at(node, read),
    };
    if let Some(&KeptBytes { steps, read }) = self.byte_strings.get(&key) {
      let stopped = read.is_err_and(|refused: Refused| self.is_stopped(refused));
      if self.checking_instantiations && !stopped {
        self
          .pay_again(node, steps)
          .map_err(|fail_idx: u32| Refused {
            node,
            why: Why::ExprFailed(fail_idx),
          })?;
      }
      return read;
    }
    let before = self.expr_steps.left();
    let bytes = match self.decode_bytes_into_scratch(node, read) {
      Ok(decoded) => {
        let bytes: &[u8] = match decoded {
          DecodedBytes::Scratch => self.scratch.as_bytes(),
          DecodedBytes::Octets => &self.octets,
        };
        Ok(if self.checking_instantiations {
          let start = dense(self.magnitudes.len());
          self.magnitudes.extend_from_slice(bytes);
          ByteIdent::Scratch(ByteSpan {
            start,
            len: dense(bytes.len()),
          })
        } else {
          ByteIdent::Model(self.builder.keep_bytes(bytes))
        })
      }
      Err(refused) => Err(refused),
    };
    let steps = before.saturating_sub(self.expr_steps.left());
    self
      .byte_strings
      .insert(key, KeptBytes { steps, read: bytes });
    bytes
  }

  /// Decodes `node` (a string, a `b"…"` literal, or a list of bytes) into `self.scratch` or
  /// `self.octets` without writing to `ModelBuilder`.
  fn decode_bytes_into_scratch(
    &mut self,
    node: u32,
    read: TreeRead,
  ) -> Result<DecodedBytes, Refused> {
    let refused = move |why: Why| Refused { node, why };
    let tree = self.raw_tree(read).ok_or(refused(Why::Silent))?;
    let source = tree.source;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return Err(refused(Why::Kind));
    };
    match raw.kind {
      RawKind::String => {
        self.scratch.clear();
        if decode_string_value_to_string(self.literal_written(node, source), &mut self.scratch)
          .is_err()
        {
          return Err(refused(Why::Kind));
        }
        Ok(DecodedBytes::Scratch)
      }
      RawKind::Bytes => {
        let raw_bytes = self.literal_written(node, source);
        if raw_bytes.starts_with(b"b\"\"\"") {
          // A block byte string has no `\x` escape: `b"""\x41"""` is four literal bytes.
          self.scratch.clear();
          if decode_string_value_to_string(&raw_bytes[1..], &mut self.scratch).is_err() {
            return Err(refused(Why::Kind));
          }
          Ok(DecodedBytes::Scratch)
        } else {
          self.octets.clear();
          if decode_byte_string(raw_bytes, &mut self.octets).is_err() {
            return Err(refused(Why::Kind));
          }
          Ok(DecodedBytes::Octets)
        }
      }
      RawKind::List => {
        self.octets.clear();
        // The first element already reported elsewhere (lowering refusal, cyclic/ambiguous
        // constant): reading continues past it so any later invalid element is still refused
        // aloud; with none, the list stays unresolved without a duplicate diagnostic.
        let mut reported: Option<u32> = None;
        let mut next = node.saturating_add(1);
        while next < raw.after {
          let child = next;
          self.types.tick();
          let Some(element) = self.raw.nodes.get(child as usize).copied() else {
            break;
          };
          let after = element.after;
          // An element with its type before it is read as what it holds, at `u8` alone.
          let place = child;
          let (child, kind) = match self.byte_within(child, read)? {
            Some(held) => (held, self.kind(held)),
            None => (child, RawKind::Refused),
          };
          match kind {
            RawKind::Int(IntSpelling { radix, suffix_len }) => {
              if suffix_len > 0
                && self.int_suffix(child, source, suffix_len) != Some(IntPrimitive::new(false, 8))
              {
                return Err(Refused {
                  node: child,
                  why: Why::Byte,
                });
              }
              let byte = self
                .byte(child, source, radix)
                .map_err(|why: Why| Refused { node: child, why })?;
              self.octets.push(byte);
            }
            RawKind::Path(row) if self.constants.is_some() => {
              match self.const_byte(child, row, tree)? {
                Some(byte) => self.octets.push(byte),
                None => {
                  if reported.is_none() {
                    reported = Some(child);
                  }
                }
              }
            }
            RawKind::Unary(_) | RawKind::Binary(_) => {
              let byte = self
                .eval_byte_list_expr(child, read)
                .map_err(|fail_idx| Refused {
                  node: child,
                  why: Why::ExprFailed(fail_idx),
                })?;
              self.octets.push(byte);
            }
            RawKind::Refused => {
              if reported.is_none() {
                reported = Some(child);
              }
            }
            _ => {
              return Err(Refused {
                node: child,
                why: Why::Byte,
              });
            }
          }
          if after <= place {
            break;
          }
          next = after;
        }
        match reported {
          Some(child) => Err(Refused {
            node: child,
            why: Why::Silent,
          }),
          None => Ok(DecodedBytes::Octets),
        }
      }
      _ => Err(refused(Why::Kind)),
    }
  }

  /// The node inside the typed values at `node`, an element of a `bytes` list as `read` reads it,
  /// each of whose types is `u8`: `node` itself when it is none, and `None` when what is wrong with
  /// one of them was said, or will be, elsewhere.
  fn byte_within(&mut self, node: u32, read: TreeRead) -> Result<Option<u32>, Refused> {
    let mut node = node;
    while let RawKind::Typed(head) = self.kind(node) {
      match self.operand_head(head, read) {
        OperandHead::Type(written) if self.is_u8(written) => {}
        OperandHead::Type(written) => {
          return Err(Refused {
            node,
            why: Why::Ascription(written),
          });
        }
        OperandHead::NoType => {
          return Err(Refused {
            node,
            why: Why::Head(head),
          });
        }
        OperandHead::Said => return Ok(None),
        OperandHead::Stopped(stop) => {
          return Err(Refused {
            node,
            why: Why::Unbuilt(stop),
          });
        }
      }
      node = node.saturating_add(1);
    }
    Ok(Some(node))
  }

  /// The byte `node`, an integer of `radix`, is: `u8`'s range.
  fn byte(&mut self, node: u32, source: u32, radix: Radix) -> Result<u8, Why> {
    let scanned = self.scanned(node, source, radix).ok_or(Why::Byte)?;
    if scanned.significant > number::max_digits(radix, 8) {
      return Err(Why::ByteRange);
    }
    // At most four digits, which cost nothing to convert.
    let Some(converted) = self.converted(node, source, radix, scanned) else {
      return Err(Why::ByteRange);
    };
    if !number::fits(scanned.negative, converted.bits, converted.power, false, 8) {
      return Err(Why::ByteRange);
    }
    Ok(self.magnitude(converted).first().copied().unwrap_or(0))
  }

  /// The value of the enum `def` that `node`, the path at `row` of `tree`, names. A bare name is
  /// looked up under `def` and nothing else. A qualified one's segments but the last are resolved
  /// once, as a type, where the value is written, and must name `def`: another enum, a parameter,
  /// `NonZero` or a module does not fit, and a prefix the resolver refused leaves the value
  /// unresolved and says nothing more, the resolver having said why. Its identity is its member.
  fn enum_value(
    &mut self,
    node: u32,
    row: u32,
    def: DefId,
    tree: RawTree,
    keep: Keep,
  ) -> Result<Read, Refused> {
    let refused = move |why: Why| Refused { node, why };
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return Err(refused(Why::Kind));
    };
    let segments = self.raw.path_segments(path);
    let (count, last) = match segments.last() {
      Some(&(last, _)) => (segments.len(), last),
      None => return Err(refused(Why::Kind)),
    };
    if path.written.is_none() {
      return Err(refused(Why::Kind));
    }
    if !(matches!(path.root, Root::Relative) && count == 1) {
      // A root and one segment, `~::RED`, has no prefix to name the enum.
      if count < 2 {
        return Err(refused(Why::Kind));
      }
      match self.prefix(row, path, tree) {
        Resolved::Def(found) if found == def => {}
        Resolved::Def(found) if self.builder.def_kind(found) == Some(DefKind::Alias) => {
          match self.enum_alias(found, row, path, tree) {
            EnumAlias::Enum(target) if target == def => {}
            EnumAlias::Unresolved => return Ok(Read::REPORTED),
            EnumAlias::Enum(_) | EnumAlias::Other => return Err(refused(Why::Kind)),
          }
        }
        Resolved::Unresolved => return Ok(Read::REPORTED),
        Resolved::Def(_) | Resolved::NonZero(_) | Resolved::Module(_) | Resolved::Param(_) => {
          return Err(refused(Why::Kind));
        }
      }
    }
    match self.members.get(&(def, last)) {
      Some(&member) => Ok(Read {
        scalar: keep.scalar(Scalar::Enum { def, member }),
        ident: Some(Ident::Member(member)),
      }),
      None => Err(refused(Why::NoValue(NoSuchValue { def, name: last }))),
    }
  }

  /// What a type alias `alias`, used as the prefix of a qualified enum value (so with zero written
  /// type arguments), expands to: its named definition when it expands to one (expanding through
  /// instantiation's shared fill table, default-filling, bound-checking and resource-accounting
  /// machinery for both zero-parameter and generic aliases), `Unresolved` when its expansion
  /// failed, and `Other` otherwise.
  fn enum_alias(&mut self, alias: DefId, row: u32, path: RawPath, tree: RawTree) -> EnumAlias {
    if let Some(&cached) = self.enum_aliases.get(&row) {
      return cached;
    }
    let all = self.raw.path_segments(path);
    let prefix_at = match (all.first(), all.get(all.len().saturating_sub(2))) {
      (Some(&(_, first)), Some(&(_, last))) => {
        Location::new(tree.source, SimpleSpan::new(first.start(), last.end()))
      }
      _ => Location::entire(tree.source),
    };
    let result = match self.bare_type(alias, prefix_at, Door::Reporting) {
      Ok(Some(ty)) => match self.builder.ty_shape(ty) {
        Some(Shape::Named(target)) => EnumAlias::Enum(target),
        Some(Shape::Unresolved) | None => EnumAlias::Unresolved,
        Some(Shape::List(_) | Shape::Param(_)) => EnumAlias::Other,
      },
      Ok(None) | Err(_) => EnumAlias::Unresolved,
    };
    self.enum_aliases.insert(row, result);
    result
  }

  /// What the segments but the last of `path`, the path at `row` of `tree`, name, resolved the
  /// first time it is asked and kept, as [`resolve_type`](Self::resolve_type) resolves them.
  fn prefix(&mut self, row: u32, path: RawPath, tree: RawTree) -> Resolved {
    if let Some(resolved) = path.prefix {
      return resolved;
    }
    let resolved = self.resolve_type(row, path, tree, false);
    if let Some(kept) = self.raw.paths.get_mut(row as usize) {
      kept.prefix = Some(resolved);
    }
    resolved
  }

  /// What the whole of `path`, the path at `row` of `tree`, names, resolved the first time it is
  /// asked and kept, as [`resolve_type`](Self::resolve_type) resolves it.
  fn named(&mut self, row: u32, path: RawPath, tree: RawTree) -> Resolved {
    if let Some(resolved) = path.named {
      return resolved;
    }
    let resolved = self.resolve_type(row, path, tree, true);
    if let Some(kept) = self.raw.paths.get_mut(row as usize) {
      kept.named = Some(resolved);
    }
    resolved
  }

  /// What `path`, the path at `row` of `tree`, names as a type, the whole of it when `whole` and
  /// its segments but the last otherwise: resolved in the module and the source of `tree`, with
  /// the one generic parameter in scope that the path's first segment names, if it names one. The
  /// resolver reports what does not resolve, at the path where it is written, with GraphQL's
  /// `undefined-type` for a whole path of one segment and no root, but for a failure the path's
  /// other reading met already at the same place for the same reason, which that reading reported.
  fn resolve_type(&mut self, row: u32, path: RawPath, tree: RawTree, whole: bool) -> Resolved {
    let builder: &ModelBuilder = &*self.builder;
    let all = self.raw.path_segments(path);
    let written = if whole {
      all
    } else {
      all.get(..all.len().saturating_sub(1)).unwrap_or_default()
    };
    let segments: Vec<Segment<'_>> = written
      .iter()
      .map(|&(sym, span): &(Sym, SimpleSpan)| Segment {
        name: builder.spelling(sym),
        at: Location::new(tree.source, span),
      })
      .collect();
    let one: [ParamName<'_>; 1];
    let params: &[ParamName<'_>] = match (path.param, written.first()) {
      (Some(index), Some(&(first, _))) => {
        one = [ParamName {
          spelling: builder.spelling(first),
          index,
        }];
        &one
      }
      _ => &[],
    };
    let request = Request {
      module: tree.module,
      source: SourceId::new(tree.source),
      wanted: Wanted::Type,
      position: if whole {
        Position::Type
      } else {
        Position::Other
      },
      params,
    };
    let mut failed = self
      .raw
      .paths
      .get(row as usize)
      .and_then(|kept: &RawPath| kept.failed);
    let resolved = self.scopes.resolve_reading(
      builder,
      self.reporter,
      &request,
      path.root,
      &segments,
      &mut failed,
    );
    if let Some(kept) = self.raw.paths.get_mut(row as usize) {
      kept.failed = failed;
    }
    resolved
  }

  /// The type value that `node`, the path at `row` of `tree`, names: its whole path resolved once,
  /// as a type, where the value is written. A definition of any kind is a type value; a type
  /// parameter, an alias such as `NonZeroU32`, which names an instantiation, and a module do not
  /// fit; a path the resolver refused leaves the value unresolved and says nothing more, the
  /// resolver having said why, whoever asked first. A type value has no identity.
  fn type_value(
    &mut self,
    node: u32,
    row: u32,
    tree: RawTree,
    keep: Keep,
  ) -> Result<Read, Refused> {
    let refused = move |why: Why| Refused { node, why };
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return Err(refused(Why::Kind));
    };
    if path.written.is_none() {
      return Err(refused(Why::Kind));
    }
    match self.named(row, path, tree) {
      Resolved::Def(def) => Ok(Read {
        scalar: keep.scalar(Scalar::Type(def)),
        ident: None,
      }),
      Resolved::Unresolved => Ok(Read::REPORTED),
      // A module is never answered where a type is wanted: the resolver refuses it, and reports it.
      Resolved::Param(_) | Resolved::NonZero(_) | Resolved::Module(_) => Err(refused(Why::Kind)),
    }
  }

  /// The syntactic kind of `node`: `null` for a node lowering did not make.
  fn kind(&self, node: u32) -> RawKind {
    self
      .raw
      .nodes
      .get(node as usize)
      .map_or(RawKind::Null, |raw: &RawNode| raw.kind)
  }

  /// The text of the underlying literal token of `node` in `source` (stripped of enclosing
  /// parentheses, a `const { … }` block, or a folded prefix `-` inside a block).
  fn literal_written(&self, node: u32, source: u32) -> &'p [u8] {
    if (node as usize) < self.raw.nodes.len() {
      self.raw.text(source, self.raw.literal_span(node))
    } else {
      &[]
    }
  }

  /// The slot of what has been read of `node`, appended the first time something is.
  fn slot(&mut self, node: u32) -> usize {
    if let Some(raw) = self.raw.nodes.get(node as usize)
      && raw.kept != UNREAD
    {
      return raw.kept as usize;
    }
    let slot = self.kept.len();
    self.kept.push(Kept::default());
    if let Some(raw) = self.raw.nodes.get_mut(node as usize) {
      raw.kept = dense(slot);
    }
    slot
  }

  /// What has been read at `slot`.
  fn read(&self, slot: usize) -> Kept {
    self.kept.get(slot).copied().unwrap_or_default()
  }

  /// Writes what `write` reads into `slot`.
  fn update(&mut self, slot: usize, write: impl FnOnce(&mut Kept)) {
    if let Some(kept) = self.kept.get_mut(slot) {
      write(kept);
    }
  }

  /// `node`'s text as written, `node` being one of `tree`'s: a run of the one copy of `tree`'s
  /// spelling, which the first text kept of any of its nodes makes.
  ///
  /// A node of a tree is its root or a value the root holds at some depth, and the parser spans a
  /// value over the text of every value it holds, so each node is written inside its root's span,
  /// and its run lies inside the copy. One copy serves every node of the tree, under every type,
  /// application and instantiation that reads one, so the text kept is bounded by the source
  /// written: the source map keeps no text, and the model keeps that one copy.
  fn text(&mut self, node: u32, tree: RawTree) -> Text {
    let slot = self.slot(node);
    if let Some(text) = self.read(slot).text {
      return text;
    }
    let span = self
      .raw
      .nodes
      .get(node as usize)
      .map_or(SimpleSpan::new(0, 0), |raw: &RawNode| raw.span);
    let text = self.text_at(span, tree);
    self.update(slot, |kept: &mut Kept| kept.text = Some(text));
    text
  }

  /// What is written at `span`, inside `tree`'s root: a run of the tree's spelling.
  fn text_at(&mut self, span: SimpleSpan, tree: RawTree) -> Text {
    let spelled = self.spelling(tree);
    let from = self.spelled_at(spelled, span.start());
    let to = self.spelled_at(spelled, span.end());
    spelled.text.within(from, to.saturating_sub(from))
  }

  /// The one copy of `tree`'s spelling, the text of its root's span, made in the model's text arena
  /// the first time a text of one of its nodes is kept, and kept by its root: as written when it
  /// is UTF-8, and otherwise each sequence of it that is not replaced by one U+FFFD, the copy's
  /// growth there recorded.
  fn spelling(&mut self, tree: RawTree) -> Spelling {
    if let Some(&kept) = self.spellings.get(&tree.root) {
      return kept;
    }
    let span = self
      .raw
      .nodes
      .get(tree.root as usize)
      .map_or(SimpleSpan::new(0, 0), |raw: &RawNode| raw.span);
    let written: &'p [u8] = self.raw.text(tree.source, span);
    let first = dense(self.growths.len());
    let text = match core::str::from_utf8(written) {
      Ok(text) => self.builder.keep_text(text),
      Err(_) => {
        self.scratch.clear();
        spelling::copy(written, &mut self.scratch, &mut self.growths);
        self.builder.keep_text(&self.scratch)
      }
    };
    let kept = Spelling {
      text,
      start: dense(span.start()),
      growths: PoolRange {
        start: first,
        end: dense(self.growths.len()),
      },
    };
    self.spellings.insert(tree.root, kept);
    kept
  }

  /// Where the byte `at` of its source, inside the root span of the spelling `kept`, is in its
  /// copy.
  fn spelled_at(&self, kept: Spelling, at: usize) -> u32 {
    let PoolRange { start, end } = kept.growths;
    let growths: &[Growth] = self
      .growths
      .get(start as usize..end as usize)
      .unwrap_or_default();
    spelling::offset(growths, dense(at).saturating_sub(kept.start))
  }

  /// Materializes or reuses the `model.literals` row of `node`, one of `tree`'s.
  fn literal_row(&mut self, node: u32, tree: RawTree) -> Option<u32> {
    let slot = self.slot(node);
    if let Some(row) = self.read(slot).literal {
      return Some(row);
    }
    let kind = self.kind(node);
    debug_assert!(
      !matches!(kind, RawKind::Refused),
      "no literal is read of a value lowering refused: `classify` answers it first"
    );
    let kind = if self.raw.is_block(node) {
      LiteralKind::Block
    } else {
      // A typed form kept as it is written is a literal of the kind of what it holds.
      let mut held = node;
      while matches!(self.kind(held), RawKind::Typed(_)) {
        held = held.saturating_add(1);
      }
      match self.kind(held) {
        RawKind::Null => LiteralKind::Null,
        RawKind::Boolean(_) => LiteralKind::Boolean,
        RawKind::Char(_) => LiteralKind::Char,
        RawKind::Int(_) => LiteralKind::Int,
        RawKind::Float(_) => LiteralKind::Float,
        RawKind::String | RawKind::Bytes | RawKind::Id => LiteralKind::String,
        RawKind::Path(_) => LiteralKind::Enum,
        RawKind::List => LiteralKind::List,
        RawKind::Set => LiteralKind::Set,
        RawKind::Map => LiteralKind::Map,
        RawKind::Object(_) | RawKind::TypedObject(_) => LiteralKind::Object,
        RawKind::Unary(_) | RawKind::Binary(_) => LiteralKind::Block,
        RawKind::Refused | RawKind::Typed(_) => return None,
      }
    };
    let text = self.text(node, tree);
    let row = self.builder.push_literal(kind, text);
    self.update(slot, |kept: &mut Kept| kept.literal = Some(row));
    Some(row)
  }

  /// The row of `node`, one of `tree`'s, as a custom scalar keeps it. A typed object is kept as the
  /// object alone, its type being the scalar's, as the value inside `T(…)` is.
  fn kept_row(&mut self, node: u32, tree: RawTree) -> Option<u32> {
    let RawKind::TypedObject(typed) = self.kind(node) else {
      return self.literal_row(node, tree);
    };
    if let Some(&row) = self.typed_literals.get(&typed) {
      return Some(row);
    }
    let object = self.raw.typed_objects.get(typed as usize)?.object;
    let text = self.text_at(object, tree);
    let row = self.builder.push_literal(LiteralKind::Object, text);
    self.typed_literals.insert(typed, row);
    Some(row)
  }

  /// Makes `id` the literal `node`, one of `tree`'s, is: its syntactic kind and its text as
  /// written.
  fn literal(&mut self, id: ValueId, node: u32, tree: RawTree) {
    if let Some(row) = self.literal_row(node, tree) {
      self.builder.give_literal(id, row);
    }
  }

  /// Gives `id` the path its node is written as, when `kind` is a path whose root lowering knows.
  fn path(&mut self, id: ValueId, kind: RawKind) {
    let RawKind::Path(row) = kind else {
      return;
    };
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return;
    };
    let Some(root) = path.written else {
      return;
    };
    let segments = match path.kept {
      Some(segments) => segments,
      None => {
        self.syms.clear();
        self.syms.extend(
          self
            .raw
            .path_segments(path)
            .iter()
            .map(|&(sym, _): &(Sym, SimpleSpan)| sym),
        );
        let segments = self.builder.keep_segments(&self.syms);
        if let Some(path) = self.raw.paths.get_mut(row as usize) {
          path.kept = Some(segments);
        }
        segments
      }
    };
    self.builder.give_path(id, root, segments);
  }

  /// `node`'s cooked text, a string's or `i"…"` literal's, kept: `None` for a spelling the decoder
  /// refuses, which the lexer never makes.
  fn cooked(&mut self, node: u32, source: u32) -> Option<Text> {
    let slot = self.slot(node);
    if let Some(cooked) = self.read(slot).cooked {
      return cooked;
    }
    let raw = self.literal_written(node, source);
    let spelling = if matches!(self.kind(node), RawKind::Id) {
      raw.strip_prefix(b"i").unwrap_or(raw)
    } else {
      raw
    };
    self.scratch.clear();
    let cooked = if decode_string_value_to_string(spelling, &mut self.scratch).is_ok() {
      Some(self.builder.keep_text(&self.scratch))
    } else {
      None
    };
    self.update(slot, |kept: &mut Kept| kept.cooked = Some(cooked));
    cooked
  }

  /// The one character `node`, a string literal in `source`, decodes to, when it decodes to
  /// exactly one Unicode scalar value: `None` for any other length, or for a spelling the decoder
  /// refuses. Kept by node so a string read under `Options::char_from_string` is decoded at most
  /// once across repeated instantiations, without keeping its text in the model's text arena.
  fn single_char(&mut self, node: u32, source: u32) -> Option<char> {
    if let Some(&ch) = self.char_strings.get(&node) {
      return ch;
    }
    let ch = self.read_single_char(node, source);
    self.char_strings.insert(node, ch);
    ch
  }

  /// Reads the one character of `node`, a string literal in `source`, as
  /// [`single_char`](Self::single_char) keeps it.
  fn read_single_char(&mut self, node: u32, source: u32) -> Option<char> {
    if let Some(raw) = self.raw.nodes.get(node as usize)
      && raw.kept != UNREAD
      && let Some(cooked) = self.read(raw.kept as usize).cooked
    {
      let text = cooked?;
      let mut chars = self.builder.kept_text(text).chars();
      return match (chars.next(), chars.next()) {
        (Some(ch), None) => Some(ch),
        _ => None,
      };
    }
    self.scratch.clear();
    decode_string_value_to_string(self.literal_written(node, source), &mut self.scratch).ok()?;
    let mut chars = self.scratch.chars();
    match (chars.next(), chars.next()) {
      (Some(ch), None) => Some(ch),
      _ => None,
    }
  }

  /// The bytes of `node`, a number literal in `source`, without any trailing type suffix.
  fn digits(&self, node: u32, source: u32) -> &'p [u8] {
    let written = self.literal_written(node, source);
    let trim = match self.kind(node) {
      RawKind::Int(IntSpelling { suffix_len, .. })
      | RawKind::Float(FloatSpelling { suffix_len, .. }) => usize::from(suffix_len),
      _ => 0,
    };
    written
      .get(..written.len().saturating_sub(trim))
      .unwrap_or_default()
  }

  /// The integer primitive a suffixed integer node names, or `None` when it has no suffix.
  fn int_suffix(&self, node: u32, source: u32, suffix_len: u8) -> Option<IntPrimitive> {
    if suffix_len == 0 {
      return None;
    }
    LitInt::Decimal(self.literal_written(node, source))
      .suffix()
      .map(|suffix: IntSuffix| IntPrimitive::new(suffix.is_signed(), suffix.width()))
  }

  /// The primitive a suffixed number literal names, or `None` for an unsuffixed literal.
  fn literal_suffix(&self, node: u32, source: u32) -> Option<Primitive> {
    match self.kind(node) {
      RawKind::Int(IntSpelling { suffix_len, .. }) if suffix_len > 0 => self
        .int_suffix(node, source, suffix_len)
        .map(Primitive::Int),
      RawKind::Float(FloatSpelling {
        suffix: Some(FloatSuffixKind::F32),
        ..
      }) => Some(Primitive::F32),
      RawKind::Float(FloatSpelling {
        suffix: Some(FloatSuffixKind::F64),
        ..
      }) => Some(Primitive::F64),
      _ => None,
    }
  }

  /// The type `ty` as shown in a wrong-type refusal for a suffixed literal: formats named types
  /// with their complete type arguments (such as `NonZero<u16>`, `BTreeSet<u8>`,
  /// `HashMap<u8, i32>`) and lists iteratively under a fixed node bound so diagnostic text stays
  /// bounded whatever the type's nesting or arity.
  fn expected_name(&self, ty: Option<TyId>) -> String {
    const MAX_NODES: usize = 16;
    const MAX_ARGS: usize = 8;

    #[derive(Clone, Copy)]
    enum Part {
      Ty { ty: TyId, show_non_null: bool },
      Text(&'static str),
    }

    let Some(root) = ty else {
      return String::new();
    };
    let mut out = String::new();
    let mut stack: Vec<Part> = vec![Part::Ty {
      ty: root,
      show_non_null: false,
    }];
    let mut budget: usize = MAX_NODES;
    while let Some(part) = stack.pop() {
      match part {
        Part::Text(text) => out.push_str(text),
        Part::Ty { ty, show_non_null } => {
          let non_null = show_non_null && self.builder.ty_non_null(ty);
          if budget == 0 {
            out.push('…');
            if non_null {
              out.push('!');
            }
            continue;
          }
          budget -= 1;
          match self.builder.ty_shape(ty) {
            Some(Shape::Named(def)) => {
              let _ = core::write!(out, "{}", Excerpt(self.builder.def_name(def)));
              if non_null {
                stack.push(Part::Text("!"));
              }
              let args = self.builder.ty_args(ty);
              if !args.is_empty() {
                let forced_first = self.builder.def_collection(def).is_some();
                let shown = args.len().min(MAX_ARGS);
                stack.push(Part::Text(">"));
                if args.len() > shown {
                  stack.push(Part::Text(", …"));
                }
                for index in (0..shown).rev() {
                  stack.push(Part::Ty {
                    ty: args[index],
                    show_non_null: !(forced_first && index == 0),
                  });
                  if index > 0 {
                    stack.push(Part::Text(", "));
                  }
                }
                stack.push(Part::Text("<"));
              }
            }
            Some(Shape::List(element)) => {
              out.push('[');
              if non_null {
                stack.push(Part::Text("!"));
              }
              stack.push(Part::Text("]"));
              stack.push(Part::Ty {
                ty: element,
                show_non_null: true,
              });
            }
            Some(Shape::Param(param)) => {
              if let Some(written) = self.builder.type_param(param.def(), param.index()) {
                let _ = core::write!(out, "{}", Excerpt(self.builder.spelling(written.name)));
              } else {
                out.push('_');
              }
              if non_null {
                out.push('!');
              }
            }
            Some(Shape::Unresolved) | None => out.push('_'),
          }
        }
      }
    }
    out
  }

  /// The wrong-type help for a suffixed number literal `literal` of primitive type `actual` given
  /// where `expected` is expected, in `context`. Qualifies the primitive with `^::core::` when a
  /// shadowing type shares its spelling.
  fn suffix_mismatch_help(
    &self,
    literal: Excerpt<'_>,
    actual: Primitive,
    expected: Option<TyId>,
    context: MismatchContext,
  ) -> String {
    let actual_name = spelled(actual);
    if matches!(context, MismatchContext::Byte) {
      return format!(
        "`{literal}` has type `{actual_name}`, which does not match `u8`; a byte is an integer \
         from 0 to 2^8 - 1"
      );
    }
    let expected = self.expected_name(expected);
    let tail = match context {
      MismatchContext::Value => "typed literals do not widen or convert",
      MismatchContext::Collection(Collection::Set) => "a set is written `set!{ … }`",
      MismatchContext::Collection(Collection::Map) => "a map is written `map!{ key => value }`",
      MismatchContext::Byte | MismatchContext::Tie(_) | MismatchContext::NameTie(_) => "",
    };
    if actual_name == expected {
      format!(
        "`{literal}` has primitive type `^::core::{actual_name}`, which does not match \
         `{expected}`; {tail}"
      )
    } else {
      format!("`{literal}` has type `{actual_name}`, which does not match `{expected}`; {tail}")
    }
  }

  /// The help for a judged count `key` whose failure met a suffixed number mismatch, or a value of
  /// more than one member of a union, if any.
  fn suffixed_mismatch_help(&mut self, key: Reading) -> Option<String> {
    let mismatch = *self.mismatches.get(&key)?;
    match mismatch.context {
      MismatchContext::Tie(tie) => {
        let tree = self.tree_of(mismatch.node)?;
        return Some(self.tied_help(mismatch.node, tree, tie));
      }
      MismatchContext::NameTie(tie) => return Some(self.name_tie_help(mismatch.node, tie)),
      MismatchContext::Value | MismatchContext::Byte | MismatchContext::Collection(_) => {}
    }
    let raw = self.raw.nodes.get(mismatch.node as usize).copied()?;
    let actual = self.literal_suffix(mismatch.node, mismatch.source)?;
    let literal = Excerpt(self.raw.text(mismatch.source, raw.span));
    Some(self.suffix_mismatch_help(literal, actual, mismatch.expected, mismatch.context))
  }

  /// `node`, an integer of `radix`, as scanned, kept. Applies a folded prefix `-` inside a
  /// `const { … }` block.
  fn scanned(&mut self, node: u32, source: u32, radix: Radix) -> Option<Scanned> {
    let slot = self.slot(node);
    if let Some(scanned) = self.read(slot).scanned {
      return scanned;
    }
    let mut scanned = number::scan(self.digits(node, source), radix);
    if let Some(ref mut scanned) = scanned
      && self.raw.is_negated(node)
    {
      scanned.negative = true;
    }
    self.update(slot, |kept: &mut Kept| kept.scanned = Some(scanned));
    scanned
  }

  /// `node`'s magnitude, an integer of `radix` scanned as `scanned`, converted once and kept.
  fn converted(
    &mut self,
    node: u32,
    source: u32,
    radix: Radix,
    scanned: Scanned,
  ) -> Option<Converted> {
    let slot = self.slot(node);
    if let Some(converted) = self.read(slot).converted {
      return converted;
    }
    // A long decimal integer's conversion is quadratic in its digits: it is paid for first.
    let cost = match radix {
      Radix::Decimal => number::decimal_cost(scanned.significant),
      Radix::Hex | Radix::Octal | Radix::Binary => 0,
    };
    if cost > 0 && !self.charge_u64(cost) {
      self.update(slot, |kept: &mut Kept| kept.converted = Some(None));
      return None;
    }
    let start = self.magnitudes.len();
    number::magnitude(
      self.digits(node, source),
      radix,
      scanned.significant,
      &mut self.magnitudes,
      &mut self.limbs,
    );
    let magnitude = self.magnitudes.get(start..).unwrap_or_default();
    let converted = Converted {
      start: dense(start),
      len: dense(magnitude.len()),
      bits: number::bit_length(magnitude),
      power: number::is_power_of_two(magnitude),
    };
    self.update(slot, |kept: &mut Kept| {
      kept.converted = Some(Some(converted))
    });
    Some(converted)
  }

  /// The magnitude `converted` holds.
  fn magnitude(&self, converted: Converted) -> &[u8] {
    let start = converted.start as usize;
    self
      .magnitudes
      .get(start..start.saturating_add(converted.len as usize))
      .unwrap_or_default()
  }

  /// `node`'s row of the model's integer table, `node` being one of `tree`'s, negative when
  /// `negative`, of the magnitude `converted`: made the first time a type it fits asks, and kept.
  fn int_row(&mut self, node: u32, tree: RawTree, negative: bool, converted: Converted) -> u32 {
    let slot = self.slot(node);
    if let Some(row) = self.read(slot).int {
      return row;
    }
    let text = self.text(node, tree);
    let start = converted.start as usize;
    let magnitude = self
      .magnitudes
      .get(start..start.saturating_add(converted.len as usize))
      .unwrap_or_default();
    let row = self.builder.push_int(negative, magnitude, text);
    self.update(slot, |kept: &mut Kept| kept.int = Some(row));
    row
  }

  /// What `node`, a float or an integer, reads as where a float is expected, kept: a decimal one
  /// by the standard parser, its exponent read first, a hexadecimal float by its top 64 bits, and
  /// a hexadecimal, octal or binary integer by its magnitude, when it is no longer than
  /// `FLOAT_BITS` bits could be.
  fn float_read(&mut self, node: u32, source: u32) -> Option<Float> {
    let slot = self.slot(node);
    if let Some(read) = self.read(slot).float {
      return read;
    }
    let negated = self.raw.is_negated(node);
    let read = match self.kind(node) {
      RawKind::Float(FloatSpelling { hex: false, .. })
      | RawKind::Int(IntSpelling {
        radix: Radix::Decimal,
        ..
      }) => number::decimal_float(self.digits(node, source)).map(|mut float: Float| {
        if negated {
          float.value = float.value.map(|v| -v);
          float.single = float.single.map(|v| -v);
        }
        float
      }),
      RawKind::Float(FloatSpelling { hex: true, .. }) => {
        number::hex_float(self.digits(node, source)).map(|mut float: Float| {
          if negated {
            float.value = float.value.map(|v| -v);
            float.single = float.single.map(|v| -v);
          }
          float
        })
      }
      RawKind::Int(IntSpelling { radix, .. }) => match self.scanned(node, source, radix) {
        // A hexadecimal, octal or binary integer, which costs nothing to convert.
        Some(scanned) if scanned.significant <= number::max_digits(radix, FLOAT_BITS) => self
          .converted(node, source, radix, scanned)
          .map(|converted: Converted| {
            number::magnitude_float(scanned.negative, self.magnitude(converted))
          }),
        Some(_) => Some(Float {
          value: None,
          single: None,
        }),
        None => None,
      },
      _ => None,
    };
    self.update(slot, |kept: &mut Kept| kept.float = Some(read));
    read
  }

  /// `node`'s row of the model's float table, `node` being one of `tree`'s, of `value`, its value
  /// in `f32` when `single` and in `f64` otherwise: made the first time a type of that width it
  /// fits asks, and kept, one row for each width.
  fn float_row(&mut self, node: u32, tree: RawTree, value: f64, single: bool) -> u32 {
    let slot = self.slot(node);
    let kept = self.read(slot);
    let made = if single {
      kept.single_row
    } else {
      kept.float_row
    };
    if let Some(row) = made {
      return row;
    }
    let text = self.text(node, tree);
    let row = self.builder.push_float(value, text);
    self.update(slot, |kept: &mut Kept| {
      if single {
        kept.single_row = Some(row);
      } else {
        kept.float_row = Some(row);
      }
    });
    row
  }

  /// Spends `steps` of `Limits::max_value_steps`, or spends none and answers that the budget
  /// cannot pay them. What the meter leaves unpaid for spends none, and is always made.
  fn charge(&mut self, steps: u32) -> bool {
    !self.metered || self.values.charge(steps)
  }

  /// Spends `steps` of `Limits::max_value_steps`, or spends none and answers that the budget
  /// cannot pay them, including when `steps` does not fit in `u32`. What the meter leaves unpaid
  /// for spends none, and is always made.
  fn charge_u64(&mut self, steps: u64) -> bool {
    !self.metered || u32::try_from(steps).is_ok_and(|steps: u32| self.values.charge(steps))
  }

  /// Spends `rows` steps of `Limits::max_value_steps` and `rows` values of `Limits::max_values`,
  /// for as many rows that no literal writes: all of both or none, the steps asked first. `Err`
  /// with the budget that cannot pay, nothing spent. What the meter leaves unpaid for spends none,
  /// and is always made.
  fn charge_rows(&mut self, rows: u32) -> Result<(), Budget> {
    if !self.metered {
      return Ok(());
    }
    if rows > self.values.left() {
      return Err(Budget::Steps);
    }
    if !self.raw.budget.charge(rows) {
      return Err(Budget::Values);
    }
    self.values.take(rows);
    Ok(())
  }

  /// Reports `refused`, a node written in `tree`, that does not fit, the value it
  /// stands in being expected of `ty`, when `mode` is written; a copy says nothing and searches for
  /// no near miss. A node lowering reported says nothing either, as
  /// [`reported_by_lowering`](Self::reported_by_lowering) says.
  fn refuse(&mut self, refused: Refused, tree: RawTree, ty: Option<TyId>, mode: Mode) {
    let source = tree.source;
    let Mode::Written(site) = mode else {
      return;
    };
    if let Why::ExprFailed(fail_idx) = refused.why {
      self.report_expr_fail(fail_idx, tree, ty, mode);
      return;
    }
    let Some(raw) = self.raw.nodes.get(refused.node as usize).copied() else {
      return;
    };
    if self.reported_by_lowering(refused.node) {
      return;
    }
    let at = Location::new(source, raw.span);
    if let Why::Collision(collision) = refused.why {
      self.report_collision(at, collision);
      return;
    }
    match refused.why {
      Why::Tie(tie) => {
        self.report_tie(at, refused.node, tree, tie);
        return;
      }
      Why::NameTie(tie) => {
        self.report_name_tie(at, refused.node, tie);
        return;
      }
      Why::Disagree(disagree) => {
        self.report_disagree(source, disagree);
        return;
      }
      Why::Collides(Collides { node, collision }) => {
        if let Some(name) = self.raw.nodes.get(node as usize).copied() {
          self.report_collision(Location::new(source, name.span), collision);
        }
        return;
      }
      _ => {}
    }
    if let Why::Nameless(head) = refused.why {
      self.report_nameless(head, tree, ty);
      return;
    }
    // A `resource-limit` is said once for each place and kind of limit.
    let spent = match refused.why {
      Why::Costly(_) => Some(Spent::ValueSteps),
      Why::Unbuilt(stop) => Some(stop.spent(Spent::ValueSteps)),
      _ => None,
    };
    if let Some(spent) = spent {
      self.limits_said = self.limits_said.saturating_add(1);
      if !self.types.say_limit(at, spent) {
        return;
      }
    }
    let literal = Excerpt(self.raw.text(source, raw.span));
    let name: &[u8] = match ty.and_then(|ty: TyId| self.builder.ty_shape(ty)) {
      Some(Shape::Named(def)) => self.builder.def_name(def),
      _ => b"",
    };
    let name = Excerpt(name);
    let width = Coded::Kind(DiagnosticKind::WidthOverflow);
    let (coded, message, help): (Coded, String, Option<String>) = match refused.why {
      Why::Null => (
        Coded::Site,
        String::from("`null` is given where a non-null value is expected"),
        None,
      ),
      Why::Kind => {
        if let Some(actual) = self.literal_suffix(refused.node, source) {
          let expected = self.expected_name(ty);
          (
            Coded::Site,
            format!("`{literal}` is no value of `{expected}`"),
            Some(self.suffix_mismatch_help(literal, actual, ty, MismatchContext::Value)),
          )
        } else {
          let expects_char = ty.and_then(|ty: TyId| match self.builder.ty_shape(ty) {
            Some(Shape::Named(def)) => self.primitive(def),
            _ => None,
          }) == Some(Primitive::Char);
          let help = if expects_char && matches!(raw.kind, RawKind::String) {
            Some(String::from(if self.types.options().char_from_string() {
              "a string given for `char` under `Options::char_from_string` must contain exactly \
               one character"
            } else {
              "a `char` literal uses single quotes, such as `'a'`; a one-character string fits \
               only under `Options::char_from_string`"
            }))
          } else if let RawKind::Path(row) = raw.kind
            && self.constants.is_some()
            && let Some(path) = self.raw.paths.get(row as usize).copied()
            && matches!(path.root, Root::Relative)
            && self.raw.path_segments(path).len() == 1
          {
            self
              .scopes
              .nearest_constant(&*self.builder, tree.module, self.raw.text(source, raw.span))
              .map(|spelled: &[u8]| format!("did you mean the constant `{}`?", Excerpt(spelled)))
          } else {
            None
          };
          let help = if ty.is_some_and(|ty: TyId| {
            matches!(
              self.builder.ty_shape(ty),
              Some(Shape::Named(def)) if self.builder.def_kind(def) == Some(DefKind::Interface)
            )
          }) {
            Some(String::from(INTERFACE_HELP))
          } else {
            help
          };
          (
            Coded::Site,
            format!("`{literal}` is no value of `{name}`"),
            help,
          )
        }
      }
      Why::Range(range) => (
        if !raw.kind.is_suffixed() && range.signed && range.width == 32 {
          Coded::Site
        } else {
          width
        },
        format!("`{literal}` is out of the range of `{name}`"),
        Some(range_help(range)),
      ),
      Why::Infinite => {
        if raw.kind.is_suffixed() {
          (
            width,
            format!("`{literal}` is out of the range of `{name}`, a 64-bit float"),
            Some(String::from(
              "a 64-bit float holds the values below 2^1024 - 2^970 in magnitude; one of that \
               magnitude or more rounds to infinity",
            )),
          )
        } else {
          (
            Coded::Site,
            format!("`{literal}` is not finite as a 64-bit float, which `{name}` is"),
            None,
          )
        }
      }
      Why::Single => (
        width,
        format!("`{literal}` is out of the range of `{name}`, a 32-bit float"),
        Some(String::from(
          "a 32-bit float holds the values below 2^128 - 2^103 in magnitude; one of that \
           magnitude or more rounds to infinity",
        )),
      ),
      Why::Zero => (
        Coded::Kind(DiagnosticKind::NonZeroZero),
        format!("`{literal}` is zero, and `{name}` is never zero"),
        None,
      ),
      Why::Byte => {
        if let Some(actual) = self.literal_suffix(refused.node, source) {
          let actual_name = spelled(actual);
          (
            Coded::Site,
            format!(
              "each element of a list given for `{name}` is a byte (`u8`), and `{literal}` has \
               type `{actual_name}`"
            ),
            Some(self.suffix_mismatch_help(literal, actual, ty, MismatchContext::Byte)),
          )
        } else {
          (
            Coded::Site,
            format!("each element of a list given for `{name}` is a byte, and `{literal}` is none"),
            Some(String::from("a byte is an integer from 0 to 2^8 - 1")),
          )
        }
      }
      Why::ByteRange => (
        width,
        format!(
          "`{literal}` is out of the range of a byte, which each element of a list given for \
           `{name}` is"
        ),
        Some(String::from("a byte is an integer from 0 to 2^8 - 1")),
      ),
      Why::NoValue(NoSuchValue { def, name: wanted }) => {
        let builder: &ModelBuilder = &*self.builder;
        let first = (def, Sym::new(0));
        let last = (def, Sym::new(u32::MAX));
        let mut candidates = self
          .members
          .range(first..=last)
          .map(|(&(_, sym), _): (&(DefId, Sym), &MemberId)| builder.spelling(sym));
        let near: Option<String> = self
          .scopes
          .nearest(builder.spelling(wanted), &mut candidates)
          .map(|spelled: &[u8]| format!("did you mean `{}`?", Excerpt(spelled)));
        (
          Coded::Site,
          format!("`{literal}` names no value of the enum `{name}`"),
          near,
        )
      }
      Why::Costly(digits) => {
        let cost = number::decimal_cost(digits);
        let max = self.values.max();
        (
          Coded::Kind(DiagnosticKind::ResourceLimit),
          format!(
            "converting this decimal integer of {digits} digits takes {cost} steps, more than \
             is left of `Limits::max_value_steps`, {max}, the steps the analysis may take to \
             complete values"
          ),
          Some(String::from(
            "raise the limit with `Limits::with_max_value_steps`, or write the integer in \
             hexadecimal, which costs nothing to convert",
          )),
        )
      }
      Why::Required(RequiredField { def, field }) => {
        let builder: &ModelBuilder = &*self.builder;
        let field: &[u8] = match builder.member_name(field) {
          Some(sym) => builder.spelling(sym),
          None => b"",
        };
        (
          Coded::Schema(SchemaCode {
            code: schema::MISSING_REQUIRED_INPUT_OBJECT_FIELD,
            label: "missing required input object field",
          }),
          format!(
            "the field `{}` of `{}` is required, and `null` is given",
            Excerpt(field),
            Excerpt(builder.def_name(def))
          ),
          None,
        )
      }
      Why::OneOf(OneOfCount { def, written }) => (
        Coded::Site,
        format!(
          "`{}` is a OneOf input object, which takes exactly one field, and this literal writes \
           {written}",
          Excerpt(self.builder.def_name(def))
        ),
        None,
      ),
      Why::OneOfNull(def) => (
        Coded::Site,
        format!(
          "`{}` is a OneOf input object, and the one field this literal writes is `null`",
          Excerpt(self.builder.def_name(def))
        ),
        None,
      ),
      Why::Collection(expected) => {
        let (message, help) = match expected {
          Some(collection) => {
            let (kind_name, syntax) = match collection {
              Collection::Set => ("set", "a set is written `set!{ … }`"),
              Collection::Map => ("map", "a map is written `map!{ key => value }`"),
            };
            let message = format!(
              "`{literal}` is no value of `{name}`, a {kind_name}, which takes a {kind_name} \
               literal"
            );
            let help = match self.literal_suffix(refused.node, source) {
              Some(actual) => self.suffix_mismatch_help(
                literal,
                actual,
                ty,
                MismatchContext::Collection(collection),
              ),
              None => String::from(syntax),
            };
            (message, Some(help))
          }
          None if matches!(raw.kind, RawKind::Set) => (
            format!("`{literal}` is a set literal, and `{name}` is no set"),
            None,
          ),
          None => (
            format!("`{literal}` is a map literal, and `{name}` is no map"),
            None,
          ),
        };
        (
          Coded::Kind(DiagnosticKind::CollectionLiteral),
          message,
          help,
        )
      }
      Why::BlockForKept => (
        Coded::Kind(DiagnosticKind::InvalidOperand),
        format!(
          "`{name}` is a custom scalar, which cannot take a `const {{ … }}` block or a literal \
           written inside one"
        ),
        Some(String::from(
          "write plain literals outside a block, or name a constant of the scalar's type",
        )),
      ),
      Why::NoMember(union) => {
        let help = self.unmatched_help(refused.node, tree, union);
        (
          Coded::Site,
          format!(
            "`{literal}` is a value of no member of `{}`",
            self.expected_name(Some(union))
          ),
          Some(help),
        )
      }
      Why::Ascription(written) if ty.is_some_and(|ty: TyId| self.is_union(ty)) => {
        let written = self.expected_name(Some(written));
        let expected = self.expected_name(ty);
        let help = ty.map(|ty: TyId| self.no_member_help(ty));
        (
          Coded::Site,
          format!(
            "`{literal}` is of the type `{written}`, which is no member of the union `{expected}`"
          ),
          help,
        )
      }
      Why::Ascription(written) => {
        let written = self.expected_name(Some(written));
        let interface = ty.is_some_and(|ty: TyId| {
          matches!(
            self.builder.ty_shape(ty),
            Some(Shape::Named(def)) if self.builder.def_kind(def) == Some(DefKind::Interface)
          )
        });
        let expected = self.expected_name(ty);
        if interface {
          (
            Coded::Site,
            format!(
              "`{literal}` is of the type `{written}`, which is no object type that implements `{expected}`"
            ),
            Some(String::from(INTERFACE_HELP)),
          )
        } else {
          (
            Coded::Site,
            format!("`{literal}` is of the type `{written}`, and `{expected}` is expected"),
            Some(String::from(
              "a type written before a value says what the value is, and converts nothing: write \
               the type expected, or leave it out",
            )),
          )
        }
      }
      Why::Head(head) => (
        Coded::Site,
        format!(
          "`{}` names no type, and `{literal}` writes it before a value",
          Excerpt(self.head_text(head, tree))
        ),
        Some(self.head_help(head, tree, ty).into_owned()),
      ),
      Why::ExprFailed(_)
      | Why::Silent
      | Why::Collision(_)
      | Why::Nameless(_)
      | Why::Tie(_)
      | Why::NameTie(_)
      | Why::Disagree(_)
      | Why::Collides(_) => return,
      Why::Unbuilt(stop) => {
        let Message { text, help } = self.stopped(stop, "this value takes");
        (
          Coded::Kind(DiagnosticKind::ResourceLimit),
          text,
          Some(help.into_owned()),
        )
      }
    };
    let mut report = match coded {
      Coded::Kind(kind) => Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .primary_label(kind.title()),
      Coded::Site => {
        let (code, label) = site.refusal();
        Diagnostic::builder(code, at).primary_label(label)
      }
      Coded::Schema(SchemaCode { code, label }) => {
        Diagnostic::builder(code, at).primary_label(label)
      }
    }
    .message(message);
    if matches!(
      refused.why,
      Why::Byte | Why::ByteRange | Why::Required(_) | Why::OneOfNull(_)
    ) && let Some(const_def) = self.constant_at(refused.node, tree)
    {
      let const_loc = self.builder.def_location(const_def);
      if !const_loc.is_entire() {
        report = report.label(const_loc, "constant defined here");
      }
    }
    if let Some(help) = help {
      report = report.help(help);
    }
    self.reporter.report(report.build());
  }

  /// Reports that telling apart what constants give the set, or the map's keys, as `held` says,
  /// written at `at` passes `Limits::max_value_steps`: once for each place, as every
  /// `resource-limit`.
  fn search_limit(&mut self, at: Location, held: Held) {
    let what = match held {
      Held::Map => "the keys of this map",
      Held::List | Held::Set => "the elements of this set",
    };
    let message = Message {
      text: format!(
        "telling apart {what}, which constants give, passes `Limits::max_value_steps`, {}, the \
         steps the analysis may take to complete values",
        self.values.max()
      ),
      help: Cow::Borrowed(
        "raise the limit with `Limits::with_max_value_steps`, or name fewer constants there",
      ),
    };
    self.report_limit(at, Spent::ValueSteps, message);
  }

  /// Reports that the lists a value written at `at` stands for are past `budget`: once for each
  /// place and budget, as every `resource-limit`.
  fn lone_limit(&mut self, at: Location, budget: Budget) {
    let message = match budget {
      Budget::Steps => Message {
        text: format!(
          "the lists this value stands for, written where a list is expected, pass \
           `Limits::max_value_steps`, {}, the steps the analysis may take to complete values",
          self.values.max()
        ),
        help: Cow::Borrowed(
          "raise the limit with `Limits::with_max_value_steps`, or write the lists",
        ),
      },
      Budget::Values => Message {
        text: format!(
          "the lists this value stands for, written where a list is expected, pass \
           `Limits::max_values`, {}, the values the analysis may read and make",
          self.raw.budget.max()
        ),
        help: Cow::Borrowed("raise the limit with `Limits::with_max_values`, or write the lists"),
      },
    };
    self.report_limit(at, budget.spent(), message);
  }
}

/// The verdict of a count that reads a type `stop` kept from being built under type arguments.
fn unbuilt_count(stop: Stop) -> Count {
  match stop {
    Stop::Steps => Count::Past,
    Stop::Built(limit) => Count::Unbuilt(limit),
  }
}

/// Resolves `keyed[position]` into a zero-copy [`MemberKey`] without copying large payloads.
fn member_key_at<'k>(
  key_bytes: &'k [u8],
  keyed: &[Keyed],
  builder: &'k ModelBuilder,
  magnitudes: &'k [u8],
  position: usize,
) -> MemberKey<'k> {
  MemberKey {
    member: keyed.get(position).and_then(|keyed: &Keyed| keyed.member),
    key: key_slice_at(key_bytes, keyed, builder, magnitudes, position),
  }
}

/// The canonical bytes of `keyed[position]`, borrowed.
fn key_slice_at<'k>(
  key_bytes: &'k [u8],
  keyed: &[Keyed],
  builder: &'k ModelBuilder,
  magnitudes: &'k [u8],
  position: usize,
) -> KeySlice<'k> {
  let Some(&Keyed { key, .. }) = keyed.get(position) else {
    return KeySlice::Bytes(&[]);
  };
  match key {
    KeyRef::Small(range) => KeySlice::Bytes(
      key_bytes
        .get(range.start as usize..range.end as usize)
        .unwrap_or_default(),
    ),
    KeyRef::Text(text) => KeySlice::Bytes(builder.kept_text(text).as_bytes()),
    KeyRef::Bytes(bytes) => KeySlice::Bytes(builder.kept_bytes(bytes)),
    KeyRef::ScratchBytes(ByteSpan { start, len }) => {
      KeySlice::Bytes(run_of(magnitudes, start, len))
    }
    KeyRef::Int(Digits {
      negative,
      start,
      len,
    }) => KeySlice::Signed(u8::from(negative), run_of(magnitudes, start, len)),
    KeyRef::IntRow(row) => match builder.int_row(row) {
      Some((negative, magnitude, _)) => {
        KeySlice::Signed(u8::from(negative && !magnitude.is_empty()), magnitude)
      }
      None => KeySlice::Bytes(&[]),
    },
  }
}

/// The run of `pool` from `start`, `len` bytes long: none past it.
fn run_of(pool: &[u8], start: u32, len: u32) -> &[u8] {
  let start = start as usize;
  pool
    .get(start..start.saturating_add(len as usize))
    .unwrap_or_default()
}

/// What `range` holds, as a formula: a width is the one number it writes.
fn range_help(range: Range) -> String {
  let Range {
    signed,
    width,
    non_zero,
  } = range;
  let except = if non_zero { ", but zero" } else { "" };
  if width == 0 {
    String::from("it holds 0 alone")
  } else if signed {
    let high = width - 1;
    format!("it holds the integers from -2^{high} to 2^{high} - 1{except}")
  } else {
    format!("it holds the integers from 0 to 2^{width} - 1{except}")
  }
}

/// Decodes an inline byte string literal (`b"…"`) into `out`, handling GraphQL escapes (`\"`,
/// `\\`, `\/`, `\b`, `\f`, `\n`, `\r`, `\t`, `\uXXXX` including surrogate pairs, `\u{…}`), `\xHH`
/// raw byte escapes, and UTF-8 body bytes.
fn decode_byte_string(raw: &[u8], out: &mut Vec<u8>) -> Result<(), ()> {
  let body = raw
    .strip_prefix(b"b\"")
    .and_then(|s| s.strip_suffix(b"\""))
    .ok_or(())?;
  let mut i = 0;
  while i < body.len() {
    if body[i] != b'\\' {
      let start = i;
      while i < body.len() && body[i] != b'\\' {
        i += 1;
      }
      out.extend_from_slice(&body[start..i]);
      continue;
    }
    i += 1;
    let esc = *body.get(i).ok_or(())?;
    i += 1;
    match esc {
      b'"' => out.push(b'"'),
      b'\\' => out.push(b'\\'),
      b'/' => out.push(b'/'),
      b'b' => out.push(0x08),
      b'f' => out.push(0x0C),
      b'n' => out.push(b'\n'),
      b'r' => out.push(b'\r'),
      b't' => out.push(b'\t'),
      b'x' => {
        let hi = hex_nibble(*body.get(i).ok_or(())?).ok_or(())?;
        let lo = hex_nibble(*body.get(i + 1).ok_or(())?).ok_or(())?;
        out.push((hi << 4) | lo);
        i += 2;
      }
      b'u' => {
        let ch = if body.get(i) == Some(&b'{') {
          i += 1;
          let start = i;
          let mut value: u32 = 0;
          while let Some(&b) = body.get(i) {
            if b == b'}' {
              break;
            }
            let nibble = hex_nibble(b).ok_or(())?;
            value = value.checked_mul(16).ok_or(())? | u32::from(nibble);
            i += 1;
          }
          if i == start || body.get(i) != Some(&b'}') {
            return Err(());
          }
          i += 1;
          char::from_u32(value).ok_or(())?
        } else {
          let u1 = hex_u16(body.get(i..i + 4).ok_or(())?).ok_or(())?;
          i += 4;
          if (0xD800..=0xDBFF).contains(&u1) {
            if body.get(i..i + 2) != Some(b"\\u") {
              return Err(());
            }
            i += 2;
            let u2 = hex_u16(body.get(i..i + 4).ok_or(())?).ok_or(())?;
            i += 4;
            if !(0xDC00..=0xDFFF).contains(&u2) {
              return Err(());
            }
            let cp = 0x10000 + ((u32::from(u1) - 0xD800) << 10) + (u32::from(u2) - 0xDC00);
            char::from_u32(cp).ok_or(())?
          } else {
            char::from_u32(u32::from(u1)).ok_or(())?
          }
        };
        let mut buf = [0u8; 4];
        out.extend_from_slice(ch.encode_utf8(&mut buf).as_bytes());
      }
      _ => return Err(()),
    }
  }
  Ok(())
}

fn hex_nibble(byte: u8) -> Option<u8> {
  match byte {
    b'0'..=b'9' => Some(byte - b'0'),
    b'a'..=b'f' => Some(byte - b'a' + 10),
    b'A'..=b'F' => Some(byte - b'A' + 10),
    _ => None,
  }
}

fn hex_u16(bytes: &[u8]) -> Option<u16> {
  if bytes.len() != 4 {
    return None;
  }
  let mut value: u16 = 0;
  for &b in bytes {
    value = (value << 4) | u16::from(hex_nibble(b)?);
  }
  Some(value)
}
