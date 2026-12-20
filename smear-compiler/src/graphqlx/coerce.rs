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
//!    none takes, as a section below says; the unresolved type, an object, an interface, a union
//!    or a directive; `NonZero` of what is no nullable integer primitive at least one bit wide;
//!    and a collection of another count of type arguments than its collection has, or one its own
//!    package makes both a set and a map. The type is another rule's or phase's to refuse, and
//!    that is asked before `null` is.
//! 2. `null` is `null` where its type is nullable, and does not fit where it is not.
//! 3. By the type, without its `!`: a list takes a list, each element coerced against its
//!    element, and any other node is a lone value, which stands for the one-element list that
//!    holds it, a list for each level of list the type has more than the node, each level one row
//!    at the node; a set, a scalar its own package makes one, an extern one among them, a set
//!    literal, each element coerced against the type's one argument, and a map a map literal, each
//!    key coerced against the type's first argument and each value against its second, a key or
//!    an element non-null there however it is written; `bool` a boolean; `char` a `char` literal
//!    (or, under `Options::char_from_string`, a one-character string); an integer primitive an
//!    integer in its width's range, read at any length (a suffixed integer matching that exact
//!    width and signedness alone); `f32` and `f64` a float of no other suffix, or an unsuffixed
//!    integer, whose value, the literal rounded once to that type, is finite, an `f32` kept
//!    widened to an `f64`, which is exact; `string` a string, cooked; `id` a string, or an
//!    unsuffixed integer in `i32`'s range, kept an integer; `bytes` a string, its UTF-8 encoding,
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
//! Which types occurrences write is read once, before the walk: the nullable form of each closed
//! instantiation of a generic definition that a supplied package's type occurrence has, as the
//! check at each instantiation reads them. A literal asks at its first copy that does not fit of
//! a default that check records, once. Whether a rebuild made a type says only whether a copy
//! against it is judged.
//!
//! A copy reports nothing: whether it fits reaches whoever asked for its outermost count. A
//! default whose copy would hold a copy of itself is not copied, and is judged all the same, by
//! what its count reached: one of its nodes that does not fit is reported as a copy's would be.
//!
//! # At each instantiation
//!
//! A value of a generic definition whose expected type names its type parameters stays a
//! `Literal`, and is recorded under the definition, in the walk's order: of a type, a default of
//! one of its members, an input field's or a field argument's; and an argument of an application
//! on the definition or on one of its members, a directive's arguments among them, whose type,
//! under the application's open type arguments, names them, written or copied from its
//! directive's default. So is an argument such an application leaves out with no default, whose
//! type there is a bare nullable type parameter of the definition: whether it is required is each
//! instantiation's to say. But where that parameter is a collection's key or element, which every
//! instantiation makes non-null however it is written or filled, the argument is required in
//! each: left out, it is the application's own mistake, `missing-required-directive-argument` at
//! its path, with a label at the argument, reported once whatever uses the collection has, and
//! recorded nowhere. Nor is a whole `null` no instantiation takes recorded: it is refused at once,
//! as the next section says. Nor is anything a contribution the orphan rule refuses writes, nor an
//! application it refuses, as `rules::accepted` answers: what it writes is coerced where it is
//! written all the same, and judged at no instantiation, written or derived. Its members still
//! shape the definition every check reads, where a value is written and at each instantiation,
//! written or derived alike: an input object's fields and an enum's values are indexed from every
//! contribution, a refused extension's among them. A generic directive's own arguments' defaults
//! are judged where its applications leave them out, but for such a `null`, and recorded nowhere.
//! When the walk has ended, each type
//! occurrence a supplied package writes, in id order, whose type is a closed named type of a
//! definition with recorded rows, and then each application a supplied package writes, in id
//! order, whose type is a closed instantiation of its directive, asks that instantiation's
//! verdict, made once for its nullable form and kept: each recorded row in turn, a step paid
//! before it is asked, its type read under the instantiation's arguments, until one does not
//! hold: a value whose count, judged there, does not fit, or an argument left out whose type
//! there is non-null. Each occurrence, or application, of an instantiation whose verdict fails is
//! reported once: a value with its site code, `invalid-default-value` or
//! `invalid-directive-argument-value`, labelled at the value; an argument left out
//! `missing-required-directive-argument`, labelled at the application that leaves it out and at
//! the argument. Each one a limit stopped is `resource-limit`. A value stays its definition's
//! `Literal`, and the check makes no row. A count that meets itself is judged by what it reached,
//! as an exact one is: the cycle is reported where the count meets itself, below, and a value
//! that does not fit is
//! reported all the same.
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
//! its omission alone; and the check of a derived instantiation passes over a row whose value's
//! count, against the type it takes there, is owned, to its next row. A default its declaration
//! refuses, a whole `null` no instantiation takes, is that declaration's alone, as the next section
//! says: a copy of it reports nothing, and so claims nothing; it makes no copy that holds it not
//! fit, and so no count beneath a claimed one holds it; and it is recorded for none, so no derived
//! instantiation judges it. A derived instantiation of a definition that grows is not checked, nor
//! what only it derives: a value written under such a type is judged where it is written.
//!
//! # A `null` no instantiation takes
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
//! counted.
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
//! counting, and each count made already that is asked for again; each default asked for that
//! needs itself; each required argument, and each required field of an object literal, found
//! left out; each node of a judged count; each field an object literal writes, one its input
//! object does not declare included, the first time a count reads the literal against that input
//! object; each identity of a set's element or a map's key a judged count renders to search them
//! for one held twice, a step for each 64 bytes of it or part, once for each literal and the type
//! its identities are read against; each node a rebuild of a member's type under type
//! arguments looks at, its root included, once for each type and instantiation; each argument or
//! field that may be required left out where the type arguments are complete; each pair of a
//! closed instantiation checked, written, applied or derived, and a row recorded under its
//! definition; and, building the closure of derived instantiations, each node a rebuild of a
//! position under an instantiation's arguments looks at, once for each type and instantiation, and
//! each generic named type or list a walk of the closure puts on its stack. So
//! is the one reading that is more than linear: a decimal integer of more than 38
//! significant digits, the most `u128` arithmetic reads whatever they spell, is converted nine
//! digits at a time over a vector of limbs, and that is charged first, an upper bound of its limb
//! updates; one the budget cannot pay for is `resource-limit` where it is written, and
//! unresolved. A shorter one is read in `u128` arithmetic, and a hexadecimal, octal or binary one
//! in one pass, each for nothing. Past it a lone value is unresolved, and
//! `resource-limit` where it is written; an application is `resource-limit` once, at its path, its
//! written arguments still coerced, a copy made whole or not at all, and the rest of its
//! directive's list not read; and an object literal likewise, once, at the literal, its written
//! fields still coerced and no more of its defaults read. The built-in library's own values are
//! charged nothing, and neither is a copy made for an application it writes, whose count reads
//! nothing and is never stopped at the budget; a copy of one of its defaults made for an
//! application a supplied package writes is charged.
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
  instantiate::{applies, binding, own_package},
  model::{
    Applied, Bytes, Collection, ConstantUse, DefKind, Expr, IntPrimitive, Keys, LiteralKind,
    MemberKind, ModelBuilder, ObjectEntry, Primitive, Resolution, Shape, Text, TypeParamRef,
    Written,
  },
  raw::{
    FloatSpelling, FloatSuffixKind, IntSpelling, Radix, RawArgument, RawKind, RawNode, RawPath,
    RawTree, RawValues, UNREAD,
  },
  resolve::{
    ConstantLookup, ParamName, Position, Request, Resolved, Root, Scopes, Segment, Wanted,
  },
  rules::{Accepted, Meanings, accepted, accepts_application},
  set::ROOT,
  source::SourceMap,
  types::{Counter, Limit, Spent, Stop, Types},
};

mod bigint;
mod constant;
mod defaults;
mod derived;
mod expr;
mod generic_defaults;
mod number;
mod spelling;
mod typed;
mod union;

use constant::Constants;
use defaults::{DefaultNode, DefaultsState, MissingDefaultHit};
use expr::ExprState;
use number::{Float, Scanned};
use spelling::Growth;
use union::UnionState;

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

/// Makes the model's values of `raw`, the values lowering read, in `builder`, whose declarations
/// are `declarations`, whose scopes are `scopes` and whose sources `sources` numbers, with the type
/// services and limits of `types`, reporting into `reporter`: each member's default and each
/// application's arguments, in the model's walk; then the check of the model's arenas.
pub(crate) fn coerce<'a>(
  raw: RawValues<'a>,
  declarations: &Declarations<'_, '_>,
  scopes: &Scopes<'_>,
  sources: &SourceMap,
  types: &mut Types,
  builder: &mut ModelBuilder,
  reporter: &mut Reporter,
) -> DefaultsPass<'a> {
  let builtins = Builtins {
    non_zero: binding(declarations, builder, CORE, TYPE, b"NonZero"),
    string: binding(declarations, builder, ALLOC, TYPE, b"string"),
    id: binding(declarations, builder, ALLOC, TYPE, b"id"),
    bytes: binding(declarations, builder, ALLOC, TYPE, b"bytes"),
    type_ref: binding(declarations, builder, CORE, TYPE, b"TypeRef"),
  };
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
  // Every enum's values and every input object's fields, the first of each name: what an enum
  // value's name, and an object literal's field, is looked up by.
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
    if !matches!(kind, Some(DefKind::Enum | DefKind::InputObject))
      && !((raw.has_field_defaults || !raw.def_defaults.is_empty())
        && kind == Some(DefKind::Object))
    {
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
    keys,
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
    judge_byte_strings: BTreeMap::new(),
    judge_expr_bytes: Vec::new(),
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
    owned_counts: BTreeSet::new(),
    beneath: BTreeMap::new(),
    claimed: BTreeSet::new(),
    paid: 0,
    copied: 0,
    levels: BTreeMap::new(),
    chain: Vec::new(),
    enum_aliases: BTreeMap::new(),
    bare_aliases: None,
    constants: None,
    exprs: None,
    checking_instantiations: false,
    current_default: None,
    defaults: DefaultsState::default(),
    unions: UnionState::default(),
    raw_type_tys: BTreeMap::new(),
    bare_instantiations: Vec::new(),
    tree_saw_open_typed: false,
  };
  coercion.list_arguments();
  coercion.list_fields();
  coercion.list_cycled();
  coercion.list_written();
  coercion.list_refused();
  coercion.list_field_default_owners();
  if !coercion.raw.constants.is_empty() {
    coercion.prepare_constants();
  }
  for index in 0..coercion.builder.def_count() {
    let def = DefId::new(index);
    if let Some(tree) = coercion.constant_tree(def) {
      let ty = coercion.constant_type(def);
      if let Some(value) = coercion.value(tree, ty, Mode::Written(Site::Constant), None) {
        coercion.builder.set_constant_value(def, value);
      }
    }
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
    coercion.def_default(def);
  }
  coercion.owner = None;
  let count = coercion.builder.schema_applications().len();
  for at in 0..count {
    if let Some(&application) = coercion.builder.schema_applications().get(at) {
      coercion.application(application);
    }
  }
  coercion.checking_instantiations = true;
  coercion.instantiations();
  coercion.derived();
  debug_assert_eq!(
    coercion.paid, coercion.copied,
    "the copies make exactly the rows they were counted to"
  );
  if let Some(bare) = coercion.bare_aliases.take() {
    coercion.types.bare_aliases = Some(bare);
  }
  DefaultsPass {
    raw: coercion.raw,
    builtins: coercion.builtins,
    keys: coercion.keys,
    members: coercion.members,
    one_of: coercion.one_of,
    both: coercion.both,
    set_fields: coercion.set_fields,
    objects: coercion.objects,
    values: coercion.values,
    expr_steps: coercion.expr_steps,
    rebuilds: coercion.rebuilds,
    nullables: coercion.nullables,
    written: coercion.written,
    levels: coercion.levels,
    defaults: coercion.defaults,
    raw_type_tys: coercion.raw_type_tys,
  }
}

/// Owned coercion caches retained so [`populate_has_default`] can run after `implement` (covering
/// every interned type) and before `tiers` (so any type rebuilt while computing `has_default`
/// receives its tier).
pub(crate) struct DefaultsPass<'a> {
  raw: RawValues<'a>,
  builtins: Builtins,
  keys: Keys,
  members: BTreeMap<(DefId, Sym), MemberId>,
  one_of: Vec<DefId>,
  both: Vec<DefId>,
  set_fields: Vec<SetField>,
  objects: BTreeMap<ObjectKey, Fields>,
  values: Counter,
  expr_steps: Counter,
  rebuilds: BTreeMap<RebuildKey, Result<Option<TyId>, Stop>>,
  nullables: BTreeMap<TyId, TyId>,
  written: BTreeSet<TyId>,
  levels: BTreeMap<TyId, ListLevels>,
  defaults: DefaultsState,
  raw_type_tys: BTreeMap<u32, Option<TyId>>,
}

/// Populates [`Ty::has_default`](crate::graphqlx::Ty::has_default) for every type interned in
/// `builder`, using the least fixed point of D6 to D8.
pub(crate) fn populate_has_default(
  pass: DefaultsPass<'_>,
  declarations: &Declarations<'_, '_>,
  scopes: &Scopes<'_>,
  sources: &SourceMap,
  types: &mut Types,
  builder: &mut ModelBuilder,
  reporter: &mut Reporter,
) {
  let meanings = Meanings::declared(declarations, builder);
  let mut coercion = Coercion {
    builder,
    reporter,
    types,
    scopes,
    sources,
    meanings,
    raw: pass.raw,
    primitives: &declarations.primitives,
    builtins: pass.builtins,
    keys: pass.keys,
    members: pass.members,
    one_of: pass.one_of,
    both: pass.both,
    as_written: Vec::new(),
    defaulted: Vec::new(),
    required: Vec::new(),
    inputs: Vec::new(),
    set_fields: pass.set_fields,
    objects: pass.objects,
    entries: Vec::new(),
    supplied: sources.package_sources(ROOT).start(),
    values: pass.values,
    expr_steps: pass.expr_steps,
    rebuilds: pass.rebuilds,
    nullables: pass.nullables,
    kept: Vec::new(),
    spellings: BTreeMap::new(),
    growths: Vec::new(),
    magnitudes: Vec::new(),
    limbs: Vec::new(),
    scratch: String::new(),
    octets: Vec::new(),
    byte_strings: BTreeMap::new(),
    judge_byte_strings: BTreeMap::new(),
    judge_expr_bytes: Vec::new(),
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
    written: pass.written,
    owned_counts: BTreeSet::new(),
    beneath: BTreeMap::new(),
    claimed: BTreeSet::new(),
    paid: 0,
    copied: 0,
    levels: pass.levels,
    chain: Vec::new(),
    enum_aliases: BTreeMap::new(),
    bare_aliases: None,
    constants: None,
    exprs: None,
    checking_instantiations: false,
    current_default: None,
    defaults: pass.defaults,
    unions: UnionState::default(),
    raw_type_tys: pass.raw_type_tys,
    bare_instantiations: Vec::new(),
    tree_saw_open_typed: false,
  };
  coercion.populate_has_default();
  if let Some(bare) = coercion.bare_aliases.take() {
    coercion.types.bare_aliases = Some(bare);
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
  /// An argument's or input field's default: GraphQL's code for an invalid default.
  Default,
  /// An output field's default: leans on types' defaults (D2, D6-D8), GraphQL's code for an
  /// invalid default.
  FieldDefault,
  /// A definition's own default (`enum`, `scalar`, `interface`, D3/D5): leans on types' defaults,
  /// GraphQL's code for an invalid default.
  TypeDefault,
  /// An application's argument: GraphQL's code for an invalid directive argument.
  Argument,
  /// A constant's value: `smear::graphqlx::invalid-constant-value`.
  Constant,
}

impl Site {
  /// The code of a value written here that does not fit, and its label.
  fn refusal(self) -> (Code, &'static str) {
    match self {
      Self::Default | Self::FieldDefault | Self::TypeDefault => {
        (schema::INVALID_DEFAULT_VALUE, "invalid default value")
      }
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

  /// Whether this position leans on types' defaults (§4.5): output field defaults and definition
  /// defaults.
  const fn leans(self) -> bool {
    matches!(self, Self::FieldDefault | Self::TypeDefault)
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

  /// Whether this coercion stands in a position that leans on types' defaults (§4.5).
  const fn leans(self) -> bool {
    matches!(self, Self::Written(site) if site.leans())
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

/// An application whose arguments are being merged: its id, its directive's path, whether the
/// built-in library wrote it, and its type with its directive, the instantiation its arguments are
/// read under, when it has its directive's.
#[derive(Clone, Copy)]
struct Applying {
  application: ApplicationId,
  at: Location,
  library: bool,
  env: Option<(TyId, DefId)>,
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
/// or a directive's applied: its definition, its type, which names the definition's type
/// parameters, and what the instantiation's type arguments are asked of it.
#[derive(Clone, Copy)]
struct Recorded {
  def: DefId,
  ty: TyId,
  owed: Owed,
}

/// What a recorded row asks of an instantiation's type arguments.
#[derive(Clone, Copy)]
enum Owed {
  /// That the value of the tree `tree`, written at `site`, which says the code it is refused
  /// with, fit the type they give it.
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
  /// The tree whose value is owed.
  tree: u32,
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
  /// The recorded row at `row`, the first in the walk's order, does not hold under `ty`: a value
  /// that does not fit `ty`, or an argument left out that the arguments make required.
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
  /// The row's type rebuilt under the instantiation's arguments.
  ty: TyId,
  /// The nullable instantiation environment used when counting the row (for open typed forms).
  env: Option<TyId>,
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
}

/// The first suffixed number mismatch a judged count met: kept beside [`Coercion::unfit`] so a
/// generic instantiation or omitted-default report can name both types in its help.
#[derive(Clone, Copy)]
struct SuffixedMismatch {
  /// The failing suffixed literal node.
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

/// Cached count entry tracking whether it was judged and whether its expressions/bytes are
/// cached for subsequent row copying.
#[derive(Clone, Copy)]
struct KeptCount {
  count: Count,
  judged: bool,
  copy_ready: bool,
}

impl KeptCount {
  const fn satisfies(self, need_judged: bool, need_copy: bool) -> bool {
    match self.count {
      Count::Rows(_) => (!need_judged || self.judged) && (!need_copy || self.copy_ready),
      Count::Poisoned => !need_judged || self.judged,
      Count::Counting | Count::Past | Count::PastExpr | Count::Unbuilt(_) => true,
    }
  }
}

/// One entry of a count's stack.
#[derive(Clone, Copy)]
enum Counted {
  /// A node of the tree being counted, against the type it is made against; in a judged count, an
  /// element or a key of a set or a map whose identity goes in the slot `slot` of the elements
  /// being searched. `paid` when its step was charged where it was scheduled, as a child of a
  /// list, a set, a map or an object literal is.
  Node(NodeCount),
  /// A read: the count of the default whose tree is `tree`, against `ty`, judged when `ty` is not
  /// the type the default is written against.
  Fill(FillCount),
  /// In a judged count, the set or the map literal `node`, as `held` says, whose elements or keys,
  /// read against `of`, counted since have their identities from the slot `start` on: searched for
  /// one held twice.
  Held(HeldCount),
}

/// A node to count: [`Counted::Node`]'s payload.
#[derive(Clone, Copy)]
struct NodeCount {
  /// The node.
  node: u32,
  /// The type it is made against.
  ty: Option<TyId>,
  /// The slot of the elements being searched that its identity goes in, in a judged count.
  slot: Option<u32>,
  /// Whether its step was charged where it was scheduled.
  paid: bool,
  /// Whether an enclosing non-null ascription or `@oneOf` field forbids `null` even if `ty` is
  /// nullable.
  forbid_null: bool,
}

/// A read of a default to count: [`Counted::Fill`]'s payload.
#[derive(Clone, Copy)]
struct FillCount {
  /// The default's tree.
  tree: u32,
  /// The type it is counted against.
  ty: Option<TyId>,
  /// The instantiation environment for open typed forms inside `tree`.
  env: Option<(TyId, DefId)>,
  /// Whether `ty` is not the type the default is written against.
  judged: bool,
  /// Whether the default's declaration refuses it, and so owns what its copy does not fit.
  owned: bool,
}

/// A set or a map literal whose elements or keys are searched: [`Counted::Held`]'s payload.
#[derive(Clone, Copy)]
struct HeldCount {
  /// The first slot the identities of the elements or keys counted since are held in.
  start: u32,
  /// Whether the literal is a set or a map.
  held: Held,
  /// The literal's node.
  node: u32,
  /// The type its elements or keys are read against.
  of: TyId,
  /// Nullable instantiation environment for open typed forms inside the literal.
  env: Option<TyId>,
}

/// A default being counted: its tree and the type it is counted against, where its own entries of
/// the count's stack start, and its rows so far; whether it is judged, its type not the one its
/// default is written against, and, judged, whether its copy fits so far; whether its copy would
/// hold a copy of itself, which no rows are added to; and whether its declaration refuses it, so
/// that what its copy does not fit is that declaration's, and makes no copy that holds it not fit.
#[derive(Clone, Copy)]
struct Frame {
  tree: u32,
  ty: Option<TyId>,
  env_key: Option<TyId>,
  env: Option<(TyId, DefId)>,
  base: usize,
  rows: u32,
  judged: bool,
  leans: bool,
  fits: bool,
  mismatch: Option<SuffixedMismatch>,
  missing_default: Option<MissingDefaultHit>,
  root_default: Option<DefaultNode>,
  poisoned: bool,
  owned: bool,
  has_uncached_expr: bool,
  prev_judged: bool,
  prev_copy_ready: bool,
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

/// Memoized first coercion verdict across an expanded type alias tree.
#[derive(Clone, Copy)]
enum AliasChecked {
  /// Every closed generic instantiation in the tree fits.
  Fits,
  /// The first failing closed generic instantiation in the tree.
  Unfit(DefId, UnfitRow),
  /// The first stopped closed generic instantiation in the tree.
  Stopped(DefId, CoerceStop),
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
  /// This input object (or output object in a default-leaning position).
  Object(DefId),
  /// An interface in a default-leaning position (`= Impl` or `Impl { … }`).
  Interface,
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

/// What a node is made against a type, told by the node's syntactic kind and the type, and by the
/// walk's definition for a type that names type parameters.
#[derive(Clone, Copy)]
enum Class {
  /// The type can take no value, or there is none: one `Literal` row.
  NoValue,
  /// `null` against a nullable type: one `Null` row.
  Null,
  /// `null` against a non-null type, or against a type that names type parameters where every
  /// instantiation makes it non-null: one unresolved row.
  NotNull,
  /// A list against a list of this element: a `List` row, then each element against it.
  List(TyId),
  /// Any other node against a list of this element: a `List` row, then the same node against it.
  Lone(TyId),
  /// An object literal against the input object `def`, its fields' rows of the trees starting at
  /// `first`: an `Object` row, then each field it sets against the field's type.
  Object(ObjectClass),
  /// A set literal against a set of this element: a `Set` row, then each element against it.
  Set(TyId),
  /// A map literal against a map from this key to this value: a `Map` row, then each key against
  /// the key and each value against the value.
  Map(MapTypes),
  /// Any other node against a named type: one row, its kind told by what the type takes.
  Leaf(Base),
  /// A value lowering did not read: one unresolved row, and nothing said.
  Refused,
}

/// An input object a literal is made against: [`Class::Object`]'s payload.
#[derive(Clone, Copy)]
struct ObjectClass {
  /// The input object.
  def: DefId,
  /// The first of the trees of its fields' rows.
  first: u32,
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
  /// Another literal where the collection `expected` is expected; or, with none expected, a
  /// collection literal where no collection of its shape is.
  Collection(Option<Collection>),
  /// A `const { … }` block or a non-constant literal inside one where a custom scalar is expected
  /// (S5, DC36).
  BlockForKept,
  /// A constant expression inside a `bytes` list failed; payload indexes [`ExprState::fails`].
  ExprFailed(u32),
  /// A typed wrapper `T(…)` inside a `bytes` list failed to resolve; reported via
  /// `report_raw_type_errors`.
  UnresolvedTyped(u32),
  /// A typed wrapper `T(…)` inside a `bytes` list resolved to an open type naming parameters.
  OpenTyped,
  /// Failure already reported elsewhere (e.g., ambiguous glob or cyclic constant inside a `bytes`
  /// list); leave the row unresolved without emitting a duplicate diagnostic.
  Silent,
  /// A type it takes under type arguments that cannot be built, as this says.
  Unbuilt(Stop),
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
  /// A byte string decoded into coercion's scratch pool (`self.magnitudes`) during generic
  /// instantiation judgment so `model.magnitudes` retains nothing for instantiation-only checks.
  ScratchBytes(ByteSpan),
  /// A byte string decoded into `self.judge_expr_bytes` for an expression-bearing `bytes` list
  /// during generic instantiation judgment; cleared when `held_once` finishes.
  TransientBytes(ByteSpan),
  /// An enum value.
  Member(MemberId),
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
  /// Borrowed bytes stored in `Coercion::judge_expr_bytes`.
  TransientBytes(ByteSpan),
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

/// Where [`Coercion::decode_bytes_into_scratch`] placed the decoded byte payload.
#[derive(Clone, Copy)]
enum DecodedBytes {
  Scratch,
  Octets,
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

/// Extra null-prohibition carried through typed wrappers and constant references onto a node
/// whose expected `Value::ty()` remains nullable.
#[derive(Clone, Copy)]
pub(super) enum NullForbid {
  /// Nullness is governed solely by `ty`.
  Allow,
  /// An enclosing non-null ascription (`Strict(…)`) forbids `null` (`Why::Null`).
  NonNull,
  /// The sole written field of a `@oneOf` input object forbids `null` (`Why::OneOfNull`).
  OneOf(DefId),
}

/// A node to make: the node, the type it is made against, the tree it is of, and how.
#[derive(Clone, Copy)]
struct Making {
  node: u32,
  ty: Option<TyId>,
  tree: RawTree,
  mode: Mode,
  /// Instantiation environment for open typed forms when making a copy under type arguments.
  env: Option<(TyId, DefId)>,
  /// Outer `TypeExprId` materialized by an enclosing `RawKind::Typed` ascription, attached onto
  /// the single `ValueRow` emitted for the inner value and cleared on children.
  typed: Option<TypeExprId>,
  /// Outer span of an enclosing `RawKind::Typed` ascription for the emitted `ValueRow`'s location.
  typed_span: Option<SimpleSpan>,
  /// Extra null-prohibition inherited from an enclosing non-null ascription or `@oneOf` field.
  null_forbid: NullForbid,
}

impl Making {
  /// `node` against `ty`, of the same tree and made the same way (clearing any outer ascription).
  fn child(self, node: u32, ty: Option<TyId>) -> Self {
    Self {
      node,
      ty,
      typed: None,
      typed_span: None,
      null_forbid: NullForbid::Allow,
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
  /// open values' rows: a map's in pairs, each key and then its value. A set or a map written in
  /// the source `check` is first searched for an element or a key held twice.
  Close(CloseTask),
  /// Give the input object `object` its entries: the open entries from `entries` on, each with
  /// its value, the rows made since `from` among the open values' rows, in the same order.
  CloseObject(CloseObjectTask),
  /// Give the interface `variant` its single inner row made at `from`.
  CloseVariant(CloseVariantTask),
}

/// A union or interface variant to give its inner value row: [`Task::CloseVariant`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct CloseVariantTask {
  pub(super) variant: ValueId,
  pub(super) member: TyId,
  pub(super) index: Option<u32>,
  pub(super) from: usize,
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
  /// The source a set or a map is written in, which is first searched for an element or a key held
  /// twice.
  check: Option<u32>,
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
  ident: Option<Ident>,
  /// The node.
  node: u32,
}

/// An element or a key of the set or the map being searched that has an identity.
#[derive(Clone, Copy)]
struct Keyed {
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

/// A default counted so far: its tree, the type it is counted against, and (when `has_typed_forms`
/// and `tree` belongs to a generic definition) the nullable instantiation environment.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct CountKey {
  /// The default's tree.
  tree: u32,
  /// The type it is counted against.
  ty: Option<TyId>,
  /// Nullable instantiation environment for open typed forms inside `tree`.
  env: Option<TyId>,
}

/// A set or a map literal a judged count searched: its node, the type its identities were read
/// against, and the nullable instantiation environment for any open typed forms inside it.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct SearchKey {
  /// The literal's node.
  node: u32,
  /// The type its identities were read against.
  ty: TyId,
  /// Nullable instantiation environment for open typed forms inside the literal.
  env: Option<TyId>,
}

/// How many levels of list a list type is, and the type under them.
#[derive(Clone, Copy)]
struct ListLevels {
  /// How many levels of list it is.
  depth: u32,
  /// The type under them, which is no list.
  element: TyId,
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
  /// Built-in keys used by `ModelBuilder::judge` (interface satisfaction checks).
  keys: Keys,
  /// Every enum's values and every input object's fields, by the definition and the name, the
  /// first of each name.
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
  /// Each node read as a `bytes` value, by its index and optional instantiation environment: its
  /// bytes in the model's byte pool, or why it is none.
  byte_strings: BTreeMap<(u32, Option<TyId>), Result<Bytes, Refused>>,
  /// Non-expression `bytes` nodes decoded once into `self.magnitudes` during generic instantiation
  /// judgment so `model.magnitudes` retains nothing for instantiation-only checks.
  judge_byte_strings: BTreeMap<(u32, Option<TyId>), Result<ByteSpan, Refused>>,
  /// Transient buffer for expression-bearing `bytes` list keys during generic instantiation
  /// judgment; cleared when `held_once` finishes.
  judge_expr_bytes: Vec<u8>,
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
  /// Each default counted so far, by its tree, expected type, and instantiation environment: its
  /// cached count along with whether it was judged and is ready for copying.
  counts: BTreeMap<CountKey, KeptCount>,
  /// The counts, by the same key, made under a type their default is not written against whose
  /// copy does not fit it.
  unfit: BTreeSet<CountKey>,
  /// For each judged count in `unfit` whose failure met a suffixed number mismatch, the earliest
  /// failing suffixed literal and its expected type, so generic reports carry the wrong-type help.
  mismatches: BTreeMap<CountKey, SuffixedMismatch>,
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
  held: Vec<Option<Ident>>,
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
  /// Lazily initialized bare-alias expander for generic aliases used as qualified enum prefixes.
  bare_aliases: Option<crate::graphqlx::instantiate::BareAliases>,
  /// The nullable form of each closed instantiation of a generic definition that a type occurrence
  /// a supplied package writes has, read before the walk: the types `instantiations` reads at type
  /// occurrences, checking the rows recorded under each one's definition, when it records any,
  /// where it is written. A written object literal of one of them leaves a copy that does not fit
  /// to that check; of any other type it reports the copy itself.
  written: BTreeSet<TyId>,
  /// Each count that does not fit that a report already owns (W:979): the copy a written object
  /// literal reports and each count beneath it that does not fit, as [`claim`](Self::claim) finds
  /// them, and each count beneath the default an application reports. The check of a derived
  /// instantiation passes over a row whose value, counted against the type it takes there, is one
  /// of them.
  owned_counts: BTreeSet<CountKey>,
  /// Each judged count that does not fit because a count it reads does not, with each such count:
  /// what a report that owns the first owns too.
  beneath: BTreeMap<CountKey, Vec<CountKey>>,
  /// Each count whose counts beneath it were claimed: an application's report of the same default
  /// claims them once, however many applications leave it out.
  claimed: BTreeSet<CountKey>,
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
  /// Evaluated constant expressions and caches (`None` when the program evaluates no expression).
  exprs: Option<Box<ExprState>>,
  /// True during the post-walk instantiation checks (`instantiations()` and `derived()`), when
  /// expression evaluation charges `max_expression_steps` and keeps nothing (§5.4).
  checking_instantiations: bool,
  /// The root `FieldDefault` currently being coerced during the main walk, used to format
  /// self-cycle chains in `missing-default` help messages.
  current_default: Option<DefaultNode>,
  /// D6-D8 least-fixed-point default caches and diagnostic metadata.
  defaults: DefaultsState,
  /// Cached un-substituted `TyId` per root index in `raw.raw_types`.
  raw_type_tys: BTreeMap<u32, Option<TyId>>,
  /// Closed generic instantiations created by bare `= Impl` interface defaults during the walk,
  /// checked by `instantiations()` and rooted in `derived()`.
  bare_instantiations: Vec<(Location, DefId, TyId)>,
  /// Cached flattened union views and operator-expression operand scans for U3.
  unions: UnionState,
  /// Set while coercing a written value tree if a materialized typed form produced an open type.
  tree_saw_open_typed: bool,
}

impl<'p> Coercion<'_, 'p, '_> {
  /// The values of `member`: its default, then each of its applications' arguments.
  fn member(&mut self, member: MemberId) {
    if let Some(&tree) = self.raw.defaults.get(&member) {
      let ty = self.member_type(member);
      let site = if self.builder.member_kind(member) == Some(MemberKind::Field) {
        Site::FieldDefault
      } else {
        Site::Default
      };
      let prev_default = self.current_default;
      if site.leans()
        && let Some(ty) = ty
        && self.builder.ty_closed(ty)
      {
        self.current_default = Some(DefaultNode::FieldDefault {
          field: member,
          tree,
          ty,
          env: None,
        });
      }
      // A default that is a whole `null` no instantiation takes is refused as it is made, once,
      // and recorded nowhere: this declaration owns every copy of it.
      let val = if !self.refusing
        && !self.refused_tree(tree)
        && let Some(open_ty) = ty
        && self.is_empties_alone(tree, open_ty)
      {
        self.make_empties_alone(tree, open_ty, Mode::Written(site))
      } else {
        self.value(tree, ty, Mode::Written(site), None)
      };
      if let Some(value) = val {
        self.builder.set_member_default(member, value);
      }
      self.current_default = prev_default;
      if let (Some(owner), Some(open_ty)) = (self.owner, ty) {
        self.check_generic_default(owner, tree, open_ty, site);
      }
      // A generic directive's argument's default is judged otherwise where an application leaves
      // the argument out, under that application's type arguments, and is recorded nowhere.
      let argument = self
        .owner
        .is_some_and(|owner: DefId| self.builder.def_kind(owner) == Some(DefKind::Directive));
      let blocked_scalar = self
        .raw
        .trees
        .get(tree as usize)
        .is_some_and(|raw_tree| self.raw.is_block(raw_tree.root))
        && self.is_kept_scalar_ty(ty);
      if !argument && !self.owned(member, tree) && !blocked_scalar {
        self.record(tree, ty, site);
      }
    }
    let count = self.builder.member_applications(member).len();
    for at in 0..count {
      if let Some(&application) = self.builder.member_applications(member).get(at) {
        self.application(application);
      }
    }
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
  /// member's own definition, whose arguments the member's type is read under, `library` when the
  /// built-in library writes what asks. A type written closed, or with no `env`, is the type as
  /// instantiation typed it, with the `!` it is written with; one that names `owner`'s parameters
  /// is rebuilt with `env`'s arguments in their place, a step of `Limits::max_value_steps` for its
  /// root and one for each argument or element of a node rebuilt, each new type completed as an
  /// occurrence's is, with its own `!`. A rebuild is remembered by the written type and `env`'s
  /// nullable form, whose arguments are its own, what stopped it included: a second costs nothing.
  fn under(
    &mut self,
    member: MemberId,
    env: Option<(TyId, DefId)>,
    library: bool,
  ) -> Result<Expected, Stop> {
    let unbuilt = self.written_expected(member);
    let (Some(written), Some((env, owner))) = (unbuilt.ty, env) else {
      return Ok(unbuilt);
    };
    if self.builder.ty_closed(written) {
      return Ok(unbuilt);
    }
    if !self.is_named(env, owner) {
      return Ok(unbuilt);
    }
    Ok(match self.rebuilt(written, env, owner, library)? {
      Some(ty) => Expected {
        ty: Some(ty),
        rebuilt: true,
        non_null: self.builder.ty_non_null(ty),
      },
      None => unbuilt,
    })
  }

  /// `written`, a type that names type parameters of `owner`, with the arguments of `env`, a named
  /// type of `owner`, in their place, `library` when the built-in library writes what asks: rebuilt
  /// the first time it is asked, a step of `Limits::max_value_steps` for the root and one for each
  /// argument or element of a node rebuilt, and remembered by `written` and `env`'s nullable form,
  /// what stopped it included. `None` when it names no parameter of `owner`. A rebuild remembered
  /// reads none of `env`'s arguments.
  fn rebuilt(
    &mut self,
    written: TyId,
    env: TyId,
    owner: DefId,
    library: bool,
  ) -> Result<Option<TyId>, Stop> {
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
      library,
      written,
      nullable,
      owner,
    );
    self.rebuilds.insert(key, made);
    made
  }

  /// The nullable form of `ty`, a named type of `def`: itself when it is nullable; otherwise
  /// found off its arguments the first time it is asked, once for each distinct non-null type,
  /// and remembered by its id when already interned.
  fn nullable(&mut self, ty: TyId, def: DefId) -> TyId {
    if !self.builder.ty_non_null(ty) {
      return ty;
    }
    if let Some(&found) = self.nullables.get(&ty) {
      return found;
    }
    let builder: &ModelBuilder = &*self.builder;
    if let Some(found) = builder.find_named(def, builder.ty_args(ty), false) {
      self.nullables.insert(ty, found);
      return found;
    }
    ty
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

  /// Records the value of the tree `tree`, of the type `ty`, written at `site` in the definition
  /// the walk is in, when that is a generic definition and `ty` names its type parameters: each
  /// closed instantiation of it checks the value, a type's written or a directive's applied. A
  /// whole `null` no instantiation takes is refused instead, and never recorded: its callers ask
  /// first, as [`never_null`](Self::never_null) says. Nor is anything a contribution the orphan
  /// rule refuses writes, nor an application it refuses, as `refusing` says; nor a value lowering
  /// refused, which fits every type and was reported where it is written: checking it could only
  /// spend steps.
  fn record(&mut self, tree: u32, ty: Option<TyId>, site: Site) {
    let (Some(def), Some(ty), false) = (self.owner, ty, self.refusing) else {
      return;
    };
    if (!self.builder.ty_closed(ty) || self.tree_saw_open_typed) && !self.refused_tree(tree) {
      self.recorded.push(Recorded {
        def,
        ty,
        owed: Owed::Value(OwedValue { tree, site }),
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
        ty,
        owed: Owed::Omitted(OmittedArgument {
          application,
          argument,
        }),
      });
    }
  }

  /// Lists [`Coercion::written`], before the walk: for each type occurrence in id order whose type
  /// is a closed named type of a generic definition, written by a supplied package, that type's
  /// nullable form. The same types `instantiations` reads at type occurrences, by the same test.
  /// One look at each occurrence, and one at the nullable form of each distinct non-null type, as
  /// `instantiation` makes: linear in the occurrences, and paid as the walk over them is, by the
  /// source that wrote them.
  fn list_written(&mut self) {
    let mut stack: Vec<TyId> = Vec::new();
    let mut alias_seen: BTreeSet<TyId> = BTreeSet::new();
    for index in 0..self.builder.type_expr_count() {
      let Some(occurrence) = self.builder.occurrence(TypeExprId::new(index)) else {
        continue;
      };
      let Some(ty) = occurrence.ty else {
        continue;
      };
      if occurrence.location.source() < self.supplied {
        continue;
      }
      match occurrence.written {
        Written::Named(def) => {
          if !self.builder.ty_closed(ty)
            || self.builder.type_param_count(def) == 0
            || !self.is_named(ty, def)
          {
            continue;
          }
          let nullable = self.nullable(ty, def);
          self.written.insert(nullable);
        }
        Written::Alias(_) => {
          if !alias_seen.insert(ty) {
            continue;
          }
          stack.clear();
          stack.push(ty);
          while let Some(current) = stack.pop() {
            match self.builder.ty_shape(current) {
              Some(Shape::Named(def)) => {
                if self.builder.type_param_count(def) > 0 {
                  if self.builder.ty_closed(current) {
                    let nullable = self.nullable(current, def);
                    self.written.insert(nullable);
                  }
                  for &arg in self.builder.ty_args(current) {
                    if alias_seen.insert(arg) {
                      stack.push(arg);
                    }
                  }
                }
              }
              Some(Shape::List(element)) => {
                if alias_seen.insert(element) {
                  stack.push(element);
                }
              }
              Some(Shape::Param(_) | Shape::Unresolved) | None => {}
            }
          }
        }
        Written::Param(_) | Written::List(_) | Written::Unresolved => {}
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
  /// whose verdict fails or that a limit stopped is reported once.
  fn instantiations(&mut self) {
    if self.recorded.is_empty() {
      return;
    }
    let mut alias_checked: BTreeMap<TyId, AliasChecked> = BTreeMap::new();
    let mut cursor_stack: Vec<crate::graphqlx::types::TyCursor> = Vec::new();
    for index in 0..self.builder.type_expr_count() {
      let Some(occurrence) = self.builder.occurrence(TypeExprId::new(index)) else {
        continue;
      };
      let Some(ty) = occurrence.ty else {
        continue;
      };
      let at = occurrence.location;
      match occurrence.written {
        Written::Named(def) => self.instantiation(at, def, ty),
        Written::Alias(_) => {
          if at.source() < self.supplied {
            continue;
          }
          match self.alias_instantiation_verdict(ty, &mut alias_checked, &mut cursor_stack) {
            AliasChecked::Fits => {}
            AliasChecked::Unfit(def, unfit) => self.report_unfit(at, def, unfit),
            AliasChecked::Stopped(def, stop) => self.report_unchecked(at, def, stop),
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
    for index in 0..self.bare_instantiations.len() {
      let (at, def, ty) = self.bare_instantiations[index];
      self.instantiation(at, def, ty);
    }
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

  /// Memoized iterative DAG walk finding the first failing or stopped closed generic instantiation
  /// under an expanded alias type `root`, descending open outer nodes too so closed nested
  /// instantiations are validated and repeated alias uses cost a single lookup.
  fn alias_instantiation_verdict(
    &mut self,
    root: TyId,
    cache: &mut BTreeMap<TyId, AliasChecked>,
    stack: &mut Vec<crate::graphqlx::types::TyCursor>,
  ) -> AliasChecked {
    if let Some(&cached) = cache.get(&root) {
      return cached;
    }
    let settle = |this: &mut Self, ty: TyId| -> Option<AliasChecked> {
      match this.builder.ty_shape(ty) {
        Some(Shape::Named(def)) => {
          if this.builder.type_param_count(def) > 0 && this.builder.ty_closed(ty) {
            match this.check_instantiation_verdict(def, ty) {
              Checked::Fits => {}
              Checked::Unfit(unfit) => return Some(AliasChecked::Unfit(def, unfit)),
              Checked::Stopped(stop) => return Some(AliasChecked::Stopped(def, stop)),
            }
          }
          if this.builder.ty_args(ty).is_empty() {
            Some(AliasChecked::Fits)
          } else {
            None
          }
        }
        Some(Shape::List(_)) => None,
        Some(Shape::Param(_) | Shape::Unresolved) | None => Some(AliasChecked::Fits),
      }
    };
    if let Some(answer) = settle(self, root) {
      cache.insert(root, answer);
      return answer;
    }
    stack.clear();
    stack.push(crate::graphqlx::types::TyCursor { ty: root, next: 0 });
    while let Some(&crate::graphqlx::types::TyCursor { ty, next }) = stack.last() {
      let child = match self.builder.ty_shape(ty) {
        Some(Shape::Named(_)) => self.builder.ty_args(ty).get(next as usize).copied(),
        Some(Shape::List(element)) => (next == 0).then_some(element),
        _ => None,
      };
      let Some(child) = child else {
        cache.insert(ty, AliasChecked::Fits);
        stack.pop();
        continue;
      };
      match cache.get(&child).copied() {
        Some(AliasChecked::Fits) => {
          if let Some(top) = stack.last_mut() {
            top.next = next.saturating_add(1);
          }
        }
        Some(hit) => {
          cache.insert(ty, hit);
          stack.pop();
        }
        None => match settle(self, child) {
          Some(answer) => {
            cache.insert(child, answer);
          }
          None => stack.push(crate::graphqlx::types::TyCursor { ty: child, next: 0 }),
        },
      }
    }
    cache.get(&root).copied().unwrap_or(AliasChecked::Fits)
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
  /// `ty`'s arguments, until one does not hold. A value's count is judged under that type, and an
  /// argument left out holds where that type is nullable. A count that meets itself is judged as
  /// an exact one is, by what it reached: the cycle is reported where the count meets itself, and
  /// no value that does not fit is passed for it. A step that cannot be paid, a count past the budget and a type
  /// that cannot be built stop the check.
  fn check(&mut self, def: DefId, ty: TyId, start: usize, end: usize) -> Checked {
    for row in start..end {
      let Some(recorded) = self.recorded.get(row).copied() else {
        break;
      };
      if !self.charge(1) {
        return Checked::Stopped(CoerceStop::ValueSteps);
      }
      let under = match self.rebuilt(recorded.ty, ty, def, false) {
        Ok(Some(under)) => under,
        Ok(None) if matches!(recorded.owed, Owed::Value(_)) => recorded.ty,
        Ok(None) => continue,
        Err(stop) => return Checked::Stopped(CoerceStop::from_stop(stop)),
      };
      let (tree, site) = match recorded.owed {
        Owed::Value(OwedValue { tree, site }) => (tree, site),
        // Required where the arguments make its type non-null.
        Owed::Omitted(_) => {
          if self.builder.ty_non_null(under) {
            return Checked::Unfit(UnfitRow {
              row: dense(row),
              ty: under,
              env: None,
            });
          }
          continue;
        }
      };
      let env = Some((ty, def));
      let env_key = self.count_env(tree, env);
      match self.count(tree, Some(under), env, true, true, site.leans()) {
        Count::Rows(_) | Count::Poisoned | Count::Counting => {
          if self.unfit.contains(&CountKey {
            tree,
            ty: Some(under),
            env: env_key,
          }) {
            return Checked::Unfit(UnfitRow {
              row: dense(row),
              ty: under,
              env: env_key,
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
      Owed::Value(OwedValue { tree, site }) => {
        self.report_value(at, &used, tree, unfit.ty, unfit.env, site)
      }
      Owed::Omitted(OmittedArgument {
        application,
        argument,
      }) => self.report_omitted(at, &used, application, argument),
    }
  }

  /// Reports, at `at`, a use `used` says begins the report with, that the value of the tree
  /// `tree`, written at `site`, does not fit `ty`, the type the use's type arguments give it: with
  /// the site's code, labelled at the value (or `missing-default` when applicable).
  fn report_value(
    &mut self,
    at: Location,
    used: &str,
    tree: u32,
    ty: TyId,
    env: Option<TyId>,
    site: Site,
  ) {
    let key = CountKey {
      tree,
      ty: Some(ty),
      env,
    };
    let Some(RawTree { root, source, .. }) = self.raw.trees.get(tree as usize).copied() else {
      return;
    };
    let Some(node) = self.raw.nodes.get(root as usize).copied() else {
      return;
    };
    if let Some(hit) = self.defaults.missing_defaults.get(&key).copied() {
      let kind = DiagnosticKind::MissingDefault;
      let message = match hit.field {
        Some(field) => {
          let field_name: &[u8] = match self.builder.member_name(field) {
            Some(sym) => self.builder.spelling(sym),
            None => b"",
          };
          format!(
            "{used} with type arguments under which `{}`, a value it holds, leaves out `{}` of `{}`, \
             which has no default",
            Excerpt(self.raw.text(source, node.span)),
            Excerpt(field_name),
            Excerpt(self.builder.def_name(hit.def))
          )
        }
        None => format!(
          "{used} with type arguments under which `{}`, a value it holds, needs the default of `{}`, \
           which has none",
          Excerpt(self.raw.text(source, node.span)),
          Excerpt(self.builder.def_name(hit.def))
        ),
      };
      let help = self.missing_default_help(hit.root_default, hit.field, hit.def, hit.missing_node);
      let mut report = Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .primary_label(kind.title())
        .label(Location::new(source, node.span), "this value");
      if let Some(field) = hit.field
        && let Some(declared) = self.builder.member_location(field)
        && !declared.is_entire()
      {
        report = report.label(declared, "this field has no default");
      }
      self.reporter.report(report.help(help).build());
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
    if let Some(help) = self.suffixed_mismatch_help(key) {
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
  /// out, each charged first, but on an application the built-in library writes. With no complete
  /// type arguments, the listed ones that may be required are passed over, each run of them at
  /// once. Once a charge fails the application is reported once, at its path, and its written run
  /// alone is read on. An application whose directive did not resolve has no argument.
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
    let library = at.source() < self.supplied;
    // Its directive's instantiation, when it has one: its arguments are read under it.
    let env = match (directive, self.builder.application_ty(application)) {
      (Some(def), Some(ty)) if self.is_named(ty, def) => Some((ty, def)),
      _ => None,
    };
    let applying = Applying {
      application,
      at,
      library,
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
  /// required, a report that it is left out; and one that may be required, a step, then that
  /// report when its type under the arguments is non-null, recorded for each instantiation to
  /// check when that type is a nullable type parameter of the generic definition the walk is in,
  /// and passed over with no step when the application has no complete type arguments. Where that
  /// parameter is a collection's key or element, which every instantiation makes non-null, the
  /// argument is required in each: it is reported at the application, once, and recorded for none.
  /// Each is charged first, but on an application the built-in library writes. A copy under the
  /// arguments that does not fit them is reported at the application, the first of its arguments'
  /// copies alone, as `reported` keeps, and so is a default left absent, its copy holding a copy of
  /// itself, whose count reached a node that does not fit them. Under open type arguments, a copy
  /// that is a whole `null` no instantiation takes does not fit them, and is recorded for none; any
  /// other is recorded for each instantiation to check once it is made, or left absent and judged
  /// all the same, and for none when a budget keeps it from being made, the argument then absent
  /// and the application reported. A copy of a default its declaration refuses, such a `null`, is
  /// judged and charged as any other, but that declaration owns its report, and it is recorded for
  /// none. A default lowering refused is read under no type arguments: its copy is one row of the
  /// type the argument is written with, which fits, and no type is rebuilt for it. Answers
  /// `false`, and reports the application once, when the budget, or `Limits::max_values` for a
  /// copy's values, cannot pay, or when a type the argument takes cannot be built under the
  /// arguments.
  fn left_out(&mut self, applying: Applying, left: Listed, reported: &mut bool) -> bool {
    let Applying {
      application,
      at,
      library,
      env,
    } = applying;
    let tree = match left.left {
      Left::Default(tree) => tree,
      Left::Required => {
        if !library && !self.charge(1) {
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
        if !library && !self.charge(1) {
          self.starved(at, Stop::Steps);
          return false;
        }
        return match self.under(left.argument, env, library) {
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
      match self.under(left.argument, env, library) {
        Ok(expected) => expected,
        Err(stop) => {
          self.starved(at, stop);
          return false;
        }
      }
    };
    let ty = expected.ty;
    // A default its declaration refuses, such a `null`, is that declaration's to report: its copy
    // is judged and charged as any other, and reports nothing.
    let owned = self.owned(left.argument, tree);
    let env_key = self.count_env(tree, env);
    let (rows, fits) = match self.ask(
      tree,
      ty,
      env,
      library,
      expected.rebuilt || env_key.is_some(),
    ) {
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
    // copy that is a whole `null` no instantiation takes is recorded for none either: it is the
    // application's to report, once, or its declaration's.
    if env.is_some() && !self.whole_null(tree, ty) {
      self.record(tree, ty, Site::Default);
    }
    if !fits && !*reported && !owned {
      *reported = true;
      self.unfit_default(at, left.argument, tree, ty, env_key);
      // The report owns each count beneath the default's that does not fit, whether or not a copy
      // is made (W:979); the default's own count is this application's omission alone.
      self.claim_beneath(CountKey {
        tree,
        ty,
        env: env_key,
      });
    }
    let Some(rows) = rows else {
      return true;
    };
    let before = self.builder.value_count();
    if let Some(value) = self.value(tree, ty, Mode::Copied, env) {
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

  /// What asking for the default whose tree is `tree`, of the type `ty`, where it is left out
  /// does, the asker the built-in library's when `library`: its count is asked for, and charged
  /// unless `library`. A count made already is read first, a step, as a count's own reads are,
  /// paid before the count is used and apart from the rows a copy then pays; one that cannot be
  /// paid starves the asker. Exact, its rows are charged, all or none, as steps and as values of
  /// `Limits::max_values` alike, the steps asked first, and a copy is made: steps that cannot be
  /// paid starve the asker, and values that cannot leave it full. Past the budget, the asker is
  /// starved; a default that needs itself costs one step and is absent, and makes no value.
  /// Steps its count's reads paid stay spent whatever the copy. `judged` when `ty` is not the type
  /// the default is written against: the count then judges whether the copy fits it, and whether
  /// what an absent one's count reached fits it. A default lowering refused is one row, which fits
  /// whatever the type: no count of it is read or made, and its copy's row is charged as every
  /// copy's rows are.
  /// Normalized nullable environment key for `tree` when `has_typed_forms` is true and `env`
  /// belongs to `tree.owner`; `None` otherwise so plain GraphQL and untyped schemas share keys.
  pub(super) fn count_env(&mut self, tree: u32, env: Option<(TyId, DefId)>) -> Option<TyId> {
    if !self.raw.has_typed_forms && !self.raw.has_field_defaults && self.raw.def_defaults.is_empty()
    {
      return None;
    }
    let owner = self.raw.trees.get(tree as usize).and_then(|t| t.owner)?;
    if self.builder.type_param_count(owner) == 0 {
      return None;
    }
    let (env_ty, env_def) = env?;
    if env_def != owner {
      return None;
    }
    Some(self.nullable(env_ty, env_def))
  }

  fn ask(
    &mut self,
    tree: u32,
    ty: Option<TyId>,
    env: Option<(TyId, DefId)>,
    library: bool,
    judged: bool,
  ) -> Asked {
    let env_key = self.count_env(tree, env);
    let key = CountKey {
      tree,
      ty,
      env: env_key,
    };
    let counted = if self.refused_tree(tree) {
      Count::Rows(1)
    } else {
      let need_copy = !self.checking_instantiations;
      if !library
        && self
          .counts
          .get(&key)
          .is_some_and(|kept: &KeptCount| kept.satisfies(judged, need_copy))
        && !self.charge(1)
      {
        return Asked::Starved;
      }
      self.count(tree, ty, env, !library, judged, false)
    };
    match counted {
      Count::Rows(rows) => {
        if !library && let Err(budget) = self.charge_rows(rows) {
          return match budget {
            Budget::Steps => Asked::Starved,
            Budget::Values => Asked::Full,
          };
        }
        self.paid = self.paid.saturating_add(u64::from(rows));
        Asked::Copy(CopiedRows {
          rows,
          fits: !self.unfit.contains(&key),
        })
      }
      Count::Past => Asked::Starved,
      Count::PastExpr => Asked::ExprStarved,
      Count::Unbuilt(limit) => Asked::Unbuilt(limit),
      // A count asked for is never one being made: a count makes no copy and asks for none.
      Count::Poisoned | Count::Counting => {
        if !library && !self.charge(1) {
          return Asked::Starved;
        }
        Asked::Absent(AbsentRows {
          fits: !self.unfit.contains(&key),
        })
      }
    }
  }

  /// The count of the default whose tree is `tree`, against `ty`: kept once made, by the two, and
  /// answered as kept when asked again, its asker having paid for that read ([`ask`](Self::ask));
  /// and made with two stacks of its own, a frame for each default being counted. A frame counts
  /// its tree's written nodes through [`classify`](Self::classify), as a copy makes them: one row
  /// each, a list's elements, a lone value's levels of list from its type and then the value
  /// against the type under them, and the fields an object literal sets; and for each default an
  /// object literal leaves out, a step charged when `charged` before anything is pushed for it,
  /// then a read of that default's count, or, for a default lowering refused, one row, which fits,
  /// with no read and no type rebuilt for it. A read of a kept count adds its rows; of one not
  /// counted yet, opens its frame.
  ///
  /// A frame with nothing left is exact, kept, and its rows added to the frame that read it. A
  /// verdict is every open frame's, each reading the one above it: a read of one past the budget,
  /// a read that cannot be paid for, and rows that pass `u32::MAX`, or `Limits::max_value_steps`
  /// when `charged`, are past it. So a count past the budget is never added up further, and an
  /// exact one is exact whatever the limit.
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
  fn count(
    &mut self,
    tree: u32,
    ty: Option<TyId>,
    env: Option<(TyId, DefId)>,
    charged: bool,
    judged: bool,
    leans: bool,
  ) -> Count {
    let env_key = self.count_env(tree, env);
    let root_key = CountKey {
      tree,
      ty,
      env: env_key,
    };
    let need_copy = !self.checking_instantiations;
    if let Some(&kept) = self.counts.get(&root_key)
      && kept.satisfies(judged, need_copy)
    {
      return kept.count;
    }
    self.counting.clear();
    self.frames.clear();
    self.held.clear();
    self.met = false;
    self.open(tree, ty, env, judged, leans, false);
    loop {
      let Some(frame) = self.frames.last().copied() else {
        return Count::Past;
      };
      if self.counting.len() <= frame.base {
        self.frames.pop();
        let done = if frame.poisoned {
          Count::Poisoned
        } else {
          Count::Rows(frame.rows)
        };
        let key = CountKey {
          tree: frame.tree,
          ty: frame.ty,
          env: frame.env_key,
        };
        let copy_ready = !frame.has_uncached_expr || frame.prev_copy_ready;
        let is_judged = frame.judged || frame.prev_judged;
        self.counts.insert(
          key,
          KeptCount {
            count: done,
            judged: is_judged,
            copy_ready,
          },
        );
        if !frame.fits {
          self.unfit.insert(key);
          if let Some(mismatch) = frame.mismatch {
            self.mismatches.insert(key, mismatch);
          }
          if let Some(hit) = frame.missing_default {
            self.defaults.missing_defaults.insert(key, hit);
          }
        }
        if self.frames.is_empty() {
          return done;
        }
        if !copy_ready && let Some(parent) = self.frames.last_mut() {
          parent.has_uncached_expr = true;
        }
        // A copy that holds one that does not fit does not fit, but for one whose declaration
        // refuses it, which owns that.
        if (!frame.fits || self.unfit.contains(&key)) && !frame.owned {
          self.misfit_by(key);
        }
        // One that holds a copy of itself is poisoned.
        if frame.poisoned {
          self.poison();
          continue;
        }
        if let Err(verdict) = self.add_rows(frame.rows, charged) {
          return self.verdict(verdict);
        }
        continue;
      }
      let Some(entry) = self.counting.pop() else {
        return self.verdict(Count::Past);
      };
      let counted = match entry {
        Counted::Node(nc) => self.count_node(nc, charged),
        // A poisoned frame makes no copy, and a default its type is written against holds nothing
        // it judges: the read is passed over.
        Counted::Fill(FillCount { judged: false, .. }) if self.poisoned() => Ok(()),
        Counted::Fill(FillCount {
          tree,
          ty,
          env,
          judged,
          owned,
        }) => {
          let fill_env_key = self.count_env(tree, env);
          let fill_key = CountKey {
            tree,
            ty,
            env: fill_env_key,
          };
          match self.counts.get(&fill_key).copied() {
            Some(kept) if kept.satisfies(judged, need_copy) => match kept.count {
              Count::Rows(rows) => {
                if !kept.copy_ready
                  && let Some(top) = self.frames.last_mut()
                {
                  top.has_uncached_expr = true;
                }
                if !owned && self.unfit.contains(&fill_key) {
                  self.misfit_by(fill_key);
                }
                self.add_rows(rows, charged)
              }
              // The read is cut: the copy would hold a copy of itself. The count's first meeting
              // reports the cycle.
              Count::Counting => {
                if !self.met {
                  self.met = true;
                  self.cycle(tree, ty, fill_env_key);
                }
                self.poison();
                Ok(())
              }
              Count::Poisoned => {
                if !owned && self.unfit.contains(&fill_key) {
                  self.misfit_by(fill_key);
                }
                self.poison();
                Ok(())
              }
              verdict @ (Count::Past | Count::PastExpr | Count::Unbuilt(_)) => Err(verdict),
            },
            _ => {
              self.open(tree, ty, env, judged, false, owned);
              Ok(())
            }
          }
        }
        Counted::Held(HeldCount {
          start,
          held,
          node,
          of,
          env,
        }) => match self.held_once(start, held, charged) {
          Ok(once) => {
            // What a search finds depends on its literal, the type its identities are read
            // against, and any open typed-form environment, and is kept by those three.
            self.searched.insert(SearchKey { node, ty: of, env }, once);
            if !once {
              self.misfit();
            }
            Ok(())
          }
          Err(verdict) => Err(verdict),
        },
      };
      if let Err(verdict) = counted {
        return self.verdict(verdict);
      }
    }
  }

  /// Opens a frame for the default whose tree is `tree`, against `ty`, judged when `judged`,
  /// default-leaning when `leans`, its declaration refusing it when `owned`: it is being counted
  /// from now on, and its tree's root is the next node counted.
  fn open(
    &mut self,
    tree: u32,
    ty: Option<TyId>,
    env: Option<(TyId, DefId)>,
    judged: bool,
    leans: bool,
    owned: bool,
  ) {
    let env_key = self.count_env(tree, env);
    let frame_env = env_key.and_then(|e| {
      let owner = self.raw.trees.get(tree as usize).and_then(|t| t.owner)?;
      Some((e, owner))
    });
    let key = CountKey {
      tree,
      ty,
      env: env_key,
    };
    let prev = self.counts.get(&key).copied();
    let prev_judged = prev.is_some_and(|kept: KeptCount| {
      matches!(kept.count, Count::Rows(_) | Count::Poisoned) && kept.judged
    });
    let prev_copy_ready =
      prev.is_some_and(|kept: KeptCount| matches!(kept.count, Count::Rows(_)) && kept.copy_ready);
    self.counts.insert(
      key,
      KeptCount {
        count: Count::Counting,
        judged,
        copy_ready: false,
      },
    );
    let base = self.counting.len();
    let root_default = if leans {
      if let Some(&field) = self.defaults.field_default_owners.get(&tree) {
        ty.map(|ty: TyId| DefaultNode::FieldDefault {
          field,
          tree,
          ty,
          env: env_key,
        })
      } else if let Some(&def) = self.defaults.def_default_owners.get(&tree) {
        ty.map(|ty: TyId| DefaultNode::TypeDefault { def, tree, ty })
      } else {
        None
      }
    } else {
      None
    };
    self.frames.push(Frame {
      tree,
      ty,
      env_key,
      env: frame_env,
      base,
      rows: 0,
      judged,
      leans,
      fits: true,
      mismatch: None,
      missing_default: None,
      root_default,
      poisoned: false,
      owned,
      has_uncached_expr: false,
      prev_judged,
      prev_copy_ready,
    });
    if let Some(root) = self
      .raw
      .trees
      .get(tree as usize)
      .map(|tree: &RawTree| tree.root)
    {
      self.counting.push(Counted::Node(NodeCount {
        node: root,
        ty,
        slot: None,
        paid: false,
        forbid_null: false,
      }));
    }
  }

  /// Keeps `verdict` as the count of every default being counted, and ends the count: its answer.
  fn verdict(&mut self, verdict: Count) -> Count {
    while let Some(frame) = self.frames.pop() {
      self.counts.insert(
        CountKey {
          tree: frame.tree,
          ty: frame.ty,
          env: frame.env_key,
        },
        KeptCount {
          count: verdict,
          judged: frame.judged || frame.prev_judged,
          copy_ready: false,
        },
      );
    }
    self.counting.clear();
    self.held.clear();
    verdict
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
  fn misfit_by(&mut self, child: CountKey) {
    let child_mismatch = self.mismatches.get(&child).copied();
    let Some(frame) = self.frames.last_mut() else {
      return;
    };
    if !frame.judged {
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
    let parent = CountKey {
      tree: frame.tree,
      ty: frame.ty,
      env: frame.env_key,
    };
    self.beneath.entry(parent).or_default().push(child);
  }

  /// Claims for an application's report of a default it leaves out each count beneath the
  /// default's own, `key`, that does not fit, as [`claim`](Self::claim) does, but not `key`: a row
  /// that holds that default under a definition is another application's omission, a mistake of its
  /// own, which this report does not own.
  fn claim_beneath(&mut self, key: CountKey) {
    // Claimed beneath already, by this report's default or by a claim of the default itself.
    if self.owned_counts.contains(&key) || !self.claimed.insert(key) {
      return;
    }
    let count = self.beneath.get(&key).map_or(0, Vec::len);
    for index in 0..count {
      let Some(&child) = self
        .beneath
        .get(&key)
        .and_then(|below: &Vec<CountKey>| below.get(index))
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
  fn claim(&mut self, key: CountKey) {
    let mut stack: Vec<CountKey> = vec![key];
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
  /// let go; one that is judged goes on judging what it reaches.
  fn poison(&mut self) {
    let Some(frame) = self.frames.last_mut() else {
      return;
    };
    frame.poisoned = true;
    if !frame.judged {
      let base = frame.base;
      self.counting.truncate(base);
    }
  }

  /// Reports the cycle of defaults a read of the default whose tree is `tree`, against `ty`,
  /// closes: that count is still being made, so its frame and each one above it are the cycle,
  /// each an input field's default an object literal of the one below leaves out. It is reported
  /// at the field of least id among them, once for each field, as needing a copy of itself under
  /// the type arguments a use gives it when one of those frames is judged. It reads the frames
  /// above the one met, each opened by a read the count paid for, and charges nothing.
  fn cycle(&mut self, tree: u32, ty: Option<TyId>, env_key: Option<TyId>) {
    let Some(start) = self
      .frames
      .iter()
      .rposition(|frame: &Frame| frame.tree == tree && frame.ty == ty && frame.env_key == env_key)
    else {
      return;
    };
    let mut least: Option<(MemberId, DefId)> = None;
    let mut judged = false;
    for frame in self.frames.get(start..).unwrap_or(&[]) {
      judged |= frame.judged;
      if let Some(&(field, def)) = self.cycled.get(&frame.tree)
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

  /// Adds `rows` to the default being counted on top: a sum past `u32::MAX`, or, when `charged`,
  /// past `Limits::max_value_steps`, is past the budget. A poisoned one adds nothing: it makes no
  /// copy.
  fn add_rows(&mut self, rows: u32, charged: bool) -> Result<(), Count> {
    let max = self.values.max();
    let Some(frame) = self.frames.last_mut() else {
      return Ok(());
    };
    if frame.poisoned {
      return Ok(());
    }
    match frame.rows.checked_add(rows) {
      Some(sum) if !charged || sum <= max => {
        frame.rows = sum;
        Ok(())
      }
      _ => Err(Count::Past),
    }
  }

  /// Counts `node` against `ty` into the default being counted on top, as [`count`](Self::count)
  /// says, or fails with the count's verdict; in a judged count, an element or a key of a set or a
  /// map being searched whose identity goes in `slot`. `paid` when its step was charged where it
  /// was scheduled.
  fn count_node(&mut self, nc: NodeCount, charged: bool) -> Result<(), Count> {
    let NodeCount {
      node,
      ty,
      slot,
      paid,
      forbid_null,
    } = nc;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return Ok(());
    };
    let (judged, leans, root_default) = self
      .frames
      .last()
      .map_or((false, false, None), |frame: &Frame| {
        (frame.judged, frame.leans, frame.root_default)
      });
    // Under a type its default is not written against, a node is a step, paid before it is
    // scheduled, and so before it is counted: its source paid for it under that type alone. A
    // frame's root, and a lone value counted again under its lists, are paid here, as they are
    // counted; a child where its parent schedules it, so that no work is queued that a verdict
    // could discard unpaid.
    let pay = judged && charged;
    if pay && !paid && !self.charge(1) {
      return Err(Count::Past);
    }
    if self.raw.is_block(node) && self.is_kept_scalar_ty(ty) {
      self.add_rows(1, charged)?;
      if judged {
        self.misfit();
      }
      return Ok(());
    }
    if let Some(union_ty) = ty
      && self.builder.ty_closed(union_ty)
      && let Some(Shape::Named(u_def)) = self.builder.ty_shape(union_ty)
      && self.builder.def_kind(u_def) == Some(DefKind::Union)
    {
      if self
        .union_takes_value(union_ty, leans, charged, !charged)
        .map_err(unbuilt_count)?
      {
        return self.count_union(
          node,
          union_ty,
          charged,
          judged,
          leans,
          forbid_null,
          root_default,
        );
      }
      self.add_rows(1, charged)?;
      return Ok(());
    }
    match raw.kind {
      RawKind::Typed(raw_type) => {
        return self.count_typed(nc, raw_type, charged, judged, leans);
      }
      RawKind::TypedObject(idx) => {
        return self.count_typed_object(node, idx, ty, charged, judged, leans, root_default);
      }
      _ => {}
    }
    if let RawKind::Path(row) = raw.kind
      && self.constants.is_some()
      && let Some(closed_ty) = ty
      && self
        .takes_value(Some(closed_ty), leans, charged, !charged)
        .map_err(unbuilt_count)?
      && let Some(tree) = self
        .frames
        .last()
        .and_then(|frame: &Frame| self.raw.trees.get(frame.tree as usize).copied())
    {
      match self.lookup_constant(row, tree) {
        ConstantLookup::Found(const_def) => {
          return self.count_constant_use(
            row,
            closed_ty,
            tree,
            const_def,
            slot,
            charged,
            judged,
            leans,
            forbid_null,
          );
        }
        ConstantLookup::Ambiguous(ambig) => {
          self.report_ambiguous_constant_once(row, ambig);
          self.add_rows(1, charged)?;
          return Ok(());
        }
        ConstantLookup::NotConstant => {}
      }
    }
    self.add_rows(1, charged)?;
    match self.classify(raw.kind, ty, leans) {
      // A value lowering refused is one row of its copy, and fits whatever the type.
      Class::NoValue | Class::Refused => {}
      Class::Null => {
        if forbid_null && judged {
          self.misfit();
        }
      }
      Class::NotNull => self.misfit(),
      Class::Leaf(Base::Interface) => {
        if judged {
          if let (RawKind::Path(row), Some(iface_ty)) = (raw.kind, ty)
            && let Some(tree) = self
              .frames
              .last()
              .and_then(|frame: &Frame| self.raw.trees.get(frame.tree as usize).copied())
          {
            self.count_interface_path(row, iface_ty, tree, charged, root_default)?;
          } else {
            self.misfit();
          }
        }
      }
      Class::Leaf(base) => {
        if matches!(raw.kind, RawKind::Unary(_) | RawKind::Binary(_)) {
          if matches!(base, Base::Kept) {
            if judged {
              self.misfit();
            }
          } else {
            self.count_expr(node, ty, base, slot, charged, judged)?;
          }
        } else if judged {
          self.judge_leaf(node, ty, base, slot)?;
        }
      }
      Class::List(element) => {
        let types = MapTypes {
          key: element,
          value: element,
        };
        self.count_items(node, raw, types, None, pay)?;
      }
      Class::Set(element) => {
        let searched = judged.then_some((Held::Set, element));
        let types = MapTypes {
          key: element,
          value: element,
        };
        self.count_items(node, raw, types, searched, pay)?;
      }
      Class::Map(types) => {
        // A last key with no value is dropped, as the copy drops it: looked at, it is paid for.
        let searched = judged.then_some((Held::Map, types.key));
        if self.count_items(node, raw, types, searched, pay)? % 2 == 1 {
          let _ = self.counting.pop();
        }
      }
      Class::Lone(element) => {
        let ListLevels {
          depth: levels,
          element: under,
        } = self.list_levels(element);
        self.add_rows(levels, charged)?;
        if self.is_list(under) {
          // A list type whose element was not interned before it, which interning never makes:
          // the value is one row more, and nothing is under it.
          self.add_rows(1, charged)?;
        } else {
          // Counted next, before anything else is scheduled: it pays its step as it is counted.
          self.counting.push(Counted::Node(NodeCount {
            node,
            ty: Some(under),
            slot: None,
            paid: false,
            forbid_null: false,
          }));
        }
      }
      Class::Object(ObjectClass { def, first }) => {
        self.count_object_body(
          node,
          def,
          first,
          ty,
          charged,
          judged,
          pay,
          leans,
          root_default,
        )?;
      }
    }
    Ok(())
  }

  /// Counts and judges the fields (written and omitted) of an object or typed-object literal
  /// `node` of `def` (`ty`) inside `count_node` / `count_typed_object`.
  #[allow(
    clippy::too_many_arguments,
    reason = "shared object counting helper mirrors count_node's state plus def, fields start, and root default"
  )]
  fn count_object_body(
    &mut self,
    node: u32,
    def: DefId,
    first: u32,
    ty: Option<TyId>,
    charged: bool,
    judged: bool,
    pay: bool,
    leans: bool,
    root_default: Option<DefaultNode>,
  ) -> Result<(), Count> {
    // Each field the literal writes is a step the first time it is read against `def`.
    let fields = self
      .fields_of(node, def, first, charged)
      .ok_or(Count::Past)?;
    // Each field the literal sets is a node this count schedules below: in a judged count its
    // step is paid here, all of them at once and before any is looked at, so that neither the
    // search for the required fields nor a field whose type cannot be built leaves work done
    // that no step paid for.
    if pay && !self.charge(fields.len) {
      return Err(Count::Past);
    }
    // Each field's type is read under the object's type arguments, as the copy reads it.
    let env = ty.map(|ty: TyId| (ty, def));
    let one_of = self.one_of.binary_search(&def).is_ok();
    let alone = one_of && fields.written == 1;
    if leans {
      if judged {
        if fields.written > fields.len {
          self.misfit();
        } else if one_of {
          let bad_one_of = fields.written != 1
            || match self.set_fields.get(fields.start as usize).copied() {
              Some(set) => match self.kind(set.node) {
                RawKind::Null => true,
                RawKind::Typed(_) => {
                  let frame_info = self.frames.last().and_then(|frame: &Frame| {
                    self
                      .raw
                      .trees
                      .get(frame.tree as usize)
                      .copied()
                      .map(|tree| (tree, frame.env))
                  });
                  if let Some((tree, tree_env)) = frame_info
                    && let Some(field_ty) = self
                      .under(set.field, env, !charged)
                      .map_err(unbuilt_count)?
                      .ty
                  {
                    self.node_evaluates_to_null(set.node, field_ty, tree, tree_env)
                  } else {
                    false
                  }
                }
                RawKind::Path(_) if self.constants.is_some() => {
                  let frame_info = self.frames.last().and_then(|frame: &Frame| {
                    self
                      .raw
                      .trees
                      .get(frame.tree as usize)
                      .copied()
                      .map(|tree| (tree, frame.env))
                  });
                  if let Some((tree, tree_env)) = frame_info
                    && let Some(field_ty) = self
                      .under(set.field, env, !charged)
                      .map_err(unbuilt_count)?
                      .ty
                  {
                    self.node_evaluates_to_null(set.node, field_ty, tree, tree_env)
                  } else {
                    false
                  }
                }
                _ => false,
              },
              None => false,
            };
          if bad_one_of {
            self.misfit();
          }
        } else if let Some(hit) =
          self.check_omitted_defaults_counted(def, ty, fields, charged, root_default)?
        {
          if let Some(frame) = self.frames.last_mut()
            && frame.missing_default.is_none()
          {
            frame.missing_default = Some(hit);
          }
          self.misfit();
        }
      }
      let set_end = fields.start.saturating_add(fields.len);
      for row in fields.start..set_end {
        let Some(set) = self.set_fields.get(row as usize).copied() else {
          break;
        };
        let expected = self
          .under(set.field, env, !charged)
          .map_err(unbuilt_count)?;
        self.counting.push(Counted::Node(NodeCount {
          node: set.node,
          ty: expected.ty,
          slot: None,
          paid: true,
          forbid_null: alone,
        }));
      }
    } else {
      if judged {
        let (tree, tree_env) = match self.frames.last() {
          Some(frame) => (self.raw.trees.get(frame.tree as usize).copied(), frame.env),
          None => (None, None),
        };
        if !self.object_fits(def, fields, charged, env, tree, tree_env)? {
          self.misfit();
        }
      }
      let mut merge = self.merge(def, fields);
      while let Some(next) = self.next(&mut merge) {
        match next {
          Next::Set(set) => {
            let expected = self
              .under(set.field, env, !charged)
              .map_err(unbuilt_count)?;
            self.counting.push(Counted::Node(NodeCount {
              node: set.node,
              ty: expected.ty,
              slot: None,
              paid: true,
              forbid_null: alone,
            }));
          }
          Next::Default(DefaultedField { field, tree }) => {
            // Each default left out is a step, paid before anything is pushed or added for it:
            // no charge covers work done before it, and a count's walk is bounded by its steps
            // however many defaults it passes.
            if charged && !self.charge(1) {
              return Err(Count::Past);
            }
            if self.refused_tree(tree) {
              // A default lowering refused is one row of the copy, which fits whatever the
              // type: counted here, with no read and no type rebuilt for it, as the copy makes
              // it under no type arguments.
              self.add_rows(1, charged)?;
            } else {
              let expected = self.under(field, env, !charged).map_err(unbuilt_count)?;
              let fill_env_key = self.count_env(tree, env);
              self.counting.push(Counted::Fill(FillCount {
                tree,
                ty: expected.ty,
                env,
                judged: expected.rebuilt || fill_env_key.is_some(),
                owned: self.owned(field, tree),
              }));
            }
          }
        }
      }
    }
    Ok(())
  }

  /// Judges `node`, a leaf of the default counted on top, against `base`, as the written mode reads
  /// it and writing no row: one it refuses does not fit, but for a node lowering reported, as
  /// [`reported_by_lowering`](Self::reported_by_lowering) says. A conversion the budget cannot pay
  /// for is past it. Its identity, an element's or a key's, goes in `slot`.
  fn judge_leaf(
    &mut self,
    node: u32,
    ty: Option<TyId>,
    base: Base,
    slot: Option<u32>,
  ) -> Result<(), Count> {
    let Some((tree, env)) = self.frames.last().and_then(|frame: &Frame| {
      self
        .raw
        .trees
        .get(frame.tree as usize)
        .copied()
        .map(|tree| (tree, frame.env))
    }) else {
      return Ok(());
    };
    if self.checking_instantiations
      && matches!(base, Base::Bytes)
      && self.bytes_list_has_expr(node)
      && let Some(top) = self.frames.last_mut()
    {
      top.has_uncached_expr = true;
    }
    match self.leaf(None, node, tree, base, env, slot.is_some()) {
      Ok(ident) => {
        if let Some(slot) = slot
          && let Some(held) = self.held.get_mut(slot as usize)
        {
          *held = ident;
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
        why: Why::OpenTyped | Why::Silent,
        ..
      }) => {}
      Err(Refused {
        why: Why::UnresolvedTyped(_),
        ..
      }) => {
        self.misfit();
      }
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
        if let Some(limit) = self.expr_unbuilt_limit(fail_idx) {
          return Err(Count::Unbuilt(limit));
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
  /// does not declare; for a OneOf input object, one field, not `null`; and every required field
  /// set, each passed left out a step, one that may be required read under `env`, the first that is
  /// missing ending the walk.
  fn object_fits(
    &mut self,
    def: DefId,
    fields: Fields,
    charged: bool,
    env: Option<(TyId, DefId)>,
    tree: Option<RawTree>,
    tree_env: Option<(TyId, DefId)>,
  ) -> Result<bool, Count> {
    if fields.written > fields.len {
      return Ok(false);
    }
    if self.one_of.binary_search(&def).is_ok() {
      if fields.written != 1 {
        return Ok(false);
      }
      if let Some(set) = self.set_fields.get(fields.start as usize).copied() {
        let is_null = match self.kind(set.node) {
          RawKind::Null => true,
          RawKind::Typed(_) => {
            if let Some(tree) = tree
              && let Some(field_ty) = self
                .under(set.field, env, !charged)
                .map_err(unbuilt_count)?
                .ty
            {
              self.node_evaluates_to_null(set.node, field_ty, tree, tree_env)
            } else {
              false
            }
          }
          RawKind::Path(_) if self.constants.is_some() => {
            if let Some(tree) = tree {
              let expected = self
                .under(set.field, env, !charged)
                .map_err(unbuilt_count)?;
              self.is_null_value(set.node, expected.ty, tree)
                || expected.ty.is_some_and(|field_ty| {
                  self.node_evaluates_to_null(set.node, field_ty, tree, tree_env)
                })
            } else {
              false
            }
          }
          _ => false,
        };
        if is_null {
          return Ok(false);
        }
      }
    }
    let Some(input) = self.input(def) else {
      return Ok(true);
    };
    let PoolRange { start, end } = input.required;
    let set_end = fields.start.saturating_add(fields.len);
    let mut set = fields.start;
    for row in start..end {
      let Some(&RequiredFlag {
        field,
        may_be_required: maybe,
      }) = self.required.get(row as usize)
      else {
        break;
      };
      while set < set_end
        && self
          .set_field_at(set)
          .is_some_and(|kept: MemberId| kept < field)
      {
        set = set.saturating_add(1);
      }
      if set < set_end && self.set_field_at(set) == Some(field) {
        continue;
      }
      if charged && !self.charge(1) {
        return Err(Count::Past);
      }
      if maybe
        && !self
          .under(field, env, !charged)
          .map_err(unbuilt_count)?
          .non_null
      {
        continue;
      }
      return Ok(false);
    }
    Ok(true)
  }

  /// Whether the elements of a set, or the keys of a map, as `held` says, whose identities are the
  /// slots from `start` on, hold none twice: each identity rendered once, the shared kernel finding
  /// the first of each. When `charged`, each rendering pays a step of `Limits::max_value_steps` for
  /// each `RENDERED` bytes it renders, or part of them, before it is made, and one the budget cannot
  /// pay for ends the search past it. The slots are let go.
  ///
  /// The comparisons are paid for by the renderings. Two identities compared read no more than the
  /// shorter of the two, and an identity is compared with at most the sixty-four before it while
  /// the kernel scans, and in a number of comparisons logarithmic in the list's length once it
  /// sorts: a bounded multiple of the bytes rendered. A literal is searched once against each type
  /// its identities are read against, its verdict kept by the two, so no comparison is made again
  /// without its renderings.
  fn held_once(&mut self, start: u32, held: Held, charged: bool) -> Result<bool, Count> {
    let step = match held {
      Held::Map => 2,
      Held::List | Held::Set => 1,
    };
    let mut idents: Vec<Ident> = Vec::new();
    let mut at = start as usize;
    while let Some(&ident) = self.held.get(at) {
      at = at.saturating_add(step);
      let Some(ident) = ident else {
        continue;
      };
      if charged && !self.charge(dense(self.rendered_len(ident).div_ceil(RENDERED))) {
        self.held.truncate(start as usize);
        if start == 0 {
          self.judge_expr_bytes.clear();
        }
        return Err(Count::Past);
      }
      idents.push(ident);
    }
    let result = self.idents_have_duplicate_inner(&mut idents, false);
    self.held.truncate(start as usize);
    if start == 0 {
      self.judge_expr_bytes.clear();
    }
    match result {
      Ok(twice) => Ok(!twice),
      Err(Stop::Steps) => Err(Count::Past),
      Err(Stop::Built(limit)) => Err(Count::Unbuilt(limit)),
    }
  }

  /// Checks whether `idents` (sampled every `step` entries) contains a duplicate identity without
  /// copying large `Text`/`Bytes`/`Int` payloads into `key_bytes`, charging step budgets when
  /// `charged` is true.
  pub(super) fn check_idents_duplicate(
    &mut self,
    idents: &[Option<Ident>],
    step: usize,
    charged: bool,
  ) -> Result<bool, Stop> {
    let mut present: Vec<Ident> = Vec::new();
    let mut at = 0usize;
    while let Some(&ident) = idents.get(at) {
      at = at.saturating_add(step);
      if let Some(ident) = ident {
        present.push(ident);
      }
    }
    self.idents_have_duplicate_inner(&mut present, charged)
  }

  /// Core duplicate-existence check over a list of `Ident`s: first deduplicates identical `Ident`
  /// handles in `O(n log n)` integer operations (zero byte copies), then compares distinct payloads
  /// via zero-copy [`KeySlice`]s while charging rendered byte lengths when `charged`.
  fn idents_have_duplicate_inner(
    &mut self,
    idents: &mut [Ident],
    charged: bool,
  ) -> Result<bool, Stop> {
    if idents.len() < 2 {
      return Ok(false);
    }
    idents.sort_unstable();
    if idents.windows(2).any(|w| w[0] == w[1]) {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      return Ok(true);
    }
    self.key_bytes.clear();
    self.keyed.clear();
    for &ident in idents.iter() {
      if charged {
        let steps = dense(self.rendered_len(ident).div_ceil(RENDERED)).max(1);
        if !self.charge(steps) {
          return Err(Stop::Steps);
        }
      }
      let key = self.render_key_ref(ident);
      self.keyed.push(Keyed { key });
    }
    let key_bytes: &[u8] = &self.key_bytes;
    let keyed: &[Keyed] = &self.keyed;
    let builder: &ModelBuilder = &*self.builder;
    let magnitudes: &[u8] = &self.magnitudes;
    let transient: &[u8] = &self.judge_expr_bytes;
    let mut duplicates: Duplicates<KeySlice<'_>> =
      Duplicates::over(keyed.len(), |position: usize| {
        key_slice_at(key_bytes, keyed, builder, magnitudes, transient, position)
      });
    let twice = (0..keyed.len()).any(|position: usize| {
      duplicates
        .first(
          position,
          key_slice_at(key_bytes, keyed, builder, magnitudes, transient, position),
        )
        .is_some()
    });
    Ok(twice)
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
      Ident::ScratchBytes(ByteSpan { len, .. }) | Ident::TransientBytes(ByteSpan { len, .. }) => {
        len as usize
      }
      Ident::Member(_) => 4,
    }
  }

  /// Whether lowering reported `node`, so that no refusal at it says anything more: a path whose
  /// root lowering does not know, or a value lowering refused whole. [`classify`](Self::classify)
  /// answers the second before any reading, but a reader that reads a child directly meets it
  /// unasked: a `bytes` list reads each of its elements as an integer, and lowering refuses a
  /// suffixed integer of an unavailable width or an interim form inside one.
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

  /// Pushes each child of `node`, whose node is `raw`, to be counted: those at even places against
  /// `types.key`, and those at odd places against `types.value`; for a list or a set, both are the
  /// element's. When `searched` says the node is a set
  /// or a map a judged count searches, and the type its identities are read against, each child
  /// has a slot for its identity, under the entry that searches them; unless a search of the node
  /// against that type was made already, whose verdict is read instead. When `pay`, each child is
  /// a step, charged before it is looked at, and pushed paid: a budget that cannot pay is past it,
  /// and nothing more is pushed. Answers how many it pushed.
  fn count_items(
    &mut self,
    node: u32,
    raw: RawNode,
    types: MapTypes,
    searched: Option<(Held, TyId)>,
    pay: bool,
  ) -> Result<u32, Count> {
    let mut slots = false;
    let env = self.frames.last().and_then(|frame: &Frame| frame.env_key);
    if let Some((held, of)) = searched {
      match self.searched.get(&SearchKey { node, ty: of, env }).copied() {
        Some(true) => {}
        Some(false) => self.misfit(),
        None => {
          let start = dense(self.held.len());
          self.counting.push(Counted::Held(HeldCount {
            start,
            held,
            node,
            of,
            env,
          }));
          slots = true;
        }
      }
    }
    let mut pushed: u32 = 0;
    let mut child = node.saturating_add(1);
    while child < raw.after {
      if pay && !self.charge(1) {
        return Err(Count::Past);
      }
      let ty = if pushed % 2 == 1 {
        types.value
      } else {
        types.key
      };
      let slot = slots.then(|| {
        let slot = dense(self.held.len());
        self.held.push(None);
        slot
      });
      self.counting.push(Counted::Node(NodeCount {
        node: child,
        ty: Some(ty),
        slot,
        paid: true,
        forbid_null: false,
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
    Ok(pushed)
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

  /// Whether the tree `tree`, of the type `ty`, is a whole `null` no instantiation takes.
  fn whole_null(&self, tree: u32, ty: Option<TyId>) -> bool {
    ty.is_some_and(|ty: TyId| self.never_null(ty))
      && self
        .raw
        .trees
        .get(tree as usize)
        .and_then(|tree: &RawTree| self.raw.nodes.get(tree.root as usize))
        .is_some_and(|node: &RawNode| matches!(node.kind, RawKind::Null))
  }

  /// Whether the default whose tree is `tree`, `member`'s, is a whole `null` no instantiation
  /// takes, against the type `member` is written with: refused at its declaration, which owns every
  /// copy of it. A copy is judged and charged as any other, but reports nothing again, makes no
  /// copy that holds it not fit, and is recorded for no instantiation.
  fn owned(&self, member: MemberId, tree: u32) -> bool {
    self.whole_null(tree, self.member_type(member))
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
  /// arguments made, that the copy of its default, whose tree is `tree`, does not fit the type
  /// those arguments give it, labelled at the default: the one diagnostic of that copy.
  fn unfit_field(
    &mut self,
    at: Location,
    field: MemberId,
    tree: u32,
    ty: Option<TyId>,
    env: Option<TyId>,
  ) {
    let Some(RawTree { root, source, .. }) = self.raw.trees.get(tree as usize).copied() else {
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
    if let Some(help) = self.suffixed_mismatch_help(CountKey { tree, ty, env }) {
      report = report.help(help);
    }
    self.reporter.report(report.build());
  }

  /// Reports, at the path `at` of an application that leaves `argument` out, that the copy of its
  /// default, whose tree is `tree`, does not fit `ty`, the type the application's type arguments
  /// give it, labelled at the default: the one diagnostic of that copy.
  fn unfit_default(
    &mut self,
    at: Location,
    argument: MemberId,
    tree: u32,
    ty: Option<TyId>,
    env: Option<TyId>,
  ) {
    let Some(RawTree { root, source, .. }) = self.raw.trees.get(tree as usize).copied() else {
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
    if let Some(help) = self.suffixed_mismatch_help(CountKey { tree, ty, env }) {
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
  fn written_argument(&mut self, applying: Applying, argument: RawArgument) {
    let application = applying.application;
    if self.refused_tree(argument.tree) {
      let written = self.member_type(argument.argument);
      if let Some(value) = self.value(argument.tree, written, Mode::Written(Site::Argument), None) {
        self.builder.push_application_argument(
          application,
          argument.argument,
          Some(argument.name),
          value,
        );
      }
      return;
    }
    let expected = match self.under(argument.argument, applying.env, applying.library) {
      Ok(expected) => expected,
      Err(stop) => {
        let written = self.member_type(argument.argument);
        if let Some(value) = self.unbuilt_value(argument.tree, written, stop) {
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
    let required = (non_null || self.forced(ty).is_some())
      && !self.raw.defaults.contains_key(&argument.argument);
    let arg_tree = self.raw.trees.get(argument.tree as usize).copied();
    let null = match arg_tree {
      Some(tree) => {
        matches!(self.kind(tree.root), RawKind::Null)
          || (self.constants.is_some()
            && ty.is_none_or(|ty: TyId| self.builder.ty_closed(ty))
            && self.is_null_value(tree.root, ty, tree))
      }
      None => false,
    };
    let value = if required && null {
      // Required under the application's own arguments, open or not, is required under every
      // instantiation of them, and so is a collection's key or element, which every
      // instantiation makes non-null: refused here once, and recorded nowhere, so that no
      // instantiation reports it again.
      self.null_for_required(application, argument, ty)
    } else {
      // Any other whole `null` no instantiation takes is refused as it is made, as `null` for a
      // non-null type is, once, and recorded nowhere: a default stands in for the argument only
      // where it is left out.
      let val = self.value(argument.tree, ty, Mode::Written(Site::Argument), None);
      if applying.env.is_some() && !self.whole_null(argument.tree, ty) {
        self.record(argument.tree, ty, Site::Argument);
      }
      val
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
  /// constant), of type `ty`: one unresolved row, and one diagnostic (at the argument's name for
  /// literal `null`, or at the constant use labelled at the constant definition).
  fn null_for_required(
    &mut self,
    application: ApplicationId,
    argument: RawArgument,
    ty: Option<TyId>,
  ) -> Option<ValueId> {
    let tree = self.raw.trees.get(argument.tree as usize).copied()?;
    let RawTree { root, source, .. } = tree;
    let node = self.raw.nodes.get(root as usize).copied()?;
    let use_at = Location::new(source, node.span);
    let id = self.builder.push_value(use_at, true);
    if let Some(ty) = ty {
      self.builder.set_value_ty(id, ty);
    }
    self.path(id, node.kind);
    let const_def = if self.constants.is_some()
      && let RawKind::Path(row) = node.kind
      && let ConstantLookup::Found(def) = self.lookup_constant(row, tree)
    {
      Some(def)
    } else {
      None
    };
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

  /// Makes the rows of the tree `tree` against `ty`, as `mode` says: the value, then what it holds,
  /// in pre-order. Answers the value's id, `None` for a tree lowering did not make.
  fn value(
    &mut self,
    tree: u32,
    ty: Option<TyId>,
    mode: Mode,
    env: Option<(TyId, DefId)>,
  ) -> Option<ValueId> {
    if mode.written() {
      self.tree_saw_open_typed = false;
    }
    let tree = self.raw.trees.get(tree as usize).copied()?;
    let base = self.items.len();
    self.stack.push(Task::Make(Making {
      node: tree.root,
      ty,
      tree,
      mode,
      env,
      typed: None,
      typed_span: None,
      null_forbid: NullForbid::Allow,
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
        }) => self.close_object(object, from, entries),
        Task::CloseVariant(CloseVariantTask {
          variant,
          member,
          index,
          from,
        }) => self.close_variant(variant, member, index, from),
      }
    }
    let value = self.items.get(base).copied();
    self.items.truncate(base);
    self.idents.truncate(base);
    value
  }

  /// Makes the row of `making`'s node, as it says, and pushes what it holds: the row's id goes to
  /// the open values' rows.
  fn make(&mut self, making: Making) {
    let Making {
      node,
      ty,
      tree,
      mode,
      typed,
      typed_span,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    if let Some(union_ty) = ty
      && self.builder.ty_closed(union_ty)
      && let Some(Shape::Named(u_def)) = self.builder.ty_shape(union_ty)
      && self.builder.def_kind(u_def) == Some(DefKind::Union)
    {
      let library = tree.source < self.supplied;
      match self.union_takes_value(union_ty, mode.leans(), mode.written() && !library, library) {
        Ok(true) => {
          self.make_union(making, union_ty);
          return;
        }
        Ok(false) => {
          let at = Location::new(tree.source, typed_span.unwrap_or(raw.span));
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = typed {
            self.builder.set_value_typed(id, te);
          }
          if !matches!(raw.kind, RawKind::Refused) {
            self.literal(id, node, tree);
            self.path(id, raw.kind);
          }
          return;
        }
        Err(stop) => {
          let at = Location::new(tree.source, typed_span.unwrap_or(raw.span));
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = typed {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "checking this union value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      }
    }
    match raw.kind {
      RawKind::Typed(raw_type) => {
        self.make_typed(making, raw_type);
        return;
      }
      RawKind::TypedObject(idx) => {
        self.make_typed_object(making, idx);
        return;
      }
      _ => {}
    }
    if self.raw.is_block(node) && self.is_kept_scalar_ty(ty) {
      let at = Location::new(tree.source, typed_span.unwrap_or(raw.span));
      let id = self.push(at, mode, node);
      if let Some(ty) = ty {
        self.builder.set_value_ty(id, ty);
      }
      if let Some(te) = typed {
        self.builder.set_value_typed(id, te);
      }
      self.path(id, raw.kind);
      self.refuse(
        Refused {
          node,
          why: Why::BlockForKept,
        },
        tree,
        ty,
        mode,
      );
      return;
    }
    if let RawKind::Path(row) = raw.kind
      && self.constants.is_some()
    {
      let library = tree.source < self.supplied;
      match self.takes_value(ty, mode.leans(), mode.written() && !library, library) {
        Ok(true) => match self.lookup_constant(row, tree) {
          ConstantLookup::Found(const_def) => {
            self.make_constant_use(making, row, const_def);
            return;
          }
          ConstantLookup::Ambiguous(ambig) => {
            let at = Location::new(tree.source, typed_span.unwrap_or(raw.span));
            let id = self.push(at, mode, node);
            if let Some(ty) = ty {
              self.builder.set_value_ty(id, ty);
            }
            if let Some(te) = typed {
              self.builder.set_value_typed(id, te);
            }
            self.path(id, raw.kind);
            self.report_ambiguous_constant_once(row, ambig);
            return;
          }
          ConstantLookup::NotConstant => {}
        },
        Ok(false) => {}
        Err(stop) => {
          let at = Location::new(tree.source, typed_span.unwrap_or(raw.span));
          let id = self.push(at, mode, node);
          if let Some(ty) = ty {
            self.builder.set_value_ty(id, ty);
          }
          if let Some(te) = typed {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "checking this union value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      }
    }
    let source = tree.source;
    let at = Location::new(source, typed_span.unwrap_or(raw.span));
    let id = self.push(at, mode, node);
    if let Some(ty) = ty {
      self.builder.set_value_ty(id, ty);
    }
    if let Some(te) = typed {
      self.builder.set_value_typed(id, te);
    }
    match self.classify(raw.kind, ty, mode.leans()) {
      Class::NoValue => {
        self.literal(id, node, tree);
        self.path(id, raw.kind);
      }
      Class::Null => match making.null_forbid {
        NullForbid::Allow => self.builder.set_null(id),
        NullForbid::NonNull => self.refuse(
          Refused {
            node,
            why: Why::Null,
          },
          tree,
          ty,
          mode,
        ),
        NullForbid::OneOf(def) => self.refuse(
          Refused {
            node,
            why: Why::OneOfNull(def),
          },
          tree,
          ty,
          mode,
        ),
      },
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
        // A level is a step and a value, where a supplied package writes it; a copy's levels are
        // among the rows its count charged.
        let paid = if mode.written() && source >= self.supplied {
          self.charge_rows(1)
        } else {
          Ok(())
        };
        if let Err(budget) = paid {
          self.path(id, raw.kind);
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
      Class::Leaf(Base::Interface) => {
        if let (RawKind::Path(row), Some(iface_ty)) = (raw.kind, ty) {
          self.make_interface_path(id, making, iface_ty, row);
        } else {
          self.path(id, raw.kind);
          self.refuse(
            Refused {
              node,
              why: Why::Kind,
            },
            tree,
            ty,
            mode,
          );
        }
      }
      Class::Leaf(base) => {
        if matches!(raw.kind, RawKind::Unary(_) | RawKind::Binary(_)) {
          if matches!(base, Base::Kept) {
            self.refuse(
              Refused {
                node,
                why: Why::BlockForKept,
              },
              tree,
              ty,
              mode,
            );
          } else {
            self.make_expr(id, making, base);
          }
        } else {
          self.path(id, raw.kind);
          match self.leaf(Some(id), node, tree, base, making.env, false) {
            Ok(ident) => {
              if let Some(last) = self.idents.last_mut() {
                last.ident = ident;
              }
              if mode.written()
                && matches!(base, Base::Bytes)
                && matches!(raw.kind, RawKind::List)
                && self.raw.has_typed_forms
              {
                for sub in node.saturating_add(1)..raw.after {
                  if let RawKind::Typed(rt) = self.kind(sub) {
                    let _ = self.judge_raw_type_unretained(rt, tree, None);
                  }
                }
              }
            }
            Err(Refused {
              why: Why::OpenTyped,
              ..
            }) => {
              self.tree_saw_open_typed = true;
              self.literal(id, node, tree);
            }
            Err(refused) => {
              if mode.written()
                && matches!(base, Base::Bytes)
                && matches!(raw.kind, RawKind::List)
                && self.raw.has_typed_forms
              {
                let already_reported_rt = match refused.why {
                  Why::UnresolvedTyped(rt) => Some(rt),
                  Why::ExprFailed(fail_idx) => self.expr_unresolved_typed(fail_idx),
                  _ => None,
                };
                for sub in node.saturating_add(1)..raw.after {
                  if let RawKind::Typed(rt) = self.kind(sub)
                    && Some(rt) != already_reported_rt
                    && self.raw_type_tys.get(&rt).copied().flatten().is_some()
                  {
                    let _ = self.judge_raw_type_unretained(rt, tree, None);
                  }
                }
              }
              self.refuse(refused, tree, ty, mode);
            }
          }
        }
      }
      // Lowering refused it, and said why: the row stays unresolved, and holds nothing.
      Class::Refused => {}
    }
  }

  /// Pushes the task that closes `id`, the row of `making`'s node, a list, a set or a map as `held`
  /// says, then a task for each of the node's children over it, so that the first is made first:
  /// each against `types.key`; in a map, each key against `types.key` and each value against
  /// `types.value`, a last key with no value dropped. For a list or a set, both are the element's.
  fn open_items(&mut self, id: ValueId, making: Making, held: Held, types: MapTypes) {
    let Some(raw) = self.raw.nodes.get(making.node as usize).copied() else {
      return;
    };
    let from = self.items.len();
    let check = match held {
      Held::Set | Held::Map if making.mode.written() => Some(making.tree.source),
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
  /// open values' rows: a map's in pairs, each key and then its value. A set or a map written in
  /// the source `check` is first searched for an element, or a key, held twice.
  fn close(&mut self, value: ValueId, from: usize, held: Held, check: Option<u32>) {
    if let Some(source) = check {
      self.held_twice(from, held, source);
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
  /// made since `from` among the open values' rows, written in the source `source`, that an
  /// earlier one holds already: at the later, with a label at the first. Each identity is rendered
  /// once into one buffer, and the shared kernel finds the first of each key, by a scan up to its
  /// narrow width and by one sort above it. An element or a key with no identity is compared with
  /// nothing.
  fn held_twice(&mut self, from: usize, held: Held, source: u32) {
    self.key_bytes.clear();
    self.keyed.clear();
    self.twice.clear();
    let step = match held {
      Held::Map => 2,
      Held::List | Held::Set => 1,
    };
    let mut entries: Vec<(Ident, u32)> = Vec::new();
    let mut at = from;
    while let Some(&Identity { ident, node }) = self.idents.get(at) {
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
    let mut by_ident: Vec<(Ident, usize)> = entries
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

    let mut distinct_entry: Vec<usize> = Vec::new();
    let mut entry_distinct: Vec<usize> = vec![0; count];
    for (i, &(ident, _)) in entries.iter().enumerate() {
      if same_ident_first[i] == i {
        let d = distinct_entry.len();
        distinct_entry.push(i);
        entry_distinct[i] = d;
        let key = self.render_key_ref(ident);
        self.keyed.push(Keyed { key });
      }
    }

    let mut distinct_first_entry: Vec<usize> = distinct_entry.clone();
    if distinct_entry.len() >= 2 {
      let key_bytes: &[u8] = &self.key_bytes;
      let keyed: &[Keyed] = &self.keyed;
      let builder: &ModelBuilder = &*self.builder;
      let magnitudes: &[u8] = &self.magnitudes;
      let transient: &[u8] = &self.judge_expr_bytes;
      let mut duplicates: Duplicates<KeySlice<'_>> =
        Duplicates::over(keyed.len(), |position: usize| {
          key_slice_at(key_bytes, keyed, builder, magnitudes, transient, position)
        });
      for (d, first) in distinct_first_entry
        .iter_mut()
        .enumerate()
        .take(keyed.len())
      {
        if let Some(earlier_d) = duplicates.first(
          d,
          key_slice_at(key_bytes, keyed, builder, magnitudes, transient, d),
        ) {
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
        self.held_again(later, first, held, source);
      }
    }
  }

  /// Produces a zero-copy [`KeyRef`] for `ident`, appending only small (<= 11 byte) scalars to
  /// `self.key_bytes` and referencing `Text`, `Bytes`, `ScratchBytes`, `TransientBytes`, `Int`,
  /// and `IntRow` payloads directly without copying.
  fn render_key_ref(&mut self, ident: Ident) -> KeyRef {
    match ident {
      Ident::Text(text) => KeyRef::Text(text),
      Ident::Bytes(bytes) => KeyRef::Bytes(bytes),
      Ident::ScratchBytes(span) => KeyRef::ScratchBytes(span),
      Ident::TransientBytes(span) => KeyRef::TransientBytes(span),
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

  /// Makes `id`, the row of `making`'s node, an object literal against the input object `def`,
  /// whose fields' rows of the trees start at `first`, and pushes its entries in the input
  /// object's order, then the task that closes it: each field it sets, and each default it leaves
  /// out, a copy. Where it is written, its unknown fields are reported, a OneOf input object's
  /// count of fields, and the required fields it leaves out, before any default is filled; a
  /// default is asked for as [`ask`](Self::ask) says, one left absent judged as a copy is, and once
  /// the budget, or `Limits::max_values` for a copy's values, cannot pay, the literal is reported
  /// once and its written fields alone are read on. A default lowering refused is read under no
  /// type arguments: its copy is one row of the type its field is written with, which fits, and no
  /// type is rebuilt for it. In a copy each default it leaves out is copied with nothing asked and
  /// no count read: the count the copy was charged for read each of their counts and found it
  /// exact, so their rows are among those it paid for.
  fn object(&mut self, id: ValueId, making: Making, def: DefId, first: u32) {
    let Making {
      node, tree, mode, ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let at = Location::new(source, raw.span);
    let library = source < self.supplied;
    // Where the literal is written its bytes pay for its reading, and in a copy the count the copy
    // was charged for read it already: uncharged, the reading is always made.
    let Some(fields) = self.fields_of(node, def, first, false) else {
      return;
    };
    let one_of = self.one_of.binary_search(&def).is_ok();
    // Each field's type is read under the object's type arguments.
    let env = making.ty.map(|ty: TyId| (ty, def));
    if mode.leans() {
      if mode.written() {
        self.unknown_fields(node, def, first, source);
        if one_of && fields.written != 1 {
          let why = Why::OneOf(OneOfCount {
            def,
            written: fields.written,
          });
          self.refuse(Refused { node, why }, tree, making.ty, mode);
        } else if !one_of {
          let _ = self.check_omitted_defaults_written(def, making.ty, fields, at, library);
        }
      }
      let from = self.items.len();
      let entries = self.entries.len();
      self.stack.push(Task::CloseObject(CloseObjectTask {
        object: id,
        from,
        entries,
      }));
      let tasks = self.stack.len();
      let alone = one_of && fields.written == 1;
      let set_end = fields.start.saturating_add(fields.len);
      for row in fields.start..set_end {
        let Some(set) = self.set_fields.get(row as usize).copied() else {
          break;
        };
        let task = self.entry_task(making, def, set, alone, env);
        self.stack.push(task);
      }
      if let Some(tail) = self.stack.get_mut(tasks..) {
        tail.reverse();
      }
      return;
    }
    let mut merge = self.merge(def, fields);
    if mode.written() {
      self.unknown_fields(node, def, first, source);
      if one_of && fields.written != 1 {
        let why = Why::OneOf(OneOfCount {
          def,
          written: fields.written,
        });
        self.refuse(Refused { node, why }, tree, making.ty, mode);
      }
      if !self.required_left_out(def, fields, at, library, env) {
        merge.default = merge.default_end;
      }
    }
    let from = self.items.len();
    let entries = self.entries.len();
    self.stack.push(Task::CloseObject(CloseObjectTask {
      object: id,
      from,
      entries,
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
          let task = self.entry_task(making, def, set, alone, env);
          self.stack.push(task);
          continue;
        }
        Next::Default(DefaultedField {
          field,
          tree: default,
        }) => (field, default),
      };
      let Some(default_tree) = self.raw.trees.get(default as usize).copied() else {
        continue;
      };
      // A default lowering refused is read under no type arguments, as a written argument lowering
      // refused is: one row of the type its field is written with, which fits, no type rebuilt for
      // it, as its count reads it. In a copy the type is the one its count read, and read already:
      // the count would have stopped at a type that cannot be built, and no copy would be made.
      let expected = if self.refused_tree(default) {
        self.written_expected(field)
      } else {
        match self.under(field, env, library) {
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
      let ty = expected.ty;
      // In a copy nothing is asked and no count is read: the count the copy was charged for read
      // this default's count, through this same reading of the literal, and it was exact, or no
      // copy would be made. So its rows are among those already paid for.
      if mode.written() {
        let env_key = self.count_env(default, env);
        let (fits, made) = match self.ask(
          default,
          ty,
          env,
          library,
          expected.rebuilt || env_key.is_some(),
        ) {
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
        if !fits && !met && !self.owned(field, default) {
          let left = !self.refused_member(field)
            && *written.get_or_insert_with(|| self.checked_where_written(making.ty, def));
          if !left {
            met = true;
            self.unfit_field(at, field, default, ty, env_key);
            // The literal owns the default's count, and each one beneath it that does not fit
            // (W:979).
            self.claim(CountKey {
              tree: default,
              ty,
              env: env_key,
            });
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
        ty,
        tree: default_tree,
        mode: Mode::Copied,
        env,
        typed: None,
        typed_span: None,
        null_forbid: NullForbid::Allow,
      }));
    }
    if let Some(tail) = self.stack.get_mut(tasks..) {
      tail.reverse();
    }
  }

  /// The task that makes the value of `set`, a field an object literal of the input object `def`,
  /// made as `making` says, sets, and its entry, now open: the field's value against its type under
  /// `env`; or, for `null`, one unresolved row when the field is required there, or when it is the
  /// one field, `alone`, of a OneOf input object's literal. A type that cannot be built under `env`
  /// makes the value one unresolved row, typed with the type the field is written with.
  fn entry_task(
    &mut self,
    making: Making,
    def: DefId,
    set: SetField,
    alone: bool,
    env: Option<(TyId, DefId)>,
  ) -> Task {
    let name = Location::new(making.tree.source, set.name);
    self.entries.push(ObjectEntry {
      field: set.field,
      name: Some(name),
      value: ValueId::new(0),
    });
    let library = making.tree.source < self.supplied;
    let expected = match self.under(set.field, env, library) {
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
    let mut value = making.child(set.node, expected.ty);
    let is_null = matches!(self.kind(set.node), RawKind::Null)
      || (self.constants.is_some() && self.is_null_value(set.node, expected.ty, making.tree));
    if is_null {
      if !making.mode.leans() && expected.non_null && !self.raw.defaults.contains_key(&set.field) {
        return Task::Refuse(Refusal {
          making: value,
          why: Why::Required(RequiredField {
            def,
            field: set.field,
          }),
        });
      }
      if alone {
        return Task::Refuse(Refusal {
          making: value,
          why: Why::OneOfNull(def),
        });
      }
    }
    if alone {
      value.null_forbid = NullForbid::OneOf(def);
    }
    Task::Make(value)
  }

  /// What the object literal `node` sets of the input object `def`, its fields' rows of the trees
  /// starting at `first`: read the first time it is asked for, and kept by the node and `def`. A
  /// field whose name is a symbol that names one of `def`'s fields sets the first field of that
  /// name, and the fields it sets are sorted by the field, one set twice kept in written order.
  ///
  /// Where a literal is written, its bytes pay for its reading. A count reads a default's literals
  /// against each input object a type argument makes their type, which no byte pays for: so when
  /// `charged`, a count's reading not kept yet pays a step of `Limits::max_value_steps` for each
  /// field it looks at, one its input object does not declare included, before it looks at it, and
  /// `None` is the budget that cannot pay, nothing kept. A reading kept costs nothing more.
  fn fields_of(&mut self, node: u32, def: DefId, first: u32, charged: bool) -> Option<Fields> {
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
      if charged && !self.charge(1) {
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

  /// Reports the field whose name is written at `at`, in the source `source`, that the input
  /// object `def` does not declare: with the nearest of `def`'s fields in the help, when one is
  /// within reach and the analysis's budget for near misses lasts.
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
    let is_object = builder.def_kind(def) == Some(DefKind::Object);
    let kind_name = if is_object { "object" } else { "input object" };
    let message = format!(
      "the {kind_name} `{}` declares no field named `{}`",
      Excerpt(builder.def_name(def)),
      Excerpt(written)
    );
    let (code, label) = if is_object {
      (schema::INVALID_DEFAULT_VALUE, "invalid default value")
    } else {
      (
        schema::UNDEFINED_INPUT_OBJECT_FIELD,
        "undefined input object field",
      )
    };
    let mut report = Diagnostic::builder(code, Location::new(source, at))
      .message(message)
      .primary_label(label);
    if let Some(near) = near {
      report = report.help(near);
    }
    self.reporter.report(report.build());
  }

  /// Reports each required field of the input object `def` that the object literal at `at`
  /// leaves out, its fields set being `fields`, each a step charged first, but where the built-in
  /// library writes it, `library`; one that may be required is reported when its type under `env`
  /// is non-null. Answers `false`, once it has reported the literal past the budget, when the
  /// budget cannot pay, or a type cannot be built under `env`: the rest is not read.
  fn required_left_out(
    &mut self,
    def: DefId,
    fields: Fields,
    at: Location,
    library: bool,
    env: Option<(TyId, DefId)>,
  ) -> bool {
    let Some(input) = self.input(def) else {
      return true;
    };
    let PoolRange { start, end } = input.required;
    let set_end = fields.start.saturating_add(fields.len);
    let mut set = fields.start;
    for row in start..end {
      let Some(&RequiredFlag {
        field,
        may_be_required: maybe,
      }) = self.required.get(row as usize)
      else {
        break;
      };
      // The fields it sets are in member order too: pass those before this one.
      while set < set_end
        && self
          .set_field_at(set)
          .is_some_and(|kept: MemberId| kept < field)
      {
        set = set.saturating_add(1);
      }
      if set < set_end && self.set_field_at(set) == Some(field) {
        continue;
      }
      if !library && !self.charge(1) {
        self.object_starved(at, Stop::Steps);
        return false;
      }
      if maybe {
        match self.under(field, env, library) {
          Ok(expected) if !expected.non_null => continue,
          Ok(_) => {}
          Err(stop) => {
            self.object_starved(at, stop);
            return false;
          }
        }
      }
      self.missing_field(def, field, at);
    }
    true
  }

  /// The field the kept row `row` of the fields object literals set sets.
  fn set_field_at(&self, row: u32) -> Option<MemberId> {
    self
      .set_fields
      .get(row as usize)
      .map(|set: &SetField| set.field)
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
      tree,
      mode,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let id = self.push(Location::new(tree.source, raw.span), mode, node);
    if let Some(ty) = ty {
      self.builder.set_value_ty(id, ty);
    }
    // A row of a written path keeps its path, whatever it becomes.
    self.path(id, raw.kind);
    if matches!(why, Why::OneOfNull(_) | Why::Required(_))
      && let RawKind::Path(row) = raw.kind
      && self.constants.is_some()
      && let ConstantLookup::Found(const_def) = self.lookup_constant(row, tree)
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
  fn close_object(&mut self, object: ValueId, from: usize, entries: usize) {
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
    self.items.truncate(from);
    self.idents.truncate(from);
    self.entries.truncate(entries);
  }

  /// What `kind` is made against `ty`, told by the two, whether the site leans on types' defaults
  /// (`leans`), and, for a type that names type parameters, by the walk's definition: no literal is
  /// read.
  fn classify(&self, kind: RawKind, ty: Option<TyId>, leans: bool) -> Class {
    // Asked before the type, so that no type that keeps a literal as written keeps the text of a
    // value lowering refused whole. A refused node nested in a list a custom scalar keeps whole is
    // never asked about: the list's text is kept with it, a suffixed integer of an unavailable
    // width or an interim form among it, and lowering has reported that node. One nested in a list
    // a `bytes` value reads is met by that reading, unasked, and `reported_by_lowering` keeps its
    // refusal silent.
    if matches!(kind, RawKind::Refused) {
      return Class::Refused;
    }
    let Some(ty) = ty else {
      return Class::NoValue;
    };
    let builder: &ModelBuilder = &*self.builder;
    if !builder.ty_closed(ty) {
      // Only an instantiation can judge a value of a type that names type parameters, but a whole
      // `null` fits none where every one of them makes the type non-null, as `never_null` says:
      // written or copied, it is one unresolved row, refused where it is written.
      //
      // `never_null` reads the walk's definition, `self.owner`, through `forced`, so a class here
      // is told by the kind, the type and that definition. The counts and verdicts kept by tree
      // and type alone hold all the same under the current scoping: a type that names a
      // definition's parameter is met only while the walk is in that definition; the check at
      // each instantiation reads closed types alone; and no member is written with a
      // collection's parameter, a scalar having no member.
      let never = matches!(kind, RawKind::Null) && self.never_null(ty);
      return if never {
        Class::NotNull
      } else {
        Class::NoValue
      };
    }
    let class = match builder.ty_shape(ty) {
      Some(Shape::Named(def)) => match (self.base(def, ty, leans), kind) {
        (Some(Base::Object(def)), RawKind::Object(first)) => {
          Class::Object(ObjectClass { def, first })
        }
        (Some(Base::Set(element)), RawKind::Set) => Class::Set(element),
        (Some(Base::Map(types)), RawKind::Map) => Class::Map(types),
        // An extern collection under the switch keeps any literal but a collection literal as
        // written: `null` is told below, as for every class, and the other collection's literal
        // falls to the next arm and stays refused. It follows the two arms that take a
        // collection's own literal, so that those are never kept as written.
        (Some(Base::Set(_) | Base::Map(_)), _)
          if !matches!(kind, RawKind::Set | RawKind::Map)
            && self.as_written.binary_search(&def).is_ok() =>
        {
          Class::Leaf(Base::Kept)
        }
        (Some(base), _) => Class::Leaf(base),
        (None, _) => return Class::NoValue,
      },
      Some(Shape::List(element)) => match kind {
        RawKind::List => Class::List(element),
        _ => Class::Lone(element),
      },
      Some(Shape::Param(_) | Shape::Unresolved) | None => return Class::NoValue,
    };
    if matches!(kind, RawKind::Null) {
      return if builder.ty_non_null(ty) {
        Class::NotNull
      } else {
        Class::Null
      };
    }
    class
  }

  /// What the named type `ty`, of `def`, takes: `None` when it can take no value. A collection is
  /// asked first: a set of its one argument, or a map from its first to its second, the type's
  /// first argument non-null there however it is written; one of another count of arguments, or
  /// one its own package makes both, takes no value, the collection's arity being another rule's.
  /// When `leans` is true (a default-leaning position), an output object takes object literals too.
  fn base(&self, def: DefId, ty: TyId, leans: bool) -> Option<Base> {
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
      DefKind::Object if leans => Some(Base::Object(def)),
      DefKind::Interface if leans => Some(Base::Interface),
      DefKind::Scalar => Some(Base::Kept),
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

  /// Whether `ty` is a custom scalar (not a collection, primitive, `string`, `id`, `bytes`,
  /// `NonZero`, or `TypeRef`) that keeps literals as written and takes no `const { … }` block (S5).
  pub(super) fn is_kept_scalar_ty(&self, ty: Option<TyId>) -> bool {
    let Some(ty) = ty else {
      return false;
    };
    matches!(
      self.builder.ty_shape(ty),
      Some(Shape::Named(def))
        if self.builder.def_kind(def) == Some(DefKind::Scalar)
          && self.builder.def_collection(def).is_none()
          && self.primitive(def).is_none()
          && Some(def) != self.builtins.string
          && Some(def) != self.builtins.id
          && Some(def) != self.builtins.bytes
          && Some(def) != self.builtins.non_zero
          && Some(def) != self.builtins.type_ref
    )
  }

  /// If `node` (a literal kept verbatim for a custom scalar) sits inside a `const { … }` block or
  /// contains a nested `const { … }` block, returns the node index at which `invalid-operand`
  /// (`Why::BlockForKept`) is reported (S5, DC36).
  #[inline]
  pub(super) fn kept_block_node(&self, node: u32) -> Option<u32> {
    if self.raw.in_block(node) {
      return Some(node);
    }
    let after = self.raw.nodes.get(node as usize)?.after;
    self.raw.first_block_in(node, after)
  }

  /// Makes `id`, the row of `node`, of `tree`, what `base` takes of it. Answers its identity, when
  /// it has one. With no `id` it reads the node exactly so, through the same kept reads, and writes
  /// no row: what does not fit is told by what tells it where the node is written.
  fn leaf(
    &mut self,
    id: Option<ValueId>,
    node: u32,
    tree: RawTree,
    base: Base,
    env: Option<(TyId, DefId)>,
    need_ident: bool,
  ) -> Result<Option<Ident>, Refused> {
    let source = tree.source;
    let kind = self.kind(node);
    let refused = move |why: Why| Refused { node, why };
    match (base, kind) {
      (Base::Kept, _) => {
        if let Some(block_node) = self.kept_block_node(node) {
          return Err(Refused {
            node: block_node,
            why: Why::BlockForKept,
          });
        }
        if let Some(id) = id {
          self.literal(id, node, tree);
        }
        Ok(None)
      }
      (Base::Enum(def), RawKind::Path(row)) => self.enum_value(id, node, row, def, tree),
      (Base::TypeRef, RawKind::Path(row)) => self.type_value(id, node, row, tree),
      (Base::Bool, RawKind::Boolean(flag)) => {
        if let Some(id) = id {
          self.builder.set_bool(id, flag);
        }
        Ok(Some(Ident::Bool(flag)))
      }
      (Base::Char, RawKind::Char(ch)) => {
        if let Some(id) = id {
          self.builder.set_char(id, ch);
        }
        Ok(Some(Ident::Char(ch)))
      }
      (Base::Char, RawKind::String) if self.types.options().char_from_string() => {
        let ch = self.single_char(node, source).ok_or(refused(Why::Kind))?;
        if let Some(id) = id {
          self.builder.set_char(id, ch);
        }
        Ok(Some(Ident::Char(ch)))
      }
      (Base::String | Base::Id, RawKind::String) | (Base::Id, RawKind::Id) => {
        let text = self.cooked(node, source).ok_or(refused(Why::Kind))?;
        if let Some(id) = id {
          self.builder.give_string(id, text);
        }
        Ok(Some(Ident::Text(text)))
      }
      (Base::Int(range), RawKind::Int(IntSpelling { radix, suffix_len })) => {
        if suffix_len > 0
          && self.int_suffix(node, source, suffix_len)
            != Some(IntPrimitive::new(range.signed, range.width))
        {
          return Err(refused(Why::Kind));
        }
        let SignedConversion {
          negative,
          converted,
        } = self.int(id, node, tree, radix, range)?;
        Ok(Some(Ident::Int(Digits {
          negative: negative && converted.len != 0,
          start: converted.start,
          len: converted.len,
        })))
      }
      (
        Base::Id,
        RawKind::Int(IntSpelling {
          radix,
          suffix_len: 0,
        }),
      ) => {
        let SignedConversion {
          negative,
          converted,
        } = self.int(id, node, tree, radix, ID_RANGE)?;
        Ok(Some(Ident::Decimal(Digits {
          negative: negative && converted.len != 0,
          start: converted.start,
          len: converted.len,
        })))
      }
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
        let bits = self.float(id, node, tree, single)?;
        Ok(Some(Ident::Float(bits)))
      }
      (Base::Float(FloatBase { single }), RawKind::Int(IntSpelling { suffix_len: 0, .. })) => {
        let bits = self.float(id, node, tree, single)?;
        Ok(Some(Ident::Float(bits)))
      }
      (Base::Bytes, RawKind::String | RawKind::Bytes | RawKind::List) => {
        if let Some(id) = id {
          let bytes = self.bytes(node, tree, env)?;
          self.builder.give_bytes(id, bytes);
          Ok(Some(Ident::Bytes(bytes)))
        } else if self.checking_instantiations {
          self.judge_bytes(node, tree, env, need_ident)
        } else {
          let bytes = self.bytes(node, tree, env)?;
          Ok(Some(Ident::Bytes(bytes)))
        }
      }
      // Every literal a base does not take: a collection takes its own literal alone, and a
      // collection literal is a value of its collection alone.
      _ => {
        if let RawKind::Path(row) = kind
          && let Some(resolved) = self.check_non_constant_qualified_path(row, tree)
        {
          return resolved;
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

  /// Makes `id` the integer `node`, one of `tree`'s, is, of `radix`, when it is in `range`, and no
  /// row with no `id`. Its digits are counted first, and a count past what the width holds refuses
  /// it unconverted. Answers whether it is written below zero, and its magnitude.
  fn int(
    &mut self,
    id: Option<ValueId>,
    node: u32,
    tree: RawTree,
    radix: Radix,
    range: Range,
  ) -> Result<SignedConversion, Refused> {
    let source = tree.source;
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
    if let Some(id) = id {
      let row = self.int_row(node, tree, scanned.negative, converted);
      self.builder.give_int(id, row);
    }
    Ok(SignedConversion {
      negative: scanned.negative,
      converted,
    })
  }

  /// Makes `id` the float `node`, one of `tree`'s, a float or an integer, reads as in `f32` when
  /// `single` and in `f64` otherwise, when it is finite there, and no row with no `id`: an `f32` is
  /// the literal rounded once to `f32`, never its `f64` rounded again, and is kept widened to an
  /// `f64`, which is exact. Answers its identity: the bits of its value in its type, `-0.0` made
  /// `0.0`.
  fn float(
    &mut self,
    id: Option<ValueId>,
    node: u32,
    tree: RawTree,
    single: bool,
  ) -> Result<u64, Refused> {
    let refused = move |why: Why| Refused { node, why };
    let read = self
      .float_read(node, tree.source)
      .ok_or(refused(Why::Kind))?;
    // Adding `0.0` makes `-0.0` `0.0`, and leaves every other value as it is.
    if single {
      let narrow = read.single.ok_or(refused(Why::Single))?;
      if let Some(id) = id {
        let row = self.float_row(node, tree, f64::from(narrow), true);
        self.builder.give_float(id, row);
      }
      return Ok(u64::from((narrow + 0.0).to_bits()));
    }
    let value = read.value.ok_or(refused(Why::Infinite))?;
    if let Some(id) = id {
      let row = self.float_row(node, tree, value, false);
      self.builder.give_float(id, row);
    }
    Ok((value + 0.0).to_bits())
  }

  /// The bytes `node`, a string, a `b"…"` literal, or a list, is as a `bytes` value, kept: a
  /// string's cooked text's UTF-8 encoding, a `b"…"` literal's decoded bytes, or a list's elements,
  /// each an integer from 0 to 255.
  /// Canonical instantiation environment key for caching `bytes` list decodings when typed forms
  /// are present in the program.
  fn bytes_env_key(&mut self, tree: RawTree, env: Option<(TyId, DefId)>) -> Option<TyId> {
    if self.raw.has_typed_forms
      && let (Some((env_ty, env_def)), Some(owner)) = (env, tree.owner)
      && env_def == owner
    {
      Some(self.nullable(env_ty, env_def))
    } else {
      None
    }
  }

  fn bytes(
    &mut self,
    node: u32,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
  ) -> Result<Bytes, Refused> {
    let key = (node, self.bytes_env_key(tree, env));
    if let Some(&bytes) = self.byte_strings.get(&key) {
      return bytes;
    }
    let bytes = match self.decode_bytes_into_scratch(node, tree, env) {
      Ok(DecodedBytes::Scratch) => Ok(self.builder.keep_bytes(self.scratch.as_bytes())),
      Ok(DecodedBytes::Octets) => Ok(self.builder.keep_bytes(&self.octets)),
      Err(err) => Err(err),
    };
    self.byte_strings.insert(key, bytes);
    bytes
  }

  /// Validates a `bytes` literal or list during generic instantiation judgment without appending
  /// anything to `model.magnitudes` (§5.4). Non-expression literals are cached once in coercion's
  /// temporary scratch pool; expression-bearing `bytes` lists re-evaluate on every instantiation so
  /// `max_expression_steps` is charged per instantiation while keeping zero model storage.
  fn judge_bytes(
    &mut self,
    node: u32,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
    need_ident: bool,
  ) -> Result<Option<Ident>, Refused> {
    let has_expr = self.bytes_list_has_expr(node);
    if !has_expr {
      let key = (node, self.bytes_env_key(tree, env));
      if let Some(&cached) = self.byte_strings.get(&key) {
        return cached.map(|b| Some(Ident::Bytes(b)));
      }
      if let Some(&cached) = self.judge_byte_strings.get(&key) {
        return cached.map(|span| Some(Ident::ScratchBytes(span)));
      }
      let decoded = match self.decode_bytes_into_scratch(node, tree, env) {
        Ok(DecodedBytes::Scratch) => {
          let start = dense(self.magnitudes.len());
          let bytes = self.scratch.as_bytes();
          let len = dense(bytes.len());
          self.magnitudes.extend_from_slice(bytes);
          Ok(ByteSpan { start, len })
        }
        Ok(DecodedBytes::Octets) => {
          let start = dense(self.magnitudes.len());
          let len = dense(self.octets.len());
          self.magnitudes.extend_from_slice(&self.octets);
          Ok(ByteSpan { start, len })
        }
        Err(err) => Err(err),
      };
      self.judge_byte_strings.insert(key, decoded);
      return decoded.map(|span| Some(Ident::ScratchBytes(span)));
    }
    match self.decode_bytes_into_scratch(node, tree, env)? {
      DecodedBytes::Scratch => {
        if !need_ident {
          return Ok(None);
        }
        let start = dense(self.judge_expr_bytes.len());
        let bytes = self.scratch.as_bytes();
        let len = dense(bytes.len());
        self.judge_expr_bytes.extend_from_slice(bytes);
        Ok(Some(Ident::TransientBytes(ByteSpan { start, len })))
      }
      DecodedBytes::Octets => {
        if !need_ident {
          return Ok(None);
        }
        let start = dense(self.judge_expr_bytes.len());
        let len = dense(self.octets.len());
        self.judge_expr_bytes.extend_from_slice(&self.octets);
        Ok(Some(Ident::TransientBytes(ByteSpan { start, len })))
      }
    }
  }

  /// Whether `node` is a `RawKind::List` containing at least one `Unary` or `Binary` expression
  /// element (directly or under `Typed` wrappers) that must re-charge `max_expression_steps` at
  /// each generic instantiation.
  fn bytes_list_has_expr(&self, node: u32) -> bool {
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return false;
    };
    if !matches!(raw.kind, RawKind::List) {
      return false;
    }
    let mut child = node.saturating_add(1);
    while child < raw.after {
      let Some(element) = self.raw.nodes.get(child as usize).copied() else {
        break;
      };
      let mut inner_idx = child;
      let mut inner = element;
      while let RawKind::Typed(_) = inner.kind {
        inner_idx = inner_idx.saturating_add(1);
        let Some(next_inner) = self.raw.nodes.get(inner_idx as usize).copied() else {
          break;
        };
        inner = next_inner;
      }
      if matches!(inner.kind, RawKind::Unary(_) | RawKind::Binary(_)) {
        return true;
      }
      if element.after <= child {
        break;
      }
      child = element.after;
    }
    false
  }

  /// Decodes `node` (a string, a `b"…"` literal, or a list of bytes) into `self.scratch` or
  /// `self.octets` without writing to `ModelBuilder`.
  fn decode_bytes_into_scratch(
    &mut self,
    node: u32,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
  ) -> Result<DecodedBytes, Refused> {
    let source = tree.source;
    let refused = move |why: Why| Refused { node, why };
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
          // A block byte string has no `\x` escape: `b"""\x41"""` is four literal bytes (DC14).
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
        let mut child = node.saturating_add(1);
        while child < raw.after {
          let Some(element) = self.raw.nodes.get(child as usize).copied() else {
            break;
          };
          // Unwrap typed ascriptions `u8(…)` inside a `bytes` list silently (zero `TypeExprRow`s).
          let mut inner_idx = child;
          let mut inner = element;
          let mut bad_typed = false;
          while let RawKind::Typed(raw_type) = inner.kind {
            let library = source < self.supplied;
            let resolved = match self.resolve_raw_type_silent(raw_type, tree, env, library) {
              Ok(r) => r,
              Err(stop) => {
                return Err(Refused {
                  node: child,
                  why: Why::Unbuilt(stop),
                });
              }
            };
            let Some(t) = resolved else {
              return Err(Refused {
                node: child,
                why: Why::UnresolvedTyped(raw_type),
              });
            };
            if !self.builder.ty_closed(t) {
              return Err(Refused {
                node: child,
                why: Why::OpenTyped,
              });
            }
            let u8_ty = self.u8_ty();
            let matches_u8 = match u8_ty {
              Some(u8_t) => self.same_nullable(t, u8_t),
              None => false,
            };
            if !matches_u8 {
              bad_typed = true;
              break;
            }
            inner_idx = inner_idx.saturating_add(1);
            let Some(next_inner) = self.raw.nodes.get(inner_idx as usize).copied() else {
              bad_typed = true;
              break;
            };
            inner = next_inner;
          }
          if bad_typed {
            return Err(Refused {
              node: child,
              why: Why::Byte,
            });
          }
          match inner.kind {
            RawKind::Int(IntSpelling { radix, suffix_len }) => {
              if suffix_len > 0
                && self.int_suffix(inner_idx, source, suffix_len)
                  != Some(IntPrimitive::new(false, 8))
              {
                return Err(Refused {
                  node: inner_idx,
                  why: Why::Byte,
                });
              }
              let byte = self
                .byte(inner_idx, source, radix)
                .map_err(|why: Why| Refused {
                  node: inner_idx,
                  why,
                })?;
              self.octets.push(byte);
            }
            RawKind::Path(row) if self.constants.is_some() => {
              match self.const_byte(inner_idx, row, tree)? {
                Some(byte) => self.octets.push(byte),
                None => {
                  if reported.is_none() {
                    reported = Some(inner_idx);
                  }
                }
              }
            }
            RawKind::Unary(_) | RawKind::Binary(_) => {
              let byte = match self.eval_byte_list_expr(inner_idx, tree, env) {
                Ok(byte) => byte,
                Err(fail_idx) => {
                  if self.is_expr_open_typed(fail_idx) {
                    return Err(Refused {
                      node: inner_idx,
                      why: Why::OpenTyped,
                    });
                  }
                  return Err(Refused {
                    node: inner_idx,
                    why: Why::ExprFailed(fail_idx),
                  });
                }
              };
              self.octets.push(byte);
            }
            RawKind::Refused => {
              if reported.is_none() {
                reported = Some(inner_idx);
              }
            }
            _ => {
              return Err(Refused {
                node: inner_idx,
                why: Why::Byte,
              });
            }
          }
          if element.after <= child {
            break;
          }
          child = element.after;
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

  /// Makes `id` the value of the enum `def` that `node`, the path at `row` of `tree`, names. A
  /// bare name is looked up under `def` and nothing else. A qualified one's segments but the last
  /// are resolved once, as a type, where the value is written, and must name `def`: another enum,
  /// a parameter, `NonZero` or a module does not fit, and a prefix the resolver refused leaves the
  /// value unresolved and says nothing more, the resolver having said why. Answers the value's
  /// identity, its member, when it names one. With no `id` it makes no row.
  fn enum_value(
    &mut self,
    id: Option<ValueId>,
    node: u32,
    row: u32,
    def: DefId,
    tree: RawTree,
  ) -> Result<Option<Ident>, Refused> {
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
            EnumAlias::Unresolved => return Ok(None),
            EnumAlias::Enum(_) | EnumAlias::Other => return Err(refused(Why::Kind)),
          }
        }
        Resolved::Unresolved => return Ok(None),
        Resolved::Def(_) | Resolved::NonZero(_) | Resolved::Module(_) | Resolved::Param(_) => {
          return Err(refused(Why::Kind));
        }
      }
    }
    match self.members.get(&(def, last)) {
      Some(&member) => {
        if let Some(id) = id {
          self.builder.set_enum(id, def, member);
        }
        Ok(Some(Ident::Member(member)))
      }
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
    if self.bare_aliases.is_none() {
      self.bare_aliases = self.types.bare_aliases.take();
    }
    let result = match self.bare_aliases.as_mut() {
      Some(bare) => match crate::graphqlx::instantiate::expand_bare_alias(
        bare,
        self.sources,
        self.types,
        self.builder,
        self.reporter,
        alias,
        prefix_at,
      ) {
        Some(ty) => match self.builder.ty_shape(ty) {
          Some(Shape::Named(target)) => EnumAlias::Enum(target),
          Some(Shape::Unresolved) | None => EnumAlias::Unresolved,
          Some(Shape::List(_) | Shape::Param(_)) => EnumAlias::Other,
        },
        None => EnumAlias::Unresolved,
      },
      None => EnumAlias::Unresolved,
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

  /// Makes `id` the type value that `node`, the path at `row` of `tree`, names: its whole path
  /// resolved once, as a type, where the value is written. A definition of any kind is a type
  /// value; a type parameter, an alias such as `NonZeroU32`, which names an instantiation, and a
  /// module do not fit; a path the resolver refused leaves the value unresolved and says nothing
  /// more, the resolver having said why, whoever asked first. A type value has no identity. With
  /// no `id` it makes no row.
  fn type_value(
    &mut self,
    id: Option<ValueId>,
    node: u32,
    row: u32,
    tree: RawTree,
  ) -> Result<Option<Ident>, Refused> {
    let refused = move |why: Why| Refused { node, why };
    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      return Err(refused(Why::Kind));
    };
    if path.written.is_none() {
      return Err(refused(Why::Kind));
    }
    match self.named(row, path, tree) {
      Resolved::Def(def) => {
        if let Some(id) = id {
          self.builder.set_type_value(id, def);
        }
        Ok(None)
      }
      Resolved::Unresolved => Ok(None),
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
    let spelled = self.spelling(tree);
    let (start, end) = self
      .raw
      .nodes
      .get(node as usize)
      .map_or((0, 0), |raw: &RawNode| (raw.span.start(), raw.span.end()));
    let from = self.spelled_at(spelled, start);
    let to = self.spelled_at(spelled, end);
    let text = spelled.text.within(from, to.saturating_sub(from));
    self.update(slot, |kept: &mut Kept| kept.text = Some(text));
    text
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
      let mut cur = node;
      let mut cur_kind = kind;
      while matches!(cur_kind, RawKind::Typed(_)) {
        cur = cur.saturating_add(1);
        cur_kind = self.kind(cur);
      }
      match cur_kind {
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
        RawKind::Typed(_) | RawKind::Refused => return None,
      }
    };
    let text = self.text(node, tree);
    let row = self.builder.push_literal(kind, text);
    self.update(slot, |kept: &mut Kept| kept.literal = Some(row));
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
      MismatchContext::Byte => "",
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

  /// The wrong-type help for a judged count `key` whose failure met a suffixed number mismatch, if
  /// any.
  fn suffixed_mismatch_help(&self, key: CountKey) -> Option<String> {
    let mismatch = *self.mismatches.get(&key)?;
    let raw = self.raw.nodes.get(mismatch.node as usize).copied()?;
    let actual = self.literal_suffix(mismatch.node, mismatch.source)?;
    let literal = Excerpt(self.raw.text(mismatch.source, raw.span));
    Some(self.suffix_mismatch_help(literal, actual, mismatch.expected, mismatch.context))
  }

  /// `node`, an integer of `radix`, as scanned, kept. Applies a folded prefix `-` inside a
  /// `const { … }` block (DC12).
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
    // A long decimal integer's conversion is quadratic in its digits: it is paid for first, unless
    // the built-in library writes it.
    let cost = match radix {
      Radix::Decimal => number::decimal_cost(scanned.significant),
      Radix::Hex | Radix::Octal | Radix::Binary => 0,
    };
    if cost > 0 && source >= self.supplied && !self.charge(cost) {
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
  /// cannot pay them.
  fn charge(&mut self, steps: u32) -> bool {
    self.values.charge(steps)
  }

  /// Spends `rows` steps of `Limits::max_value_steps` and `rows` values of `Limits::max_values`,
  /// for as many rows that no literal writes: all of both or none, the steps asked first. `Err`
  /// with the budget that cannot pay, nothing spent.
  fn charge_rows(&mut self, rows: u32) -> Result<(), Budget> {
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
    if let Why::UnresolvedTyped(raw_type) = refused.why {
      self.report_raw_type_errors(raw_type, tree);
      return;
    }
    if matches!(refused.why, Why::OpenTyped) {
      return;
    }
    let Some(raw) = self.raw.nodes.get(refused.node as usize).copied() else {
      return;
    };
    if self.reported_by_lowering(refused.node) {
      return;
    }
    let at = Location::new(source, raw.span);
    // A `resource-limit` is said once for each place and kind of limit.
    let spent = match refused.why {
      Why::Costly(_) => Some(Spent::ValueSteps),
      Why::Unbuilt(stop) => Some(stop.spent(Spent::ValueSteps)),
      _ => None,
    };
    if spent.is_some_and(|spent: Spent| !self.types.say_limit(at, spent)) {
      return;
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
      Why::ExprFailed(_) | Why::UnresolvedTyped(_) | Why::OpenTyped | Why::Silent => return,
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
    ) && self.constants.is_some()
      && let RawKind::Path(row) = raw.kind
      && let ConstantLookup::Found(const_def) = self.lookup_constant(row, tree)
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

  /// Reports that an interface variant's synthetic inner object row at `at` is past `budget`.
  pub(super) fn variant_limit(&mut self, at: Location, budget: Budget) {
    let message = match budget {
      Budget::Steps => Message {
        text: format!(
          "completing this interface variant passes `Limits::max_value_steps`, {}, the steps the \
           analysis may take to complete values",
          self.values.max()
        ),
        help: Cow::Borrowed("raise the limit with `Limits::with_max_value_steps`"),
      },
      Budget::Values => Message {
        text: format!(
          "completing this interface variant passes `Limits::max_values`, {}, the values the \
           analysis may read and make",
          self.raw.budget.max()
        ),
        help: Cow::Borrowed("raise the limit with `Limits::with_max_values`"),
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

/// Resolves `keyed[position]` into a zero-copy [`KeySlice`] without copying large payloads.
fn key_slice_at<'k>(
  key_bytes: &'k [u8],
  keyed: &[Keyed],
  builder: &'k ModelBuilder,
  magnitudes: &'k [u8],
  transient: &'k [u8],
  position: usize,
) -> KeySlice<'k> {
  let Some(&Keyed { key }) = keyed.get(position) else {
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
    KeyRef::TransientBytes(ByteSpan { start, len }) => {
      KeySlice::Bytes(run_of(transient, start, len))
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
