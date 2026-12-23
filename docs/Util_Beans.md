# Ada Beans
A [Java Bean](https://en.wikipedia.org/wiki/JavaBean)(http://en.wikipedia.org/wiki/JavaBean) is an object that
allows to access its properties through getters and setters. Java Beans
rely on the use of Java introspection to discover the [Java Bean](https://en.wikipedia.org/wiki/JavaBean) object properties.

An Ada Bean has some similarities with the [Java Bean](https://en.wikipedia.org/wiki/JavaBean) as it tries to expose
an object through a set of common interfaces.  Since Ada does not have introspection,
some developer work is necessary. The Ada Bean framework consists of:

  * An `Object` concrete type that allows to hold any data type such
  as boolean, integer, floats, strings, dates and Ada bean objects.
  * A `Bean` interface that exposes a `Get_Value` and `Set_Value`
  operation through which the object properties can be obtained and modified.
  * A `Method_Bean` interface that exposes a set of method bindings
  that gives access to the methods provided by the Ada Bean object.

The benefit of Ada beans comes when you need to get a value or invoke
a method on an object but you don't know at compile time the object or method.
That step being done later through some external configuration or presentation file.

The Ada Bean framework is the basis for the implementation of
[Ada Server Faces](https://gitlab.com/stcarrez/ada-asf) and [Ada EL](https://gitlab.com/stcarrez/ada-el).  It allows the presentation layer to
access information provided by Ada beans.

To use the packages described here, use the following GNAT project:

```Ada
with "utilada_base";
```

## Objects
The `Util.Beans.Objects` package provides a data type to manage entities of different types
by using the same abstraction.  The `Object` type allows to hold various values of different
types.

An `Object` can hold one of the following values:

  * a boolean,
  * a long long integer,
  * a date,
  * a string,
  * a wide wide string,
  * an array of objects,
  * a generic data bean,
  * a map of objects,
  * a vector of object

Several operations are provided to convert a value into an `Object`.

```Ada
with Util.Beans.Objects;
  Value : Util.Beans.Objects.Object
     := Util.Beans.Objects.To_Object (String '("something"));
  Value := Value + To_Object (String '("12"));
  Value := Value - To_Object (Integer (3));

```

The package provides various operations to check, convert and use the `Object`
type.

| Name      | Description                              |
| --------- | ---------------------------------------- |
| Is_Empty  | Returns true if the object is the empty string or empty list |
| Is_Null   | Returns true if the object does not contain any value |
| Is_Array  | Returns true if the object is an array |
| Get_Type  | Get the type of the object |
| To_String | Converts the object to a string |
| To_Wide_Wide_String | Convert to a wide wide string |
| To_Unbounded_String | Convert to an unbounded string |
| To_Boolean | Convert to a boolean |
| To_Integer | Convert to an integer |
| To_Long_Integer | Convert to a long integer |
| To_Long_Long_Integer | Convert to a long long integer |
| To_Float   | Convert to a float |
| To_Long_Float | Convert to a long float |
| To_Long_Long_Float | Convert to a long long float |
| To_Duration  | Convert to a duration |
| To_Bean | Convert to an access to the Read_Only_Bean'Class |

## Type coercion and conversion rules
The `To_*` functions delegate the conversion to the type definition of the
value:

* a string is parsed with the Ada `'Value` attribute for numeric
  conversions (a malformed string raises `Constraint_Error`),
* numbers, booleans, durations and dates are converted to their string
  representation,
* the null object (`Null_Object`) converts to the string `"null"`, 0,
  False or a zero duration depending on the target type,
* a type that does not support the requested conversion raises
  `Conversion_Error`.

The arithmetic operators (`+`, `-`, `*`, `/`, `mod`, unary `-`) coerce both
operands to a common type: float if either operand is a float, integer if
either operand is an integer, duration when a time value is involved, and
float otherwise.  String operands are parsed as numbers.  The `&` operator
concatenates the string representation of both operands, or combines two
booleans with `and`.  Comparison operators use the same coercion rules.

## Reading bean properties safely
To read a property of a bean object, use `Has_Value` to check that the name
exists (and holds a non-null value), and the `Get_Value`, `Get_String`,
`Get_Integer` or `Get_Boolean` operations with a default value:

```Ada
 if Has_Value (Person, "age") then
    Age := Get_Integer (Person, "age", 0);
 end if;
```

To iterate over the elements of a map or vector bean, use the Ada 2022
iterator provided by `Util.Beans.Objects.Iterators`:

```Ada
 for E of Util.Beans.Objects.Iterators.First (Person) loop
    ...
 end loop;
```

Conversion to a time or enumeration is provided by specific packages.

The support for enumeration is made by the generic package
`Util.Beans.Objects.Enums` which must be instantiated with the enumeration
type.  Example of instantiation:

```Ada
 with Util.Beans.Objects.Enum;
 ...
    type Color_Type is (GREEN, BLUE, RED, BROWN);
    package Color_Enum is
       new Util.Beans.Objects.Enum (Color_Type);
```

Then, two functions are available to convert the enum value into an `Object`
or convert back the `Object` in the enum value:

```Ada
 Color : Object := Color_Enum.To_Object (BLUE);
 C : Color_Type := Color_Enum.To_Value (Color);
```

## Object maps
The `Util.Beans.Objects.Maps` package provides a map of objects with a `String`
as key.  This allows to associated names to objects.
To create an instance of the map, it is possible to use the `Create` function
as follows:

```Ada
with Util.Beans.Objects.Maps;
...
   Person : Util.Beans.Objects.Object := Util.Beans.Objects.Maps.Create;
```

Then, it becomes possible to populate the map with objects by using
the `Set_Value` procedure as follows:

```Ada
Util.Beans.Objects.Set_Value (Person, "name",
                              To_Object (Name));
Util.Beans.Objects.Set_Value (Person, "last_name",
                              To_Object (Last_Name));
Util.Beans.Objects.Set_Value (Person, "age",
                              To_Object (Age));
```

Getting a value from the map is done by using the `Get_Value` function:

```Ada
Name : Util.Beans.Objects.Object := Get_Value (Person, "name");
```

It is also possible to iterate over the values of the map by using
the `Iterate` procedure or by using the iterator support provided by
the `Util.Beans.Objects.Iterators` package.

## Object vectors
The `Util.Beans.Objects.Vectors` package provides a vector of objects.
To create an instance of the vector, it is possible to use the `Create` function
as follows:

```Ada
with Util.Beans.Objects.Vectors;
...
   List : Util.Beans.Objects.Object := Util.Beans.Objects.Vectors.Create;
```

## Datasets
The `Datasets` package implements the `Dataset` list bean which
defines a set of objects organized in rows and columns.  The `Dataset`
implements the `List_Bean` interface and allows to iterate over its rows.
Each row defines a `Bean` instance and allows to access each column value.
Each column is associated with a unique name.  The row `Bean` allows to
get or set the column by using the column name.

```Ada
 with Util.Beans.Objects.Datasets;
 ...
    Set : Util.Beans.Objects.Datasets.Dataset_Access
        := new Util.Beans.Objects.Datasets.Dataset;
```

After creation of the dataset instance, the first step is to define
the columns that composed the list.  This is done by using the `Add_Column`
procedure:

```Ada
 Set.Add_Column ("name");
 Set.Add_Column ("email");
 Set.Add_Column ("age");
```

To populate the dataset, the package only provide the `Append` procedure
which adds a new row and calls a procedure whose job is to fill the columns
of the new row.  The procedure gets the row as an array of `Object`:

```Ada
 procedure Fill (Row : in out Util.Beans.Objects.Object_Array) is
 begin
    Row (Row'First) := To_Object (String '("Yoda"));
    Row (Row'First + 1) := To_Object (String '("Yoda@Dagobah"));
    Row (Row'First + 2) := To_Object (Integer (900));
 end Fill;
 Set.Append (Fill'Access);

```

The dataset instance is converted to an `Object` by using the `To_Object`
function.  Note that the default behavior of `To_Object` is to take
the ownership of the object and hence it will be released automatically.

```Ada
 List : Util.Beans.Objects.Object
    := Util.Beans.Objects.To_Object (Set);
```

## Object iterator
Iterators are provided by the `Util.Beans.Objects.Iterators` package.
The iterator instance is created by using either the `First` or `Last`
function on the object to iterate.

```Ada
with Util.Beans.Objects.Iterators;
...
   Iter : Util.Beans.Objects.Iterators.Iterator
      := Util.Beans.Objects.Iterators.First (Object);
```

The iterator is used in conjunction with its `Has_Element` function
and either its `Next` or `Previous` procedure.  The current element
is obtained by using the `Element` function.  When the object being
iterated is a map, a key can be associated with the element and
is obtained by the `Key` function.

```Ada
while Util.Beans.Objects.Iterators.Has_Element (Iter) loop
   declare
      Item : Object := Util.Beans.Objects.Iterators.Element (Iter);
      Key  : String := Util.Beans.Objects.Iterators.Key (Iter);
   begin
      ...
      Util.Beans.Objects.Iterators.Next (Iter);
   end;
end loop;
```

With Ada 2022, the `Iterator` type supports the generalized iterator
interface (`Iterable` aspect) and can be used directly in a `for` loop:

```Ada
for Item of Util.Beans.Objects.Iterators.First (Object) loop
   ...  --  Item : Object
end loop;
```

The Ada 2012 style iterator object is provided by the child package
`Util.Beans.Objects.Iterators.Interfaces` with its `Iterate` function:

```Ada
for Item of Util.Beans.Objects.Iterators.Interfaces.Iterate (Object) loop
   ...  --  Item : Object
end loop;

```

## Object iterator interfaces
This child package provides the Ada 2012 style iterator object for the
`Util.Beans.Objects.Iterators.Iterator` type: the `Iterate` function
returns an iterator object that can be used in a `for ... of` loop:

```Ada
with Util.Beans.Objects.Iterators.Interfaces;
...
   for Item of Util.Beans.Objects.Iterators.Interfaces.Iterate (Object) loop
      ...  --  Item : Object
   end loop;
```

Since Ada 2022, the `Util.Beans.Objects.Iterators.Iterator` type also
supports the `Iterable` aspect and can be used directly in a `for` loop
(see `Util.Beans.Objects.Iterators`).

## Dot-path navigation
The `Util.Beans.Objects.Paths` package navigates an `Object` tree by using a
dot-separated path, similar to a simple JSONPath.  It works on any bean tree,
in particular on the object tree built by `Util.Serialize.IO.JSON`.

A path is made of segments separated by a dot (`.`).  Each segment is the name
of a property of a map/bean object.  When the current object is an array, a
segment made only of digits selects the array element, starting at 0:

```Ada
db.host            the "host" property of the "db" object
servers.0.name     the "name" property of the first "servers" element
a\.b.c             the "c" property of the "a.b" object ('\' escapes the dot)
```

Example:

```Ada
with Util.Serialize.IO.JSON;
with Util.Beans.Objects.Paths;
...
declare
   Root : Util.Beans.Objects.Object;
begin
   Util.Serialize.IO.JSON.Read ("config.json", Root);
   Put_Line (Util.Beans.Objects.Paths.Get_String (Root, "db.host",
                                                  "localhost"));
   Put_Line (Util.Beans.Objects.Paths.Get_Integer (Root, "db.port", 5432)'Image);
end;
```

When a segment is missing, or the current object does not have the expected
kind (a name on an array, an index on a map), the navigation stops and the
operations return the null object or the default value.  Only a final value
that exists but cannot be converted raises an exception: **Conversion_Error**
(a malformed number or boolean string raises **Constraint_Error**).

Note: in this package, `Get_Value (Root, Path)` and `Has_Value (Root, Path)`
hide the homonymous operations of `Util.Beans.Objects`.  Use the qualified name
`Util.Beans.Objects.Get_Value (Value, Name)` when the single name variant is
needed.

## Bean Interface
An Ada Bean is an object which implements the `Util.Beans.Basic.Readonly_Bean` or the
`Util.Beans.Basic.Bean` interface.  By implementing these interface, the object provides
a behavior that is close to the Java Beans: a getter and a setter operation are available.


