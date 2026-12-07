# Record Functions

A record function is a function that takes a "record" of parameters for its argument.
The type of each parameter is positive rather than negative and may be polymorphic.
Each parameter may also have a default value.
However, the function itself is monomorphic in the sense that its type cannot share type variables with the types of its parameters.

Here's an example of a record function declaration:

```pinafore decl
rf {
    p: Text;
    q: Integer = 3;
    m: a -> Maybe a;
} = (m p,m q);
```

You can also specify its type:

```pinafore decl-cont
rf {
    p: Text;
    q: Integer = 3;
    m: a -> Maybe a;
} : Maybe Text *: Maybe Integer = (m p,m q);
```

And this is how it would be used:

```pinafore
rf {
    p = "text";
    m = Just;
}
```

An omitted parameter uses its declared default. Omitting the braces means the same as writing `rf {}`, so each required parameter must still be supplied.

A member name such as `p` is shorthand for `p = p`. A wildcard `*` supplies the remaining required parameters from scope. This call takes `p` and `m` from scope and uses the declared default for `q`:

```pinafore nocheck
let {
    p = "text";
    m = Just;
} rf {*}
```
