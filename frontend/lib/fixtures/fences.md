# Fences

You hold the code fences of CommonMark 0.31.2, 4.5. A `##` line named Not a
part sits in a fence. Every other one is a part of a valid role.

## Task

A longer fence holds a shorter one.

````markdown
# Not a title

```markdown
## Not a part
```

## Not a part
````

A tilde fence holds a backtick one.

~~~markdown
# Not a title

```
## Not a part
~~~

The info string of a backtick fence holds no backtick, so this opens nothing.

``` a`b

## Where to look

The info string of a tilde fence may hold backticks.

~~~ `a` ```
## Not a part
~~~

A longer run closes.

```
## Not a part
`````

## Example

<example>
In, out.
</example>

A run with an info string closes nothing.

```
## Not a part
``` nix
## Not a part
```

Four spaces open no fence.

    ```

## Steps

Four spaces close no fence.

```
## Not a part
    ```
## Not a part
```

## Output

`DONE`.
