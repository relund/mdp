# Set an action weight in a loaded MDP

Modifies one action-level weight in the in-memory model. Use
[`save_mdp()`](http://relund.github.io/mdp/reference/save_mdp.md) if the
modified model should be written to binary files.

## Usage

``` r
set_action_weight(mdp, weight, s_id, a_idx, weight_name)
```

## Arguments

- mdp:

  The MDP loaded using
  [`load_mdp()`](http://relund.github.io/mdp/reference/load_mdp.md) or
  created using
  [`memory_mdp_writer()`](http://relund.github.io/mdp/reference/memory_mdp_writer.md).

- weight:

  A finite numeric scalar with the new action weight.

- s_id:

  Zero-based state index.

- a_idx:

  Zero-based action index within the state.

- weight_name:

  The name of an action-level weight.

## Value

`NULL`, invisibly.
