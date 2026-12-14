# Set a transition weight in a loaded MDP

Modifies one transition-level weight in the in-memory model. Use
[`get_info()`](http://relund.github.io/mdp/reference/get_info.md) to
inspect the transition ordering within an action, and use
[`save_mdp()`](http://relund.github.io/mdp/reference/save_mdp.md) if the
modified model should be written to binary files.

## Usage

``` r
set_transition_weight(mdp, weight, s_id, a_idx, transition_idx, weight_name)
```

## Arguments

- mdp:

  The MDP loaded using
  [`load_mdp()`](http://relund.github.io/mdp/reference/load_mdp.md) or
  created using
  [`memory_mdp_writer()`](http://relund.github.io/mdp/reference/memory_mdp_writer.md).

- weight:

  A finite numeric scalar with the new transition weight.

- s_id:

  Zero-based state index.

- a_idx:

  Zero-based action index within the state.

- transition_idx:

  Zero-based transition index within the action.

- weight_name:

  The name of a transition-level weight.

## Value

`NULL`, invisibly.
