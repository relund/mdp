# Calculate state probabilities under the current policy

Propagate an initial distribution forward through a finite-horizon,
single-level MDP using the current deterministic policy. Set the policy
with
[`set_policy()`](http://relund.github.io/mdp/reference/set_policy.md) or
an optimization routine first. Hierarchical and external processes are
not supported. Policy actions must be valid at every nonterminal state,
including unreachable states. The calculation does not modify the policy
or state weights.

## Usage

``` r
get_state_pr(mdp, initial_pr, s_id = NULL)
```

## Arguments

- mdp:

  A model loaded using
  [`load_mdp()`](http://relund.github.io/mdp/reference/load_mdp.md).

- initial_pr:

  A data frame with unique zero-based `s_id` values in founder stage
  `"0"` and finite, nonnegative probabilities in `pr`. Probabilities
  must sum to one within `1e-8`; they are not normalized. Omitted states
  start at zero.

- s_id:

  Optional unique zero-based state ids to return, in the supplied order.
  `NULL` returns all states in ascending id order. `integer(0)` returns
  an empty tibble after validation.

## Value

A tibble with columns `s_id`, `state_str`, `state_label`, and `pr`.

## Details

Probabilities are unconditional probabilities of reaching each state
from the initial distribution. For ordinary transitions to the next
stage, probabilities sum to one within each stage. For semi-MDPs these
are decision stage probabilities, not calendar-time occupancy
probabilities. Transitions that skip stages need not give a total of one
at every intermediate stage. Selected transition probabilities must sum
to one within `1e-5`.

Propagation uses a forward topological order and stops when every
requested state's probability is complete. All selected actions are
validated first. Terminal and unreachable states are included, with zero
for unreachable states.

## See also

[`set_policy()`](http://relund.github.io/mdp/reference/set_policy.md),
[`get_policy()`](http://relund.github.io/mdp/reference/get_policy.md),
[`get_steady_state_pr()`](http://relund.github.io/mdp/reference/get_steady_state_pr.md).

## Examples

``` r
w <- memory_mdp_writer(get_log = FALSE)
w$set_weights("Reward")
w$process()
w$stage()
w$state(label = "start")
w$action(weights = 0, id = c(0, 1), pr = c(0.7, 0.3), end = TRUE)
w$end_state()
w$end_stage()
w$stage()
w$state(label = "success", end = TRUE)
w$state(label = "failure", end = TRUE)
w$end_stage()
w$end_process()
mdp <- w$close_writer()

initial_id <- mdp$ptr$getStateIdsStages("0")
set_policy(mdp, data.frame(s_id = initial_id, a_idx = 0L))
initial_pr <- data.frame(s_id = initial_id, pr = 1)
get_state_pr(mdp, initial_pr)
#> # A tibble: 3 × 4
#>    s_id state_str state_label    pr
#>   <int> <chr>     <chr>       <dbl>
#> 1     0 1,0       success       0.7
#> 2     1 1,1       failure       0.3
#> 3     2 0,0       start         1  
terminal_ids <- mdp$ptr$getStateIdsStages("1")
get_state_pr(mdp, initial_pr, s_id = terminal_ids)
#> # A tibble: 2 × 4
#>    s_id state_str state_label    pr
#>   <int> <chr>     <chr>       <dbl>
#> 1     0 1,0       success       0.7
#> 2     1 1,1       failure       0.3
```
