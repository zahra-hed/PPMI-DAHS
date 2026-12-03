"""
mdp_lib.py

Reusable functions for building, training, and validating Markov Decision
Process (MDP) treatment-policy models from patient time-series data.

This module contains ONLY function/class definitions - no top-level
execution, no hardcoded file paths, and no reliance on global variables
inside functions (e.g. P_all is now passed explicitly everywhere it's used).

Import it like:

    import mdp_lib as mdp

    P = mdp.calculate_transition_probabilities(train_df)
    policies = mdp.run_mdp_models(P, reward_params=(0.02, 0.05))
"""

import random
import numpy as np
import pandas as pd
import mdptoolbox
from scipy import stats as _scipy_stats


# --------------------------------------------------------------------------
# Data preparation
# --------------------------------------------------------------------------

def load_ts_df(path):
    """
    Load and clean the time-series dataframe used for MDP modelling.

    Parameters
    ----------
    path : str
        Path to the ts_df_state_mapped.csv file.

    Returns
    -------
    pd.DataFrame
    """
    ts_df = pd.read_csv(path)
    ts_df = ts_df.iloc[:, 1:]

    ts_df['cluster'] = ts_df['cluster'].astype(float).fillna(-1).astype(int)
    ts_df['cluster_n'] = ts_df['cluster_n'].astype(float).fillna(-1).astype(int)

    # Restore NA where -1 was used as a placeholder
    ts_df['cluster'] = ts_df['cluster'].replace(-1, pd.NA)
    ts_df['cluster_n'] = ts_df['cluster_n'].replace(-1, pd.NA)

    return ts_df


def divide_CV(input_list, n_folds):
    """
    Split a list of patient IDs into n_folds roughly-equal, shuffled subsets.

    Parameters
    ----------
    input_list : iterable
        Collection of patient identifiers.
    n_folds : int
        Number of cross-validation folds.

    Returns
    -------
    list[list]
        A list of n_folds subsets (lists) of patient IDs.
    """
    data_list = list(input_list)
    random.shuffle(data_list)  # Randomize to avoid temporal/selection bias

    subset_size = len(data_list) // n_folds
    remainder = len(data_list) % n_folds

    subsets = []
    start_idx = 0
    # Ensures max fold size difference <= 1
    for i in range(n_folds):
        end_idx = start_idx + subset_size + (1 if i < remainder else 0)
        subsets.append(data_list[start_idx:end_idx])
        start_idx = end_idx

    return subsets


# --------------------------------------------------------------------------
# MDP construction
# --------------------------------------------------------------------------

def Reward(a, b, mode, num_states=4, num_actions=3):
    """
    Build a reward matrix R[action, state, next_state].

    Parameters
    ----------
    a, b : float
        Penalty weights for actions 1 and 2 respectively.
    mode : str
        "reward" -> reward for reaching state 0
        anything else -> penalty for reaching state 3
    """
    R = np.zeros((num_actions, num_states, num_states))

    if mode == "reward":
        R[:, :, 0] += 1
    else:
        R[:, :, 3] -= 1

    R[1, :, :] -= a
    R[2, :, :] -= b
    return R


def calculate_transition_probabilities(data, num_states=4, num_actions=3):
    """
    Estimate transition probabilities P[action, state, next_state] from data.
    """
    P = np.zeros((num_actions, num_states, num_states))

    for a in range(num_actions):
        for s in range(num_states):
            for s_ in range(num_states - 1):  # Last state is absorbing
                criteria = ((data['cluster'] == s) & (data['action'] == a))
                criteria_next = criteria & (data['cluster_n'] == s_)
                P[a, s, s_] = criteria_next.sum() / criteria.sum() if criteria.sum() > 0 else 0

            # Probability of staying in absorbing state
            P[a, s, num_states - 1] = 1 - sum(P[a, s, :num_states - 1])

    P = P / P.sum(axis=2, keepdims=True)
    
    return P


def run_mdp_models(P, reward_params):
    """
    Run policy-iteration MDP models for both reward-shaped and
    penalty-shaped reward matrices.

    Parameters
    ----------
    P : np.ndarray
        Transition probability matrix, shape (actions, states, states).
    reward_params : tuple(float, float)
        (a, b) penalty weights passed to Reward().

    Returns
    -------
    dict
        {"r": policy_for_reward_mode, "p": policy_for_penalty_mode}
    """
    a, b = reward_params
    R_r = Reward(a, b, "reward")
    R_p = Reward(a, b, "penalty")

    mdp_model_r = mdptoolbox.mdp.PolicyIteration(
        P,
        R_r,
        discount=0.99,
        max_iter=200
    )

    # mdp_model_p = mdptoolbox.mdp.PolicyIteration(
    #     P,
    #     R_p,
    #     discount=0.99,
    #     max_iter=200
    # )

    mdp_model_r.run()
    # mdp_model_p.run()

    return {
            "r": mdp_model_r.policy,
            # "p": mdp_model_p.policy
            }       

def fit_q_learning(data, reward_params, mode="reward", num_states=4, num_actions=3,
                    gamma=0.9, alpha_lr=0.1, n_epochs=200, seed=None,
                    tol=1e-3, patience=5, decay_lr=True, verbose=False, verbose_every=10):
    """
    Offline (batch) Q-learning trained on logged transitions, with
    convergence-based early stopping.

    Unlike the PolicyIteration models (which use the closed-form transition
    matrix P), this learns Q(s, a) directly from the observed
    (state, action, next_state) tuples in `data` via the standard
    off-policy Q-learning update, replayed for up to `n_epochs` passes over
    the same fixed batch of logged transitions:

        Q(s,a) <- Q(s,a) + alpha_t * [ r(s,a,s') + gamma * max_a' Q(s',a') - Q(s,a) ]

    This makes it "offline" / batch RL: it never interacts with the
    environment or draws new rollouts, it only reuses the same historical
    (s, a, s') tuples that calculate_transition_probabilities() would use.

    Learning-rate decay
    --------------------
    With a *fixed* step size, tabular Q-learning on stochastic transitions
    never truly settles -- each epoch keeps nudging Q by roughly
    `alpha_lr * (reward scale)`, so the max per-epoch change plateaus
    around that noise floor instead of shrinking to zero, and early
    stopping would never trigger. When `decay_lr=True` (default), the
    per-epoch step size is annealed as `alpha_lr / (1 + epoch)`, which is
    the standard Robbins-Monro schedule for stochastic approximation: it
    guarantees updates shrink over time so the Q-table can genuinely
    converge, while still taking full-size steps early on.

    Convergence check
    ------------------
    After each full epoch (one pass over all logged transitions), the
    largest absolute change in any Q(s,a) entry during that epoch is
    computed and compared *relative to the current Q scale*:

        delta     = max_{s,a} |Q_new(s,a) - Q_old(s,a)|
        Q_scale   = max(1.0, max_{s,a} |Q_new(s,a)|)
        rel_delta = delta / Q_scale

    Using a relative tolerance (rather than a fixed absolute one) matters
    here because Q-values can legitimately live on very different scales
    depending on gamma, reward magnitude, and how often the reward state
    is visited (e.g. with gamma=0.99 and a per-visit reward of 1, Q can
    sit anywhere from ~1 to ~100). A single fixed `tol` that works for one
    reward scale can be either far too loose or (more commonly) far too
    tight for another, causing early stopping to trigger too late -- or
    effectively never. If `rel_delta < tol` for `patience` consecutive
    epochs, training stops early: the Q-table has stabilized and further
    epochs would just reshuffle the same data without materially changing
    the policy. Requiring several consecutive quiet epochs (rather than
    just one) avoids stopping early on a single epoch that happened to
    touch few state-action pairs.

    Parameters
    ----------
    data : pd.DataFrame
        Must contain 'cluster', 'action', 'cluster_n' columns (logged
        patient transitions), matching the schema used elsewhere in this
        module.
    reward_params : tuple(float, float)
        (a, b) medication-cost penalty weights for actions 1 and 2,
        matching Reward().
    mode : str
        "reward" -> +1 reward for reaching state 0 (mirrors R_r)
        "penalty" -> -1 reward for reaching state 3 (mirrors R_p)
    num_states, num_actions : int
    gamma : float
        Discount factor.
    alpha_lr : float
        Initial Q-learning step size (learning rate). Named alpha_lr to
        avoid clashing with the medication penalty parameter `a`. If
        `decay_lr=True` this is the step size at epoch 0; it anneals
        thereafter.
    n_epochs : int
        Maximum number of passes over the shuffled batch of logged
        transitions. Training may stop earlier if convergence is detected.
    seed : int or None
        Optional seed for reproducible shuffling.
    tol : float
        Relative convergence tolerance: training stops once the largest
        per-epoch Q change, as a fraction of the current Q scale, drops
        below this value for `patience` consecutive epochs.
    patience : int
        Number of consecutive epochs below `tol` required to trigger
        early stopping.
    decay_lr : bool
        If True (default), anneal the step size each epoch so the
        Q-table can actually converge instead of oscillating around a
        noise floor. If False, uses a fixed `alpha_lr` throughout (faster
        early learning, but convergence checking is less meaningful since
        Q will keep jittering even near the optimum).
    verbose : bool
        If True, prints a one-line message when early stopping triggers
        (epoch reached and final relative delta).

    Returns
    -------
    dict with keys:
        "Q"          : np.ndarray, shape (num_states, num_actions) learned Q-table
        "policy"     : tuple, greedy policy per state (argmax_a Q[s, a]),
                       same shape/format as the PolicyIteration .policy output
        "n_epochs_run": int, number of epochs actually run before stopping
        "converged"  : bool, whether early stopping triggered (vs. hitting n_epochs)
        "deltas"     : list[float], relative max |Q change| recorded at the end of each epoch
    """
    a_pen, b_pen = reward_params
    rng = random.Random(seed)

    # Build the fixed batch of logged (s, a, s') tuples once
    valid = data.dropna(subset=['cluster', 'action', 'cluster_n'])
    transitions = list(zip(
        valid['cluster'].astype(int),
        valid['action'].astype(int),
        valid['cluster_n'].astype(int),
    ))

    Q = np.zeros((num_states, num_actions))

    if verbose:
        print(f"[fit_q_learning:{mode}] {len(transitions)} transitions, "
                f"gamma={gamma}, alpha_lr={alpha_lr}, tol={tol:.1e}, "
                f"patience={patience}, decay_lr={decay_lr}")

    if len(transitions) == 0:
        # No data to learn from; fall back to an all-zero Q-table /
        # arbitrary (action 0) policy, consistent with how the MDP
        # functions degrade gracefully (P defaults to 0 with no data).
        return {"Q": Q, "policy": tuple([0] * num_states),
                "n_epochs_run": 0, "converged": False, "deltas": []}

    def step_reward(a, s_next):
        r = 0.0
        if mode == "reward":
            r += 1.0 if s_next == 0 else 0.0
        else:
            r += -1.0 if s_next == num_states - 1 else 0.0
        if a == 1:
            r -= a_pen
        elif a == 2:
            r -= b_pen
        return r

    deltas = []
    quiet_streak = 0
    converged = False
    epoch_ran = 0

    for epoch in range(n_epochs):
        Q_before = Q.copy()

        step_size = alpha_lr / (1 + epoch * 0.2) if decay_lr else alpha_lr

        order = transitions[:]
        rng.shuffle(order)
        for s, a, s_next in order:
            r = step_reward(a, s_next)
            best_next = np.max(Q[s_next, :])
            td_target = r + gamma * best_next
            Q[s, a] += step_size * (td_target - Q[s, a])

        delta = float(np.max(np.abs(Q - Q_before)))
        # q_scale = max(1.0, float(np.max(np.abs(Q))))
        # rel_delta = abs_delta / q_scale
        deltas.append(delta)
        epoch_ran = epoch + 1

        if verbose and (epoch_ran == 1 or epoch_ran % verbose_every == 0):
            cur_policy = tuple(int(np.argmax(Q[s, :])) for s in range(num_states))
            print(f"[fit_q_learning:{mode}] epoch {epoch_ran:>4}/{n_epochs} "
                    f"step={step_size:.4f} delta={delta:.2e} "
                    f"quiet={quiet_streak}/{patience} policy={cur_policy}")

        if delta < tol:
            quiet_streak += 1
            if quiet_streak >= patience:
                converged = True
                if verbose:
                    print(f"[fit_q_learning:{mode}] converged after {epoch_ran} "
                          f"epochs (delta={delta:.2e} < tol={tol:.2e})")
                break
        else:
            quiet_streak = 0

    policy = tuple(int(np.argmax(Q[s, :])) for s in range(num_states))

    if verbose:
        status = "converged" if converged else "did NOT converge (hit n_epochs)"
        print(f"[fit_q_learning:{mode}] {status} after {epoch_ran} epochs, "
              f"final delta={deltas[-1]:.2e}, policy={policy}")
        print(f"[fit_q_learning:{mode}] Q-table:\n{np.round(Q, 4)}")

        sorted_q = np.sort(Q, axis=1)
        action_gaps = sorted_q[:, -1] - sorted_q[:, -2]
        print(f"[fit_q_learning:{mode}] Action gaps:\n{np.round(action_gaps, 4)}")

    return {"Q": Q, "policy": policy,
            "n_epochs_run": epoch_ran, "converged": converged, "deltas": deltas}

def run_q_learning_models(data, reward_params, num_states=4, num_actions=3,
                           gamma=0.99, alpha_lr=0.1, n_epochs=200, seed=None,
                           tol=1e-3, patience=5, decay_lr=True, verbose=False, verbose_every=10):
    """
    Convenience wrapper mirroring run_mdp_models(): fits offline Q-learning
    for both the "reward" and "penalty" objectives on the same logged data,
    and returns policies in the same {"r": ..., "p": ...} shape so it can
    be dropped into simulate_patient_traj / simulate_patient_traj_new_reward
    exactly like the PolicyIteration output.

    Also returns convergence diagnostics ("epochs_r"/"epochs_p" and
    "converged_r"/"converged_p") from fit_q_learning's early stopping, so
    you can confirm whether training stabilized or ran the full n_epochs.
    """
    fit_r = fit_q_learning(data, reward_params, mode="reward",
                            num_states=num_states, num_actions=num_actions,
                            gamma=gamma, alpha_lr=alpha_lr, n_epochs=n_epochs, seed=seed,
                            tol=tol, patience=patience, decay_lr=decay_lr, verbose=verbose)
    # fit_p = fit_q_learning(data, reward_params, mode="penalty",
                            # num_states=num_states, num_actions=num_actions,
                            # gamma=gamma, alpha_lr=alpha_lr, n_epochs=n_epochs, seed=seed,
                            # tol=tol, patience=patience, decay_lr=decay_lr, verbose=verbose)

    return {
        "r": fit_r["policy"],
        # "p": fit_p["policy"],
        "Q_r": fit_r["Q"],
        # "Q_p": fit_p["Q"],
        "epochs_r": fit_r["n_epochs_run"],
        # "epochs_p": fit_p["n_epochs_run"],
        "converged_r": fit_r["converged"],
        # "converged_p": fit_p["converged"],
    }


def grid_search_q_learning_hparams(data, reward_params, num_states=4, num_actions=3,
                                    alpha_lr_values=(0.05, 0.1, 0.2, 0.3),
                                    tol_values=(1e-2, 1e-3, 5e-4),
                                    gamma=0.9, n_epochs=200, patience=5, decay_lr=True,
                                    n_seeds=10, verbose=False):
    """
    Sweep Q-learning's alpha_lr (initial step size) and tol (convergence
    tolerance) on a grid, holding gamma/n_epochs/decay_lr/patience fixed,
    and report -- for each combination -- how fast it converges and how
    stable the resulting policy is across seeds.

    This turns hyperparameter selection into an evidence-based comparison
    instead of trial-and-error: for each (alpha_lr, tol) pair, it runs
    check_q_learning_seed_sensitivity (which itself refits from scratch
    under `n_seeds` different seeds) and summarizes:
      - mean epochs to convergence (lower = cheaper to train)
      - fraction of fits that converged before hitting n_epochs
      - mean per-state policy stability across seeds (higher = more
        reproducible policy, i.e. less sensitive to training noise)

    A good combination converges quickly, converges reliably (high
    convergence fraction), AND produces a stable policy (high mean
    stability) -- optimizing for convergence speed alone can trade away
    policy stability, so all three are reported together rather than
    picking a single "best" automatically.

    Parameters
    ----------
    data : pd.DataFrame
        Logged transitions to train on (e.g. the full ts_df).
    reward_params : tuple(float, float)
        (a, b) medication-cost penalty weights, as elsewhere.
    alpha_lr_values : sequence of float
        Initial learning rates to try.
    tol_values : sequence of float
        Convergence tolerances to try.
    gamma, n_epochs, patience, decay_lr : held fixed across the grid;
        see fit_q_learning for their meaning.
    n_seeds : int
        Number of seeds used per grid cell to assess stability (passed to
        check_q_learning_seed_sensitivity). Kept modest by default since
        this multiplies training cost by len(alpha_lr_values) *
        len(tol_values) * n_seeds * 2 (reward + penalty objectives).
    verbose : bool
        If True, prints a progress line as each grid cell finishes.

    Returns
    -------
    pd.DataFrame
        One row per (alpha_lr, tol) combination with columns:
        alpha_lr, tol, mean_epochs_r, mean_epochs_p, converged_frac_r,
        converged_frac_p, mean_stability_r, mean_stability_p.
        Sorted by (mean_stability_r + mean_stability_p) descending, then
        by total mean epochs ascending, so the most promising rows -- most
        stable, then cheapest -- appear first.
    """
    rows = []

    for alpha_lr in alpha_lr_values:
        for tol in tol_values:
            # Refit under n_seeds different seeds, reusing fit_q_learning
            # directly (rather than check_q_learning_seed_sensitivity) so
            # we can also collect epoch/convergence diagnostics per seed,
            # which check_q_learning_seed_sensitivity doesn't expose.
            epochs_r = []
            converged_r = []
            policies_r = []

            for sd in range(n_seeds):
                fit_r = fit_q_learning(data, reward_params, mode="reward",
                                        num_states=num_states, num_actions=num_actions,
                                        gamma=gamma, alpha_lr=alpha_lr, n_epochs=n_epochs,
                                        seed=sd, tol=tol, patience=patience, decay_lr=decay_lr)

                epochs_r.append(fit_r["n_epochs_run"])
                converged_r.append(fit_r["converged"])
                policies_r.append(fit_r["policy"])

            def mean_stability(policies):
                counts = {s: {a: 0 for a in range(num_actions)} for s in range(num_states)}
                for policy in policies:
                    for s, a in enumerate(policy):
                        counts[s][a] += 1
                n = len(policies)
                stabs = [max(counts[s].values()) / n for s in range(num_states)] if n > 0 else [0.0]
                return float(np.mean(stabs))

            row = {
                "alpha_lr": alpha_lr,
                "tol": tol,
                "mean_epochs_r": float(np.mean(epochs_r)),
                "converged_frac_r": float(np.mean(converged_r)),
                "mean_stability_r": mean_stability(policies_r),
            }
            rows.append(row)

            if verbose:
                print(f"alpha_lr={alpha_lr:<6} tol={tol:<8.0e} "
                      f"epochs(r)={row['mean_epochs_r']:.0f} "
                      f"converged(r)={row['converged_frac_r']:.2f} "
                      f"stability(r)={row['mean_stability_r']:.2f}")

    results_df = pd.DataFrame(rows)
    results_df["_total_stability"] = results_df["mean_stability_r"] 
    results_df["_total_epochs"] = results_df["mean_epochs_r"] 
    results_df = results_df.sort_values(
        by=["_total_stability", "_total_epochs"], ascending=[False, True]
    ).drop(columns=["_total_stability", "_total_epochs"]).reset_index(drop=True)

    return results_df


# --------------------------------------------------------------------------
# Simulation
# --------------------------------------------------------------------------

def simulate_patient_traj(pat_data, policies, P_all, tests, num_states=4, num_actions=3,
                           q_policies=None):
    """
    Simulate a single patient's trajectory under several policies
    ("policy_iteration (PI)", "const", "random", "real", "qlearning") and accumulate
    simple +1/-1 rewards plus LEDD dosage totals.

    Parameters
    ----------
    pat_data : pd.DataFrame
        Rows for a single patient, in chronological order.
    policies : dict
        Output of run_mdp_models (keys "r" and "p"). Used for the
        "policy_iteration (PI)" test.
    P_all : np.ndarray
        Transition probability matrix used to sample synthetic transitions.
    tests : list[str]
        Which policy types to simulate, e.g.
        ["policy_iteration (PI)", "const", "random", "real", "qlearning"].
    q_policies : dict or None
        Output of run_q_learning_models (keys "r" and "p"). Required if
        "qlearning" is included in `tests`.
    """
    pat_data_len = len(pat_data)

    initial_action = pat_data['action'].iloc[0]
    init_ledd = pat_data['LEDD'].iloc[0]

    rewards = {
        "PI": [0, 0],
        "const": [0, 0],
        "random": [0, 0],
        "real": [0, 0],
        "qlearning": [0, 0],
    }

    sum_ledd = {
        "PI": [init_ledd, init_ledd],
        "const": [init_ledd, init_ledd],
        "random": [init_ledd, init_ledd],
        "qlearning": [init_ledd, init_ledd],
        "real": [0, 0]
    }

    sum_ledd["real"][0] = pat_data["LEDD"].sum()
    # sum_ledd["real"][1] = pat_data["LEDD"].sum()

    sum_ledd["const"][0] = init_ledd * pat_data_len
    # sum_ledd["const"][1] = init_ledd * pat_data_len

    current_ledd = {
        "PI": [init_ledd, init_ledd],
        "const": [init_ledd, init_ledd],
        "random": [init_ledd, init_ledd],        
        "qlearning": [init_ledd, init_ledd],
    }

    state = [int(pat_data['cluster'].iloc[0]), int(pat_data['cluster'].iloc[0])]
    

    for t in tests:
        if state[0] == 0:
            rewards[t][0] += 1
        # elif state[1] == 3:
        #     rewards[t][1] -= 1 

        for i in range(pat_data_len - 1):

            actions = {
                "PI": [policies['r'][int(state[0])],
                #  policies['p'][int(state[1])]
                 ],
                "const": [initial_action, initial_action],
                "real": [pat_data['action'].iloc[i], pat_data['action'].iloc[i]],
                "random": [random.choice(range(num_actions)), random.choice(range(num_actions))],
            }

            if q_policies is not None:
                actions["qlearning"] = [q_policies['r'][int(state[0])],
                #  q_policies['p'][int(state[1])]
                 ]

            for k in range(1):
                if actions[t][k] == 0:
                    if t != 'real' and t != 'const':
                        current_ledd[t][k] -= 28                                            

                elif actions[t][k] == 1:
                    rewards[t][k] -= 0.02
                    if t != 'real' and t != 'const':
                        current_ledd[t][k] += 35
                    
                elif actions[t][k] == 2:
                    rewards[t][k] -= 0.05
                    if t != 'real' and t != 'const':
                        current_ledd[t][k] += 183
                
                if t != 'real' and t != 'const':
                    sum_ledd[t][k] += current_ledd[t][k]
                        

            if t != 'real':
                state = [
                    random.choices(range(num_states), weights=P_all[int(actions[t][0]), int(state[0]), :])[0],
                    # random.choices(range(num_states), weights=P_all[int(actions[t][1]), int(state[1]), :])[0]
                ]
            else:
                state = [
                    pat_data['cluster_n'].iloc[i],
                    # pat_data['cluster_n'].iloc[i]
                ]

            if state[0] == 0:
                rewards[t][0] += 1
            # if state[1] == 3:
            #     rewards[t][1] -= 1

    return [rewards, sum_ledd]


def simulate_patient_traj_new_reward(pat_data, policies, P_all, tests, num_states=4, num_actions=3,
                                      q_policies=None):
    """
    Alternative simulation using graduated state values, a delta-reward
    term, medication penalties, and a "good doctor" penalty waiver when a
    patient improves out of a bad state.

    q_policies : dict or None
        Output of run_q_learning_models (keys "r" and "p"). Required if
        "qlearning" is included in `tests`.
    """
    rewards = {
        "PI": [0.0, 0.0],
        "const": [0.0, 0.0],
        "random": [0.0, 0.0],
        "real": [0.0, 0.0],
        "qlearning": [0.0, 0.0],
    }

    pat_data_len = len(pat_data)

    state_vals = {0: 1.0, 1: 0.5, 2: -0.5, 3: -1.0}
    alpha = 0.02
    beta = 0.05

    for t in tests:
        # Re-initialize starting state for EVERY policy test
        state = [int(pat_data['cluster'].iloc[0]), int(pat_data['cluster'].iloc[0])]

        for i in range(pat_data_len - 1):

            actions = {
                "PI": [policies['r'][state[0]], policies['p'][state[1]]],
                "const": [0, 0],
                "real": [pat_data['action'].iloc[i], pat_data['action'].iloc[i]],
                "random": [random.choice(range(num_actions)), random.choice(range(num_actions))],
            }
            if q_policies is not None:
                actions["qlearning"] = [q_policies['r'][state[0]], q_policies['p'][state[1]]]

            next_state = [
                random.choices(range(num_states), weights=P_all[int(actions[t][0]), int(state[0]), :])[0],
                random.choices(range(num_states), weights=P_all[int(actions[t][1]), int(state[1]), :])[0]
            ]

            for k in range(2):
                s_current = state[k]
                s_next = next_state[k]
                a = actions[t][k]

                val_current = state_vals[s_current]
                val_next = state_vals[s_next]

                base_reward = val_next
                delta_reward = val_next - val_current

                penalty = 0.0
                if a == 1:
                    penalty = alpha
                elif a == 2:
                    penalty = beta

                # "Good Doctor" rule: waive penalty if patient improved out
                # of a bad state (2 or 3)
                if s_current in [2, 3] and delta_reward > 0:
                    penalty = 0.0

                step_reward = base_reward + delta_reward - penalty
                rewards[t][k] += step_reward

            state = next_state

    return rewards


# --------------------------------------------------------------------------
# Cross-validation
# --------------------------------------------------------------------------

def validate_model(ts_df, subsets, P_all, num_states, num_actions, n_folds, reward_params, tests,
                    q_kwargs=None):
    """
    Run a single pass of k-fold cross-validation: train an MDP (and,
    if "qlearning" is in `tests`, an offline Q-learning model) on each
    training fold, then simulate held-out patients under each policy type.

    Note: P_all (the population-level transition matrix used for
    *simulation*) is now an explicit parameter rather than a global.

    Parameters
    ----------
    q_kwargs : dict or None
        Extra keyword arguments forwarded to run_q_learning_models
        (e.g. {"gamma": 0.99, "alpha_lr": 0.1, "n_epochs": 200}).
        Ignored if "qlearning" is not in `tests`.
    """
    q_kwargs = q_kwargs or {}
    use_q = "qlearning" in tests

    run_rewards = {t: [[], []] for t in tests}
    run_ledd = {t: [[], []] for t in tests}

    iter_r = []
    iter_p = []

    for i in range(n_folds):
        all_pats_rewards = {t: [[], []] for t in tests}
        all_pats_ledd = {t: [[], []] for t in tests}

        valid_idx = subsets[i]
        train_idx = []

        for j in range(n_folds):
            if i != j:
                train_idx += subsets[j]

        valid = ts_df[ts_df['PATNO'].isin(valid_idx)]
        train = ts_df[ts_df['PATNO'].isin(train_idx)]

        P_t = calculate_transition_probabilities(train, num_states, num_actions)

        policies = run_mdp_models(P_t, reward_params)

        q_policies = None
        if use_q:
            q_policies = run_q_learning_models(
                train, reward_params, num_states=num_states, num_actions=num_actions, **q_kwargs)

        for pat in valid_idx:
            pat_data = valid[valid['PATNO'] == pat]

            if pat_data.empty:
                continue

            patient_rewards, patient_ledd = simulate_patient_traj(
                pat_data, policies, P_all, tests, num_states, num_actions,
                q_policies=q_policies)

            for t in tests:
                for k in range(1):
                    all_pats_rewards[t][k].append(patient_rewards[t][k] / len(pat_data))
                    all_pats_ledd[t][k].append(patient_ledd[t][k] / len(pat_data))            

        for t in tests:
            for k in range(1):
                run_rewards[t][k].append(np.mean(all_pats_rewards[t][k]))
                run_ledd[t][k].append(np.mean(all_pats_ledd[t][k]))
    
    return [run_rewards, run_ledd]


def run_multiple_validations(ts_df, P_all, num_states, num_actions, n_folds, n_runs, reward_params, tests,
                              q_kwargs=None):
    """
    Repeat k-fold cross-validation n_runs times (with fresh random folds
    each time) and aggregate the per-run mean reward/LEDD outcomes.

    q_kwargs : dict or None
        Extra keyword arguments forwarded to run_q_learning_models when
        "qlearning" is included in `tests`.
    """
    patients = set(ts_df.iloc[:, 0])
    patient_list = list(patients)

    all_runs_rewards = {t: {"reward": [], "penalty": []} for t in tests}
    all_runs_ledd = {t: {"reward": [], "penalty": []} for t in tests}

    for run in range(n_runs):
        subsets = divide_CV(patient_list, n_folds)

        run_rewards, run_ledd = validate_model(
            ts_df, subsets, P_all, num_states, num_actions, n_folds, reward_params, tests,
            q_kwargs=q_kwargs)

        # for metric in ["reward", "penalty"]:
        #     idx = 0 if metric == "reward" else 1

        idx = 0
        for policy in tests:
            mean_run_reward = np.mean(run_rewards[policy][idx])
            all_runs_rewards[policy]['reward'].append(mean_run_reward)

            mean_run_ledd = np.mean(run_ledd[policy][idx])
            all_runs_ledd[policy]['reward'].append(mean_run_ledd)

    return [all_runs_rewards, all_runs_ledd]


# --------------------------------------------------------------------------
# Reporting / plotting
# --------------------------------------------------------------------------

def analyze_results(all_runs_rewards, all_runs_ledd, n_runs):
    """
    Print aggregated summary statistics (mean, std, min, max, 95% CI) and
    policy rankings across multiple validation runs, for both MDP rewards
    and LEDD outcomes.
    """
    print(f"\n{'=' * 80}")
    print(f"AGGREGATED RESULTS ACROSS {n_runs} RUNS")
    print(f"{'=' * 80}\n")

    datasets = {
        "MDP REWARDS": all_runs_rewards,
        "LEDD OUTCOMES": all_runs_ledd
    }

    for data_name, data_dict in datasets.items():
        print(f"\n{data_name}")
        print("=" * 80)

        # for metric in ["reward", "penalty"]:
        #     print(f"\n{metric.upper()}")
        print("-" * 80)
        print(f"{'Policy':<15} {'Mean':<12} {'Std':<12} {'Min':<12} {'Max':<12} {'95% CI'}")
        print("-" * 80)

        for policy in data_dict.keys():
            values = data_dict[policy]['reward']
            mean_val = np.mean(values)
            std_val = np.std(values)
            min_val = np.min(values)
            max_val = np.max(values)
            ci_95 = 1.96 * std_val / np.sqrt(n_runs)

            print(f"{policy:<15} {mean_val:.4f}     {std_val:.4f}     "
                    f"{min_val:.4f}     {max_val:.4f}     "
                    f"[{mean_val - ci_95:.4f}, {mean_val + ci_95:.4f}]")
    print("\n")

    print("=" * 80)

    print("\nPOLICY RANKINGS:")
    print("-" * 80)
    print(f"{'Rank':<5} | {'MDP Reward (Higher is Better)':<30} | {'LEDD Reward (Lower is Better)':<30}")
    print("-" * 80)

    policies = list(all_runs_rewards.keys())

    mean_mdp = [(p, np.mean(all_runs_rewards[p]["reward"]), np.std(all_runs_rewards[p]["reward"])) for p in policies]
    mean_ledd = [(p, np.mean(all_runs_ledd[p]["reward"]), np.std(all_runs_ledd[p]["reward"])) for p in policies]

    mean_mdp.sort(key=lambda x: x[1], reverse=True)
    mean_ledd.sort(key=lambda x: x[1], reverse=False)

    for i in range(len(policies)):
        p_mdp, m_mdp, s_mdp = mean_mdp[i]
        p_ledd, m_ledd, s_ledd = mean_ledd[i]

        mdp_str = f"{p_mdp:<10} ({m_mdp:7.4f} +/- {s_mdp:.4f})"
        ledd_str = f"{p_ledd:<10} ({m_ledd:7.4f} +/- {s_ledd:.4f})"

        print(f"{i + 1:<5} | {mdp_str:<30} | {ledd_str:<30}")

def plot_results_across_runs(all_runs_rewards, all_runs_ledd, n_runs):
    """
    Create box plots and run-to-run line plots comparing policies across
    validation runs, for both MDP rewards and LEDD outcomes.

    Requires matplotlib; imported lazily so mdp_lib itself has no hard
    dependency on a display backend.
    """
    import matplotlib.pyplot as plt

    policies = list(all_runs_rewards.keys())

    fig, axes = plt.subplots(1, 2, figsize=(14, 5))

    reward_data = [all_runs_rewards[p]["reward"] for p in policies]
    axes[0].boxplot(reward_data, tick_labels=policies)
    axes[0].set_title(f'MDP Reward Across {n_runs} Runs')
    axes[0].set_ylabel('Mean Reward')
    axes[0].grid(True, alpha=0.3)

    # penalty_data = [all_runs_rewards[p]["penalty"] for p in policies]
    # axes[0, 1].boxplot(penalty_data, tick_labels=policies)
    # axes[0, 1].set_title(f'MDP Penalty Across {n_runs} Runs')
    # axes[0, 1].set_ylabel('Mean Penalty')
    # axes[0, 1].grid(True, alpha=0.3)

    ledd_reward_data = [all_runs_ledd[p]["reward"] for p in policies]
    axes[1].boxplot(ledd_reward_data, tick_labels=policies)
    axes[1].set_title(f'LEDD Reward Across {n_runs} Runs')
    axes[1].set_ylabel('Mean LEDD Reward')
    axes[1].grid(True, alpha=0.3)

    # ledd_penalty_data = [all_runs_ledd[p]["penalty"] for p in policies]
    # axes[1, 1].boxplot(ledd_penalty_data, tick_labels=policies)
    # axes[1, 1].set_title(f'LEDD Penalty Across {n_runs} Runs')
    # axes[1, 1].set_ylabel('Mean LEDD Penalty')
    # axes[1, 1].grid(True, alpha=0.3)

    plt.tight_layout()
    plt.show()

    fig, axes = plt.subplots(1, 2, figsize=(15, 6))

    for policy in policies:
        rewards = all_runs_rewards[policy]["reward"]
        axes[0].plot(range(1, n_runs + 1), rewards, marker='o', label=policy, linewidth=2)

    axes[0].set_xlabel('Run Number')
    axes[0].set_ylabel('Mean Reward')
    axes[0].set_title('Run-to-Run Variation in MDP Reward')
    axes[0].legend(loc='best')
    axes[0].grid(True, alpha=0.3)

    for policy in policies:
        ledd_rewards = all_runs_ledd[policy]["reward"]
        axes[1].plot(range(1, n_runs + 1), ledd_rewards, marker='o', label=policy, linewidth=2)

    axes[1].set_xlabel('Run Number')
    axes[1].set_ylabel('Mean LEDD Reward')
    axes[1].set_title('Run-to-Run Variation in LEDD Reward')
    axes[1].legend(loc='best')
    axes[1].grid(True, alpha=0.3)

    plt.tight_layout()
    plt.show()