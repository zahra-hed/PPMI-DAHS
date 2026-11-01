"""
mdp_eval_ext.py

Extension functions for mdp_lib.py implementing a clinically-oriented
evaluation of treatment policies, on top of (not replacing) the existing
reward/LEDD-based validation pipeline.

Design
------
- Policy iteration is trained on the ORIGINAL +1/-1 reward,
  via mdp_lib.calculate_transition_probabilities + mdp_lib.run_mdp_models
  (unchanged -- no new code needed for this half).
- Offline Q-learning ("qlearning") is trained on the NEW graduated-state
  reward (the same state_vals / delta-reward / medication-penalty /
  "good doctor" waiver logic used in mdp_lib.simulate_patient_traj_new_reward),
  via the new fit_q_learning_new_reward() / run_q_learning_models_new_reward()
  functions below.
- Both policies (plus const/random/real baselines) are then simulated on
  held-out patients and scored on the clinical metrics requested:

    1.1 Favorable-state (FS) occupancy               (higher better)
    1.2 Deteriorating-state (DS) occupancy            (lower better)
    2.  Episode success rate (>= X% time in FS)
    3.  Final-state distribution
    4.1 State-transition improvement rate
    4.2 State-transition deterioration rate
    5.  Patient-level improvement (delta vs. baseline policy, e.g. "real")

State ordering convention (best -> worst), matching state_vals in
mdp_lib.simulate_patient_traj_new_reward:
    state 0 = FS  (Favorable State)       value = +1.0
    state 1 = MS  (Mild/Moderate State)   value = +0.5
    state 2 = WS  (Worsening State)       value = -0.5
    state 3 = DS  (Deteriorating State)   value = -1.0
i.e. FS > MS > WS > DS, so a transition s -> s' is an "improvement" iff
state_vals[s'] > state_vals[s], "deterioration" iff state_vals[s'] < state_vals[s],
and "stable" iff equal.

Import alongside mdp_lib:

    import mdp_lib as mdp
    import mdp_eval_ext as ev

    clinical = ev.run_clinical_validation(ts_df, P_all, NUM_STATES, NUM_ACTIONS,
                                           N_FOLDS, N_RUNS, REWARD_PARAMS, TESTS,
                                           q_kwargs=Q_KWARGS)
    ev.print_clinical_report(clinical)
    ev.plot_clinical_results(clinical)
"""

import random
import numpy as np
import pandas as pd

import mdp_lib as mdp


# --------------------------------------------------------------------------
# State-value convention shared with mdp_lib.simulate_patient_traj_new_reward
# --------------------------------------------------------------------------

STATE_VALS = {0: 1.0, 1: -0.25, 2: -0.4, 3: -1.0}
FS_STATE = 0
DS_STATE = 3


# --------------------------------------------------------------------------
# Q-learning trained on the NEW graduated reward
# --------------------------------------------------------------------------

def _new_reward_step(s_current, s_next, action, alpha, beta):
    """
    Single-step reward under the graduated-state scheme, mirroring
    mdp_lib.simulate_patient_traj_new_reward exactly:

        base_reward  = value(s_next)
        delta_reward = value(s_next) - value(s_current)
        penalty      = alpha if action==1, beta if action==2, else 0
                       (waived if s_current in {WS, DS} and delta_reward > 0
                        -- the "good doctor" rule)
        step_reward  = base_reward + delta_reward - penalty
    """
    val_current = STATE_VALS[s_current]
    val_next = STATE_VALS[s_next]

    base_reward = val_next
    delta_reward = val_next - val_current

    penalty = 0.0
    if action == 1:
        penalty = alpha
    elif action == 2:
        penalty = beta

    if s_current in (2, 3) and delta_reward > 0:
        penalty = 0.0

    return base_reward + delta_reward - penalty


def fit_q_learning_new_reward(data, reward_params, num_states=4, num_actions=3,
                               gamma=0.99, alpha_lr=0.1, n_epochs=200, seed=None,
                               tol=1e-3, patience=5, decay_lr=True, verbose=False):
    """
    Offline (batch) Q-learning trained on logged transitions, using the
    graduated-state ("new") reward function instead of the +1/-1 scheme
    used by mdp_lib.fit_q_learning.

    Structurally identical to mdp_lib.fit_q_learning (same Robbins-Monro
    step-size decay, same relative-tolerance early stopping with
    patience), differing only in the per-transition reward computation,
    which now uses _new_reward_step (state value + delta + medication
    penalty + "good doctor" waiver) instead of the simple +1/-1 target.

    There is no "reward" vs. "penalty" mode split here (unlike
    mdp_lib.fit_q_learning): the graduated reward already encodes both
    "reach FS" and "avoid DS" in one scalar via state_vals, so a single
    Q-table/policy is learned. Downstream code can still route this
    single policy into both the "r" and "p" slots expected by
    simulate_patient_traj_new_reward if a single unified policy is
    desired -- see run_q_learning_models_new_reward below, which does
    exactly that while keeping the {"r": ..., "p": ...} interface
    consistent with mdp_lib.run_q_learning_models.

    Parameters
    ----------
    data : pd.DataFrame
        Must contain 'cluster', 'action', 'cluster_n' columns.
    reward_params : tuple(float, float)
        (alpha, beta) medication-cost penalty weights for actions 1 and 2.
    num_states, num_actions : int
    gamma, alpha_lr, n_epochs, seed, tol, patience, decay_lr, verbose :
        see mdp_lib.fit_q_learning -- identical semantics.

    Returns
    -------
    dict with keys "Q", "policy", "n_epochs_run", "converged", "deltas"
    -- same shape as mdp_lib.fit_q_learning's return value.
    """
    alpha_pen, beta_pen = reward_params
    rng = random.Random(seed)

    valid = data.dropna(subset=['cluster', 'action', 'cluster_n'])
    transitions = list(zip(
        valid['cluster'].astype(int),
        valid['action'].astype(int),
        valid['cluster_n'].astype(int),
    ))

    Q = np.zeros((num_states, num_actions))

    if len(transitions) == 0:
        return {"Q": Q, "policy": tuple([0] * num_states),
                "n_epochs_run": 0, "converged": False, "deltas": []}

    deltas = []
    quiet_streak = 0
    converged = False
    epoch_ran = 0

    for epoch in range(n_epochs):
        Q_before = Q.copy()
        step_size = alpha_lr / (1.0 + epoch) if decay_lr else alpha_lr

        order = transitions[:]
        rng.shuffle(order)
        for s, a, s_next in order:
            r = _new_reward_step(s, s_next, a, alpha_pen, beta_pen)
            best_next = np.max(Q[s_next, :])
            td_target = r + gamma * best_next
            Q[s, a] += step_size * (td_target - Q[s, a])

        abs_delta = float(np.max(np.abs(Q - Q_before)))
        q_scale = max(1.0, float(np.max(np.abs(Q))))
        rel_delta = abs_delta / q_scale
        deltas.append(rel_delta)
        epoch_ran = epoch + 1

        if rel_delta < tol:
            quiet_streak += 1
            if quiet_streak >= patience:
                converged = True
                if verbose:
                    print(f"[fit_q_learning_new_reward] converged after {epoch_ran} "
                          f"epochs (rel_delta={rel_delta:.2e} < tol={tol:.2e})")
                break
        else:
            quiet_streak = 0

    policy = tuple(int(np.argmax(Q[s, :])) for s in range(num_states))

    return {"Q": Q, "policy": policy,
            "n_epochs_run": epoch_ran, "converged": converged, "deltas": deltas}


def run_q_learning_models_new_reward(data, reward_params, num_states=4, num_actions=3,
                                      gamma=0.99, alpha_lr=0.1, n_epochs=200, seed=None,
                                      tol=1e-3, patience=5, decay_lr=True, verbose=False):
    """
    Wrapper mirroring mdp_lib.run_q_learning_models's {"r": ..., "p": ...}
    interface, but fitting a SINGLE Q-learning policy on the graduated
    ("new") reward and using it for both slots. This keeps
    simulate_patient_traj_new_reward's `q_policies['r'][state[0]]` /
    `q_policies['p'][state[1]]` indexing working unchanged, while
    reflecting that the new reward already balances "reach FS" and
    "avoid DS" in a single objective (there is no separate reward-shaped
    vs. penalty-shaped variant to learn, unlike the +1/-1 scheme).
    """
    fit = fit_q_learning_new_reward(
        data, reward_params, num_states=num_states, num_actions=num_actions,
        gamma=gamma, alpha_lr=alpha_lr, n_epochs=n_epochs, seed=seed,
        tol=tol, patience=patience, decay_lr=decay_lr, verbose=verbose)

    return {
        "r": fit["policy"],
        "p": fit["policy"],
        "Q": fit["Q"],
        "epochs": fit["n_epochs_run"],
        "converged": fit["converged"],
    }


# --------------------------------------------------------------------------
# Trajectory simulation (records full state sequences, not just totals)
# --------------------------------------------------------------------------

def simulate_patient_trajectory_states(pat_data, mdp_policies, q_policies, P_all,
                                        tests, num_states=4, num_actions=3):
    """
    Simulate ONE patient's state trajectory under each policy in `tests`,
    returning the full sequence of visited states (not just an
    accumulated scalar reward). This is what the clinical metrics below
    need: occupancy, success rate, final-state distribution, and
    transition-level improvement/deterioration all require the actual
    path through state space, not merely a running total.

    Policy routing
    --------------
    - "policy_iteration": uses mdp_policies (output of mdp.run_mdp_models, trained
      on the ORIGINAL +1/-1 reward), specifically the "r" (reward-shaped)
      policy -- i.e. the policy optimized to maximize time in FS, which is
      the natural comparator for the FS-occupancy-centric metrics here.
      (Swap to "p" if you want the penalty-shaped MDP policy instead.)
    - "qlearning": uses q_policies (output of
      run_q_learning_models_new_reward, trained on the NEW graduated
      reward).
    - "const": repeats the patient's first observed action forever.
    - "random": samples a uniformly random action at each step.
    - "real": replays the patient's actually-observed state sequence
      directly (no synthetic sampling), since the point of "real" is to
      characterize the observed standard-of-care trajectory.

    Only ONE trajectory per patient per policy is produced (unlike
    simulate_patient_traj_new_reward's paired [reward-slot, penalty-slot]
    structure), since these clinical metrics are about the resulting
    trajectory as a whole rather than two separately-scored objectives.

    Returns
    -------
    dict[str, list[int]]
        {policy_name: [s_0, s_1, ..., s_{T-1}]} -- the simulated (or
        observed, for "real") state sequence for this patient under each
        requested policy.
    """
    pat_data_len = len(pat_data)
    s0 = int(pat_data['cluster'].iloc[0])
    initial_action = int(pat_data['action'].iloc[0])

    trajectories = {}

    for t in tests:
        if t == "real":
            # Replay the logged trajectory directly.
            states = [s0] + [int(x) for x in pat_data['cluster_n'].iloc[:pat_data_len - 1]]
            trajectories[t] = states
            continue

        states = [s0]
        state = s0
        for i in range(pat_data_len - 1):
            if t == "policy_iteration":
                action = mdp_policies['r'][state]
            elif t == "qlearning":
                action = q_policies['r'][state]
            elif t == "const":
                action = initial_action
            elif t == "random":
                action = random.choice(range(num_actions))
            else:
                raise ValueError(f"Unknown test policy: {t}")

            next_state = random.choices(
                range(num_states), weights=P_all[int(action), int(state), :]
            )[0]
            states.append(next_state)
            state = next_state

        trajectories[t] = states

    return trajectories


# --------------------------------------------------------------------------
# Per-patient clinical metrics from a trajectory
# --------------------------------------------------------------------------

def _transition_labels(states):
    """
    Classify each consecutive transition in `states` as 'improve',
    'deteriorate', or 'stable', using STATE_VALS ordering
    (FS > MS > WS > DS).

    Returns list[str] of length len(states) - 1.
    """
    labels = []
    for s, s_next in zip(states[:-1], states[1:]):
        v, v_next = STATE_VALS[s], STATE_VALS[s_next]
        if v_next > v:
            labels.append("improve")
        elif v_next < v:
            labels.append("deteriorate")
        else:
            labels.append("stable")
    return labels


def compute_patient_metrics(states, success_threshold=0.5, fs_state=FS_STATE, ds_state=DS_STATE):
    """
    Compute the per-patient clinical metrics for ONE simulated/observed
    state trajectory.

    Parameters
    ----------
    states : list[int]
        Sequence of visited states, length T.
    success_threshold : float
        "X%" in the episode-success criterion: a patient counts as a
        success if FS occupancy >= success_threshold (default 0.5, i.e.
        >= 50% of time steps spent in FS). Adjust to taste.
    fs_state, ds_state : int
        Which integer states count as "favorable" and "deteriorating".

    Returns
    -------
    dict with keys:
        "fs_occupancy"      : float, fraction of time steps in FS
        "ds_occupancy"      : float, fraction of time steps in DS
        "success"           : bool, whether fs_occupancy >= success_threshold
        "final_state"       : int, last state in the trajectory
        "improve_rate"      : float, fraction of transitions that improve
        "deteriorate_rate"  : float, fraction of transitions that deteriorate
        "stable_rate"       : float, fraction of transitions that are stable
        "n_steps"           : int, T (number of time steps / states)
        "n_transitions"     : int, T - 1
    """
    T = len(states)
    states_arr = np.asarray(states)

    fs_occupancy = float(np.mean(states_arr == fs_state)) if T > 0 else np.nan
    ds_occupancy = float(np.mean(states_arr == ds_state)) if T > 0 else np.nan
    success = bool(fs_occupancy >= success_threshold) if T > 0 else False
    final_state = int(states_arr[-1]) if T > 0 else None

    if T > 1:
        labels = _transition_labels(states)
        n_trans = len(labels)
        improve_rate = labels.count("improve") / n_trans
        deteriorate_rate = labels.count("deteriorate") / n_trans
        stable_rate = labels.count("stable") / n_trans
    else:
        n_trans = 0
        improve_rate = deteriorate_rate = stable_rate = np.nan

    return {
        "fs_occupancy": fs_occupancy,
        "ds_occupancy": ds_occupancy,
        "success": success,
        "final_state": final_state,
        "improve_rate": improve_rate,
        "deteriorate_rate": deteriorate_rate,
        "stable_rate": stable_rate,
        "n_steps": T,
        "n_transitions": n_trans,
    }


# --------------------------------------------------------------------------
# Cross-validated clinical evaluation
# --------------------------------------------------------------------------

def validate_clinical_metrics(ts_df, subsets, P_all, num_states, num_actions, n_folds,
                               reward_params, tests, q_kwargs=None,
                               success_threshold=0.5, fs_state=FS_STATE, ds_state=DS_STATE):
    """
    One pass of k-fold CV for the clinical metrics: for each fold, train
    "policy_iteration" (policy iteration on the ORIGINAL reward) and "qlearning"
    (Q-learning on the NEW graduated reward) on the training patients,
    then simulate held-out patients and compute per-patient clinical
    metrics under every policy in `tests`.

    Returns
    -------
    pd.DataFrame
        One row per (fold, patient, policy) with columns:
        fold, PATNO, policy, fs_occupancy, ds_occupancy, success,
        final_state, improve_rate, deteriorate_rate, stable_rate,
        n_steps, n_transitions.
    """
    q_kwargs = q_kwargs or {}
    use_q = "qlearning" in tests
    rows = []

    for i in range(n_folds):
        valid_idx = subsets[i]
        train_idx = []
        for j in range(n_folds):
            if i != j:
                train_idx += subsets[j]

        valid = ts_df[ts_df['PATNO'].isin(valid_idx)]
        train = ts_df[ts_df['PATNO'].isin(train_idx)]

        # Policy iteration trained on the ORIGINAL (+1/-1) reward.
        P_t = mdp.calculate_transition_probabilities(train, num_states, num_actions)
        mdp_policies = mdp.run_mdp_models(P_t, reward_params)

        # Q-learning trained on the NEW graduated reward.
        q_policies = None
        if use_q:
            q_policies = run_q_learning_models_new_reward(
                train, reward_params, num_states=num_states, num_actions=num_actions, **q_kwargs)

        for pat in valid_idx:
            pat_data = valid[valid['PATNO'] == pat]
            if pat_data.empty or len(pat_data) < 2:
                continue

            trajectories = simulate_patient_trajectory_states(
                pat_data, mdp_policies, q_policies, P_all, tests, num_states, num_actions)

            for policy_name, states in trajectories.items():
                m = compute_patient_metrics(
                    states, success_threshold=success_threshold,
                    fs_state=fs_state, ds_state=ds_state)
                rows.append({"fold": i, "PATNO": pat, "policy": policy_name, **m})

    return pd.DataFrame(rows)


def run_clinical_validation(ts_df, P_all, num_states, num_actions, n_folds, n_runs,
                             reward_params, tests, q_kwargs=None,
                             success_threshold=0.5, fs_state=FS_STATE, ds_state=DS_STATE,
                             baseline_policy="real"):
    """
    Repeat clinical-metric cross-validation n_runs times with fresh random
    folds each time, matching the structure of
    mdp_lib.run_multiple_validations but reporting the clinical metrics
    requested (FS/DS occupancy, success rate, final-state distribution,
    transition improvement/deterioration rate, patient-level improvement)
    instead of scalar reward/LEDD totals.

    Parameters
    ----------
    baseline_policy : str
        Which policy in `tests` is the reference for the patient-level
        improvement metric (section 5): for each patient and run,
        delta_FS_i = FS_i[policy] - FS_i[baseline_policy]. Defaults to
        "real" (observed standard of care), which must be included in
        `tests`.

    Returns
    -------
    dict with keys:
        "per_patient" : pd.DataFrame, concatenated per-(run, fold, patient,
                         policy) rows from validate_clinical_metrics, with
                         an added "run" column.
        "summary"     : pd.DataFrame, one row per policy with mean +/- SD
                         across ALL simulated patient-runs for each metric
                         (occupancy, success rate, improve/deteriorate
                         rate), i.e. section 1.1, 1.2, 2, 4.1, 4.2.
        "final_state_dist" : pd.DataFrame, policy x state table of the
                         fraction of patient-runs ending in each state
                         (section 3).
        "patient_improvement" : pd.DataFrame, one row per (policy != baseline)
                         with mean delta_FS, mean delta_DS, and the percent
                         of patients improved on each (section 5).
        "baseline_policy" : the baseline_policy argument, echoed back.
        "n_runs", "n_folds" : echoed back for reporting.
    """
    q_kwargs = q_kwargs or {}
    patients = set(ts_df.iloc[:, 0])
    patient_list = list(patients)

    all_rows = []
    for run in range(n_runs):
        subsets = mdp.divide_CV(patient_list, n_folds)
        df_run = validate_clinical_metrics(
            ts_df, subsets, P_all, num_states, num_actions, n_folds,
            reward_params, tests, q_kwargs=q_kwargs,
            success_threshold=success_threshold, fs_state=fs_state, ds_state=ds_state)
        df_run["run"] = run
        all_rows.append(df_run)

    per_patient = pd.concat(all_rows, ignore_index=True)

    # ---- 1.1 / 1.2 / 2 / 4.1 / 4.2: summary stats per policy ----
    summary_cols = ["fs_occupancy", "ds_occupancy", "success",
                     "improve_rate", "deteriorate_rate", "stable_rate"]
    summary = (
        per_patient.groupby("policy")[summary_cols]
        .agg(["mean", "std"])
    )
    summary.columns = [f"{c}_{stat}" for c, stat in summary.columns]
    summary = summary.reset_index()
    # success is 0/1 -> mean IS the success rate; keep name explicit
    summary = summary.rename(columns={
        "success_mean": "success_rate", "success_std": "success_rate_std"
    })

    # ---- 3: final-state distribution per policy ----
    final_state_dist = (
        pd.crosstab(per_patient["policy"], per_patient["final_state"], normalize="index")
        .reindex(columns=range(num_states), fill_value=0.0)
    )
    final_state_dist.columns = [f"state_{s}" for s in final_state_dist.columns]
    final_state_dist = final_state_dist.reset_index()

    # ---- 5: patient-level improvement vs. baseline_policy ----
    # Match on (run, fold, PATNO) so each comparison is the SAME simulated
    # (or observed) patient-episode under two different policies.
    key_cols = ["run", "fold", "PATNO"]
    base_df = per_patient[per_patient["policy"] == baseline_policy][
        key_cols + ["fs_occupancy", "ds_occupancy"]
    ].rename(columns={"fs_occupancy": "fs_baseline", "ds_occupancy": "ds_baseline"})

    improvement_rows = []
    for policy_name in tests:
        if policy_name == baseline_policy:
            continue
        pol_df = per_patient[per_patient["policy"] == policy_name][
            key_cols + ["fs_occupancy", "ds_occupancy"]
        ].rename(columns={"fs_occupancy": "fs_policy", "ds_occupancy": "ds_policy"})

        merged = pol_df.merge(base_df, on=key_cols, how="inner")
        if merged.empty:
            continue

        merged["delta_fs"] = merged["fs_policy"] - merged["fs_baseline"]
        merged["delta_ds"] = merged["ds_policy"] - merged["ds_baseline"]

        improvement_rows.append({
            "policy": policy_name,
            "baseline": baseline_policy,
            "n_matched": len(merged),
            "mean_delta_fs": float(merged["delta_fs"].mean()),
            "pct_patients_fs_improved": float((merged["delta_fs"] > 0).mean() * 100),
            "mean_delta_ds": float(merged["delta_ds"].mean()),
            "pct_patients_ds_improved": float((merged["delta_ds"] < 0).mean() * 100),
        })

    patient_improvement = pd.DataFrame(improvement_rows)

    return {
        "per_patient": per_patient,
        "summary": summary,
        "final_state_dist": final_state_dist,
        "patient_improvement": patient_improvement,
        "baseline_policy": baseline_policy,
        "n_runs": n_runs,
        "n_folds": n_folds,
    }


# --------------------------------------------------------------------------
# Reporting
# --------------------------------------------------------------------------

def print_clinical_report(clinical_result):
    """
    Pretty-print the output of run_clinical_validation as neat tables:
    section 1.1/1.2/2/4.1/4.2 summary, section 3 final-state distribution,
    and section 5 patient-level improvement vs. baseline.
    """
    summary = clinical_result["summary"]
    final_dist = clinical_result["final_state_dist"]
    improvement = clinical_result["patient_improvement"]
    baseline = clinical_result["baseline_policy"]
    n_runs = clinical_result["n_runs"]
    n_folds = clinical_result["n_folds"]

    pd.set_option("display.float_format", lambda x: f"{x:0.4f}")

    print("=" * 100)
    print(f"CLINICAL POLICY EVALUATION  ({n_runs} runs x {n_folds}-fold CV)")
    print("=" * 100)

    print("\n[1.1 / 1.2] FS & DS occupancy, [2] success rate, [4.1 / 4.2] transition rates")
    print("-" * 100)
    display_cols = [
        "policy",
        "fs_occupancy_mean", "fs_occupancy_std",
        "ds_occupancy_mean", "ds_occupancy_std",
        "success_rate", "success_rate_std",
        "improve_rate_mean", "improve_rate_std",
        "deteriorate_rate_mean", "deteriorate_rate_std",
    ]
    tbl = summary[display_cols].copy()
    tbl.columns = ["Policy", "FS occ (mean)", "FS occ (SD)", "DS occ (mean)", "DS occ (SD)",
                   "Success rate", "Success SD", "Improve rate", "Improve SD",
                   "Deteriorate rate", "Deteriorate SD"]
    print(tbl.to_string(index=False))

    print("\n[3] Final-state distribution (fraction of patient-episodes ending in each state)")
    print("-" * 100)
    print(final_dist.to_string(index=False))

    print(f"\n[5] Patient-level improvement vs. baseline = '{baseline}'")
    print("-" * 100)
    if improvement.empty:
        print(f"(no policies to compare -- is '{baseline}' the only entry in `tests`?)")
    else:
        disp = improvement.copy()
        disp.columns = ["Policy", "Baseline", "N matched", "Mean ΔFS",
                         "% patients FS improved", "Mean ΔDS", "% patients DS improved"]
        print(disp.to_string(index=False))

    print("\n" + "=" * 100)


def plot_clinical_results(clinical_result, success_threshold=0.5):
    """
    Create figures summarizing the clinical evaluation:
      (a) bar chart: FS occupancy and DS occupancy per policy (with SD error bars)
      (b) bar chart: success rate per policy
      (c) stacked bar chart: final-state distribution per policy
      (d) grouped bar chart: improve / stable / deteriorate transition rates per policy
      (e) bar chart: % patients improved (FS) per policy vs. baseline

    Requires matplotlib; imported lazily.
    """
    import matplotlib.pyplot as plt

    summary = clinical_result["summary"]
    final_dist = clinical_result["final_state_dist"]
    improvement = clinical_result["patient_improvement"]
    baseline = clinical_result["baseline_policy"]

    policies = summary["policy"].tolist()
    x = np.arange(len(policies))

    fig, axes = plt.subplots(2, 3, figsize=(20, 11))

    # (a) FS / DS occupancy
    ax = axes[0, 0]
    width = 0.35
    ax.bar(x - width / 2, summary["fs_occupancy_mean"], width,
           yerr=summary["fs_occupancy_std"], capsize=4, label="FS occupancy")
    ax.bar(x + width / 2, summary["ds_occupancy_mean"], width,
           yerr=summary["ds_occupancy_std"], capsize=4, label="DS occupancy")
    ax.set_xticks(x)
    ax.set_xticklabels(policies, rotation=20)
    ax.set_ylabel("Fraction of time steps")
    ax.set_title("1.1 / 1.2: FS & DS Occupancy by Policy")
    ax.legend()
    ax.grid(True, alpha=0.3, axis="y")

    # (b) Success rate
    ax = axes[0, 1]
    ax.bar(x, summary["success_rate"], yerr=summary["success_rate_std"], capsize=4, color="seagreen")
    ax.set_xticks(x)
    ax.set_xticklabels(policies, rotation=20)
    ax.set_ylabel("Success rate")
    ax.set_ylim(0, 1)
    ax.set_title(f"2: Episode Success Rate (FS occupancy ≥ {success_threshold:.0%})")
    ax.grid(True, alpha=0.3, axis="y")

    # (c) Final-state distribution (stacked)
    ax = axes[0, 2]
    state_cols = [c for c in final_dist.columns if c.startswith("state_")]
    bottoms = np.zeros(len(final_dist))
    for col in state_cols:
        ax.bar(final_dist["policy"], final_dist[col], bottom=bottoms, label=col)
        bottoms += final_dist[col].values
    ax.set_ylabel("Fraction of patient-episodes")
    ax.set_title("3: Final-State Distribution by Policy")
    ax.legend(title="Final state")
    ax.tick_params(axis="x", rotation=20)
    ax.grid(True, alpha=0.3, axis="y")

    # (d) Transition improve/stable/deteriorate rates
    ax = axes[1, 0]
    width = 0.25
    ax.bar(x - width, summary["improve_rate_mean"], width, label="Improve")
    ax.bar(x, summary["stable_rate_mean"], width, label="Stable")
    ax.bar(x + width, summary["deteriorate_rate_mean"], width, label="Deteriorate")
    ax.set_xticks(x)
    ax.set_xticklabels(policies, rotation=20)
    ax.set_ylabel("Fraction of transitions")
    ax.set_title("4.1 / 4.2: Transition Improvement / Deterioration Rate")
    ax.legend()
    ax.grid(True, alpha=0.3, axis="y")

    # (e) Patient-level improvement vs baseline
    ax = axes[1, 1]
    if not improvement.empty:
        xi = np.arange(len(improvement))
        ax.bar(xi, improvement["pct_patients_fs_improved"], color="steelblue")
        ax.set_xticks(xi)
        ax.set_xticklabels(improvement["policy"], rotation=20)
        ax.set_ylabel("% of patients")
        ax.set_ylim(0, 100)
        ax.axhline(50, color="gray", linestyle="--", linewidth=1)
        ax.set_title(f"5: % Patients with ΔFS > 0 vs. baseline='{baseline}'")
        ax.grid(True, alpha=0.3, axis="y")
    else:
        ax.axis("off")
        ax.text(0.5, 0.5, "No comparison policies", ha="center", va="center")

    # (f) Mean delta FS / DS vs baseline
    ax = axes[1, 2]
    if not improvement.empty:
        xi = np.arange(len(improvement))
        width = 0.35
        ax.bar(xi - width / 2, improvement["mean_delta_fs"], width, label="Mean ΔFS occupancy")
        ax.bar(xi + width / 2, improvement["mean_delta_ds"], width, label="Mean ΔDS occupancy")
        ax.axhline(0, color="black", linewidth=0.8)
        ax.set_xticks(xi)
        ax.set_xticklabels(improvement["policy"], rotation=20)
        ax.set_ylabel("Mean difference vs. baseline")
        ax.set_title(f"5: Mean Δ vs. baseline='{baseline}'")
        ax.legend()
        ax.grid(True, alpha=0.3, axis="y")
    else:
        ax.axis("off")

    plt.tight_layout()
    plt.show()
