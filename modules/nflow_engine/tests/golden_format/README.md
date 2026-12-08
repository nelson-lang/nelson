# Frozen nflow-3 golden files

The `.nflow` files of this folder are frozen with the `nflow-3` format of
Nelson 2.0.0. Do not edit, reformat, add or remove them.

The next format generation (`nflow-4`) reads `nflow-3` files through an
in-memory migration; its tests run that migration on these exact files.

- `golden_acausal`, `golden_basic_causal`, `golden_solver_varstep`,
  `golden_subsystem`, `golden_typed_params`: the earlier golden models,
  written in `nflow-3` terms (acausal network, wire labels and routed points,
  variable-step solver, subsystem ports, typed parameter values).
- `golden_v1_structure`: subsystem `Inport` / `Outport` blocks numbered by
  `Port` and named, a mask (`params.mask`), a variant subsystem, block
  `SampleTime` given as a text and as `inf`, `startTime`, model `variables`
  and typed model `parameters`.
- `golden_v1_model_reference`, `golden_v1_referenced_gain`: `ModelReference`
  blocks with and without `ParameterArguments`, and a block commented through.
- `golden_v1_discrete_blocks`: `PID1dof` in discrete time,
  `DiscreteIntegrator`, `Delay` with its length on an input port,
  `DiscreteFilter`, and string signals.
- `golden_v1_solver_config`: the solver configuration keys (`solver`,
  `relTol`, `absTol`, `maxStep`, `minStep`, `initialStep`,
  `zeroCrossControl`).

How they are protected:

- `test_nflow_frozen_goldens.m` checks the list of files, the SHA-256 of
  each one (text with LF line endings), that each one is an `nflow-3` file
  that `NFlow.validate` accepts, and that it simulates without error.
- The NFlow upgrade tool (`upgrade_repo_files.mjs`) never rewrites this folder.

A change of the format after Nelson 2.0.0 goes to `nflow-4`, with a migration
step tested on these files.
