%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ENGLISH IMPOSED-->
% <--WEIGHT 64-->
%=============================================================================
% Generated code of the explicit fixed-step ode2 (Heun) and ode3
% (Bogacki-Shampine): the stepper is emitted from the simulator's Butcher
% tableau, so the generated program and the simulation agree to rounding.
% A Step source adds a (time-only) zero-crossing surface, which exercises the
% stepper that localizes crossings with the method's own trial step. ode5 /
% ode8: test_nflow_codegen_numeric_basic_rk_generic_high.m; ode1be / ode23:
% test_nflow_codegen_numeric_basic_ode1be_ode23.m.
%=============================================================================
skip_testsuite(~nelson.nflow.internal.codegenToolchain('C'), 'C toolchain (cmake) not available');
%=============================================================================
% Nonlinear lag x' = u - x - 0.5 x^2, y = x, u a Step (0 -> 2 at t = 0.33).
function d = mkLag(solver, withStep)
  if withStep
    src = struct('id', 'u', 'type', 'Step', 'inputs', 0, 'outputs', 1, ...
      'params', struct('Time', 0.33, 'Before', 0, 'After', 2));
  else
    src = struct('id', 'u', 'type', 'Constant', 'inputs', 0, 'outputs', 1, ...
      'params', struct('Value', 2));
  end
  d = struct();
  d.blocks = {src, ...
    struct('id', 'sq', 'type', 'Product', 'inputs', 2, 'outputs', 1, ...
      'params', struct('Inputs', '**')), ...
    struct('id', 'g', 'type', 'Gain', 'inputs', 1, 'outputs', 1, 'params', struct('Gain', 0.5)), ...
    struct('id', 's', 'type', 'Sum', 'inputs', 3, 'outputs', 1, 'params', struct('Inputs', '+--')), ...
    struct('id', 'ig', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, 'params', struct()), ...
    struct('id', 'y', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct()), ...
    struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
      'params', struct('VariableName', 'nfcg_rkg', 'SaveFormat', 'Array', 'Decimation', 1, ...
      'MaxDataPoints', 'inf'))};
  d.connections = {...
    struct('from', 'u', 'to', 's', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'ig', 'to', 's', 'fromIndex', 0, 'toIndex', 1), ...
    struct('from', 'ig', 'to', 'sq', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'ig', 'to', 'sq', 'fromIndex', 0, 'toIndex', 1), ...
    struct('from', 'sq', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'g', 'to', 's', 'fromIndex', 0, 'toIndex', 2), ...
    struct('from', 's', 'to', 'ig', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'ig', 'to', 'y', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'ig', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
  d.sampleTime = 0.1;
  d.duration = 1.0;
  d.solver = solver;
  d.variables = struct();
end
%=============================================================================
langs = {'C'};
if nelson.nflow.internal.codegenToolchain('rust')
  langs{end + 1} = 'rust';
end
for s = {'ode2', 'ode3'}
  % ode1be: the same Newton iteration, converged to 1e-10 relative. ode23:
  % the embedded stepper of ode45 restarts its step size at each
  % communication step, the simulation keeps it (agreement at the tolerance).
  tol = 1e-12;
  if strcmp(s{1}, 'ode1be')
    tol = 1e-9;
  elseif strcmp(s{1}, 'ode23')
    tol = 2e-5;
  end
  for withStep = [false, true]
    [~, uniqueTag] = fileparts(tempname());
    stem = ['nfcg_', s{1}, '_', uniqueTag];
    for l = langs
      nflow_codegen_check_numeric(mkLag(s{1}, withStep), stem, l{1}, {'y'}, {'nfcg_rkg'}, tol, tol);
      if strcmp(l{1}, 'C')
        % The method's own stepper, not the Euler fallback (read before the
        % Rust pass replaces the generated folder).
        src = fileread([tempdir(), stem, '/model.c']);
        assert_istrue(contains(src, 'nflow_rhs'));
      end
    end
    if isdir([tempdir(), stem])
      rmdir([tempdir(), stem], 's');
    end
  end
end
evalin('base', 'clear(''nfcg_rkg'')');
%=============================================================================
