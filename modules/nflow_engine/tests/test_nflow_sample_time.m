%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% SampleTime: -1 is inherited, 0 continuous, inf constant, a positive value a
% period; a text is evaluated on the model variables, and a text that does not
% resolve stops the run; an offset is refused; the self-clocked blocks have no
% lower bound on their period.
%=============================================================================
function d = local_model(type, ts, dt, variables)
  % Clock -> block (SampleTime ts) -> Scope, base step dt.
  params = struct();
  if ~isempty(ts)
    params.SampleTime = ts;
  end
  d = struct();
  d.format = 'nflow-3';
  d.blocks = { ...
    struct('id', 'c', 'type', 'Clock', 'inputs', 0, 'outputs', 1, 'params', struct()), ...
    struct('id', 'b', 'type', type, 'inputs', 1, 'outputs', 1, 'params', params), ...
    struct('id', 's', 'type', 'Scope', 'inputs', 1, 'outputs', 0, 'params', struct())};
  d.connections = { ...
    struct('from', 'c', 'to', 'b', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'b', 'to', 's', 'fromIndex', 0, 'toIndex', 0)};
  d.sampleTime = dt;
  d.runtime = 10 * dt;
  if nargin > 3
    d.variables = variables;
  end
end
%=============================================================================
function [y, t] = local_series(d)
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
  if ~strcmp(r.status, 'done')
    error(r.reason);
  end
  s = r.scopes(1);
  y = s.series(:)';
  t = s.times(:)';
end
%=============================================================================
function msg = local_error(d)
  msg = '';
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
  if isfield(r, 'reason')
    msg = r.reason;
  end
end
%=============================================================================
dt = 0.1;
[clockOut, t] = local_series(local_model('Gain', [], dt));
%=============================================================================
% -1 (inherited) and 0 (continuous): the self-clocked hold samples at the base
% step, so it follows the clock.
for ts = {-1, 0, '-1', ''}
  y = local_series(local_model('ZeroOrderHold', ts{1}, dt));
  assert_isapprox(y, clockOut, 1e-12);
end
%=============================================================================
% A positive period: the hold samples every 0.3 s.
y = local_series(local_model('ZeroOrderHold', 0.3, dt));
expected = floor(t / 0.3 + 1e-9) * 0.3;
assert_isapprox(y, expected, 1e-9);
%=============================================================================
% inf (constant): the block is sampled once, at the first step, then holds;
% a self-clocked block and a block scheduled by the engine alike.
y = local_series(local_model('ZeroOrderHold', 'inf', dt));
assert_isapprox(y, zeros(size(y)), 1e-12);
y = local_series(local_model('UnitDelay', 'inf', dt));
assert_istrue(all(y == y(1)));
%=============================================================================
% A text is evaluated on the model variables.
vars = struct('Ts', 0.15);
y = local_series(local_model('ZeroOrderHold', '2 * Ts', dt, vars));
expected = floor(t / 0.3 + 1e-9) * 0.3;
assert_isapprox(y, expected, 1e-9);
% [Ts, 0] is Ts.
y = local_series(local_model('ZeroOrderHold', [0.3, 0], dt));
assert_isapprox(y, expected, 1e-9);
%=============================================================================
% A text that does not resolve, an offset, a negative period: errors.
msg = local_error(local_model('ZeroOrderHold', 'unknownTs', dt));
assert_istrue(contains(msg, 'sampleTimeUnresolved'));
assert_istrue(contains(msg, 'unknownTs'));
msg = local_error(local_model('ZeroOrderHold', '[0.2 0.1]', dt));
assert_istrue(contains(msg, 'sampleTimeOffsetUnsupported'));
msg = local_error(local_model('UnitDelay', -2, dt));
assert_istrue(contains(msg, 'invalidSampleTime'));
%=============================================================================
% No lower bound of 1 ms on a self-clocked period: at a 0.5 ms base step, a
% 0.5 ms hold follows the clock (it was held two steps at 1 ms before).
dtFine = 0.0005;
[clockFine, ~] = local_series(local_model('Gain', [], dtFine));
for type = {'ZeroOrderHold', 'DiscreteTransferFcn', 'foh'}
  y = local_series(local_model(type{1}, dtFine, dtFine));
  yRef = local_series(local_model(type{1}, -1, dtFine));
  assert_isapprox(y, yRef, 1e-12);
end
y = local_series(local_model('ZeroOrderHold', dtFine, dtFine));
assert_isapprox(y, clockFine, 1e-12);
%=============================================================================
% Code generation: the same resolution, the same errors.
f = [tempname(), '.nflow'];
d = local_model('ZeroOrderHold', 'unknownTs', dt);
fid = fopen(f, 'wt'); fwrite(fid, jsonencode(d)); fclose(fid);
msg = '';
try
  nflow_codegenerate(f, tempdir(), false);
catch e
  msg = e.message;
end
assert_istrue(contains(msg, 'sampleTimeUnresolved'));
d = local_model('ZeroOrderHold', 'inf', dt);
fid = fopen(f, 'wt'); fwrite(fid, jsonencode(d)); fclose(fid);
nflow_codegenerate(f, tempdir(), false);
[~, stem] = fileparts(f);
cc = fileread([tempdir(), stem, '/model.c']);
assert_istrue(contains(cc, 'INFINITY'));
rmfile(f);
if isdir([tempdir(), stem])
  rmdir([tempdir(), stem], 's');
end
%=============================================================================
