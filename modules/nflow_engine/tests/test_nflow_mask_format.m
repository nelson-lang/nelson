%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% The mask format (params.mask): the engine runs the evaluated "edit"
% parameters with a numeric value and refuses the other features with
% maskFeatureUnsupported; the masked flag and maskParameters of nflow-2 are not
% converted, and NFlow.validate refuses them in an nflow-3 model.
%=============================================================================
function d = local_model(params, fmt)
  inner = struct();
  inner.blocks = { ...
    struct('id', 'in1', 'type', 'Inport', 'inputs', 0, 'outputs', 1, 'params', struct('Port', 1)), ...
    struct('id', 'g', 'type', 'Gain', 'inputs', 1, 'outputs', 1, 'params', struct('Gain', 'K')), ...
    struct('id', 'o', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct('Port', 1))};
  inner.connections = { ...
    struct('from', 'in1', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'g', 'to', 'o', 'fromIndex', 0, 'toIndex', 0)};
  params.subsystem = inner;
  d = struct();
  if ~isempty(fmt)
    d.format = fmt;
  end
  d.blocks = { ...
    struct('id', 'c', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 2)), ...
    struct('id', 's', 'type', 'SubSystem', 'inputs', 1, 'outputs', 1, 'params', params), ...
    struct('id', 'd', 'type', 'Display', 'inputs', 1, 'outputs', 0, 'params', struct())};
  d.connections = { ...
    struct('from', 'c', 'to', 's', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 's', 'to', 'd', 'fromIndex', 0, 'toIndex', 0)};
  d.sampleTime = 0.1;
  d.runtime = 0.2;
end
%=============================================================================
function r = local_run(d)
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
end
%=============================================================================
function p = local_param(name, value)
  p = struct('name', name, 'prompt', name, 'type', 'edit', 'evaluate', true, ...
    'tunable', true, 'value', value);
end
%=============================================================================
% nflow-2 is no longer read: its masked flag and maskParameters are not
% converted, and an nflow-2 model is refused.
legacy = local_model(struct('masked', true, 'maskParameters', struct('K', 4)), 'nflow-2');
r = local_run(legacy);
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'Format ''nflow-2'' is no longer read'));
% In an nflow-3 document they mean nothing: K is not defined, the run stops.
r = local_run(local_model(struct('masked', true, 'maskParameters', struct('K', 4)), ''));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, '''K'''));
%=============================================================================
% nflow-3: an edit parameter with a number, or a text that is a number.
r = local_run(local_model(struct('mask', struct('parameters', {{local_param('K', 3)}})), 'nflow-3'));
assert_isequal(r.status, 'done');
assert_isapprox(r.signals.s, 6, 1e-12);
r = local_run(local_model(struct('mask', struct('parameters', {{local_param('K', ' 5 ')}})), 'nflow-3'));
assert_isapprox(r.signals.s, 10, 1e-12);
%=============================================================================
% The features of a later version keep their place in the format but stop the run.
unsupported = { ...
  struct('parameters', {{setfield(local_param('K', 3), 'type', 'popup')}}), 'popup'; ...
  struct('parameters', {{setfield(local_param('K', 3), 'evaluate', false)}}), 'not evaluated'; ...
  struct('parameters', {{local_param('K', 'a + 1')}}), 'not a number'; ...
  struct('parameters', {{local_param('K', 3)}}, 'initialization', 'K = 2 * K;'), 'initialization'; ...
  struct('parameters', {{local_param('K', 3)}}, 'display', 'disp(''K'')'), 'display'};
for i = 1:size(unsupported, 1)
  d = local_model(struct('mask', unsupported{i, 1}), 'nflow-3');
  msg = '';
  try
    r = local_run(d);
    if isfield(r, 'reason')
      msg = r.reason;
    end
  catch e
    msg = e.message;
  end
  assert_istrue(contains(msg, 'maskFeatureUnsupported'));
  assert_istrue(contains(msg, unsupported{i, 2}));
  assert_istrue(contains(msg, '''s'''));
end
%=============================================================================
% Code generation refuses them too.
d = local_model(struct('mask', unsupported{1, 1}), 'nflow-3');
f = [tempname(), '.nflow'];
fid = fopen(f, 'wt'); fwrite(fid, jsonencode(d)); fclose(fid);
msg = '';
try
  nflow_codegenerate(f, tempdir(), false);
catch e
  msg = e.message;
end
assert_istrue(contains(msg, 'maskFeatureUnsupported'));
rmfile(f);
%=============================================================================
% NFlow.validate: the mask structure is checked; the nflow-2 keys are refused.
f = [tempname(), '.nflow'];
d = local_model(struct('mask', struct('type', 'Gain stage', 'parameters', {{local_param('K', 3)}})), 'nflow-3');
fid = fopen(f, 'wt'); fwrite(fid, jsonencode(d)); fclose(fid);
[ok, msgs] = NFlow.validate(f);
assert_istrue(ok);
d = local_model(struct('maskParameters', struct('K', 3)), 'nflow-3');
fid = fopen(f, 'wt'); fwrite(fid, jsonencode(d)); fclose(fid);
[ok, msgs] = NFlow.validate(f);
assert_isfalse(ok);
assert_istrue(any(contains({msgs.path}, 'maskParameters')));
d = local_model(struct('mask', struct('parameters', {{struct('name', 'K', 'kind', 'edit')}})), 'nflow-3');
fid = fopen(f, 'wt'); fwrite(fid, jsonencode(d)); fclose(fid);
[ok, msgs] = NFlow.validate(f);
assert_isfalse(ok);
rmfile(f);
%=============================================================================
