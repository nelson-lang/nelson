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
%=============================================================================
% Assertion: a nonzero input passes; a zero input stops the run with an error
% naming the block and the time (StopWhenAssertionFail on, the default), or
% gives a warning and the run goes on (off); a disabled block checks nothing;
% the unsupported parameters are errors; the generated code raises its flags.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('Assertion');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
%=============================================================================
% A nonzero input passes.
[v, r] = nflow_blocks_run_diagram(assertion_diagram(struct(), false), 'nb_assert_y1');
assert_isequal(r.status, 'done');
assert_isequal(numel(v{1}), 11);
%=============================================================================
% A zero input stops the run at t = 0.5 with an error naming the block.
dStop = assertion_diagram(struct(), true);
[~, r] = nflow_blocks_run_diagram(dStop, 'nb_assert_y1');
assert_isequal(r.status, 'error');
f = nflow_blocks_write_json(dStop);
msg = '';
try
  sim(f);
catch e
  msg = e.message;
end
assert_istrue(~isempty(strfind(msg, 'chk')));
assert_istrue(~isempty(strfind(msg, 'Assertion')));
assert_istrue(~isempty(strfind(msg, 't = 0.5')));
rmfile(f);
%=============================================================================
% StopWhenAssertionFail off: the run goes on to the end, with one warning.
dWarn = assertion_diagram(struct('StopWhenAssertionFail', false), true);
[v, r] = nflow_blocks_run_diagram(dWarn, 'nb_assert_y1');
assert_isequal(r.status, 'done');
assert_isequal(numel(v{1}), 11);
assert_istrue(isfield(r, 'warnings'));
f = nflow_blocks_write_json(dWarn);
lastwarn('');
sim(f);
[wmsg, wid] = lastwarn();
assert_isequal(wid, 'Nelson:nflow_engine:assertionFailed');
assert_istrue(~isempty(strfind(wmsg, 'chk')));
assert_istrue(~isempty(strfind(wmsg, 't = 0.5')));
rmfile(f);
evalin('base', 'clear(''nb_assert_y1'')');
%=============================================================================
% A disabled block checks nothing; on/off texts are accepted.
[v, r] = nflow_blocks_run_diagram(assertion_diagram(struct('Enabled', 'off'), true), 'nb_assert_y1');
assert_isequal(r.status, 'done');
assert_isequal(numel(v{1}), 11);
assert_istrue(~isfield(r, 'warnings') || isempty(r.warnings));
%=============================================================================
% A vector input fails as soon as one element is zero.
blocks = {blk('c', 'Constant', 0, 1, struct('Value', [1 0 2])), blk('chk', 'Assertion', 1, 0, struct())};
d = nflow_blocks_block_diagram(blocks, {cn('c', 'chk', 0, 0)}, 'c', 1, 'nb_assert_y');
[~, r] = nflow_blocks_run_diagram(d, 'nb_assert_y1');
assert_isequal(r.status, 'error');
%=============================================================================
% Unsupported parameters are errors: a callback, a sample time other than -1.
for p = {struct('AssertionFailFcn', 'beep'), struct('SampleTime', 0.2), struct('Enabled', 'maybe')}
  [~, r] = nflow_blocks_run_diagram(assertion_diagram(p{1}, false), 'nb_assert_y1');
  assert_isequal(r.status, 'error');
end
%=============================================================================
% Generated code: the shared flags, the stop request when StopWhenAssertionFail
% is on.
f = nflow_blocks_write_json(dStop);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'nflow_assertion_failed = 1')));
assert_istrue(~isempty(strfind(src, 'nflow_stop_requested = 1')));
nflow_codegenerate(f, tempdir(), false, 'rust');
src = fileread([tempdir(), fstem, '/src/lib.rs']);
assert_istrue(isempty(strfind(src, 'compile_error!')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
f = nflow_blocks_write_json(dWarn);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'nflow_assertion_failed = 1')));
assert_istrue(isempty(strfind(src, 'nflow_stop_requested = 1')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
%=============================================================================
% The compiled code of a passing model against the simulator; with the
% warning only, the generated run goes to the end like the simulation.
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(assertion_diagram(struct(), false), 'nb_assert_num1', lang{1}, {'y1'}, {'nb_assert_y1'}, 1e-12, 0);
    nflow_codegen_check_numeric(dWarn, 'nb_assert_num2', lang{1}, {'y1'}, {'nb_assert_y1'}, 1e-12, 0);
  end
end
%=============================================================================
% u = 1 until t = 0.45, then 0: the assertion fails at t = 0.5.
function d = assertion_diagram(params, failing)
  blk = @(id, type, nin, nout, p) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', p);
  cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
  after = 1;
  if failing
    after = 0;
  end
  blocks = {blk('s', 'Step', 0, 1, struct('Time', 0.45, 'Before', 1, 'After', after)), ...
      blk('chk', 'Assertion', 1, 0, params)};
  d = nflow_blocks_block_diagram(blocks, {cn('s', 'chk', 0, 0)}, 's', 1, 'nb_assert_y');
end
%=============================================================================
