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
% Regression: two Goto blocks sharing a tag ran silently (the last one won),
% and a From block without a Goto read 0. Both are now errors that name the
% blocks: duplicateGotoTag and unmatchedFromTag, at every level (the inputs of
% a model or of a subsystem are its Inport blocks, not unmatched From blocks).
%=============================================================================
function f = local_write(d)
  f = [tempname(), '.nflow'];
  fid = fopen(f, 'wt');
  fwrite(fid, jsonencode(d));
  fclose(fid);
end
function msg = local_sim(d)
  f = local_write(d);
  msg = '';
  try
    sim(f);
  catch e
    msg = e.message;
  end
  rmfile(f);
  evalin('base', 'clear(''y_goto'')');
end
function b = local_block(id, type, params)
  b = struct('id', id, 'type', type, 'x', 40, 'y', 100, 'rotation', 0, 'params', params);
end
function d = local_doc(blocks, conns)
  d = struct();
  d.version = '1.0.0';
  d.format = 'nflow-3';
  d.name = 'goto_from';
  d.runtime = 0.1;
  d.sampleTime = 0.1;
  d.blocks = blocks;
  d.connections = conns;
end
function c = local_conn(from, to)
  c = struct('from', from, 'to', to, 'fromIndex', 0, 'toIndex', 0);
end
%=============================================================================
tw = local_block('tw', 'ToWorkspace', struct('VariableName', 'y_goto', ...
  'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf'));
%=============================================================================
% A matched pair runs.
d = local_doc({local_block('k', 'Constant', struct('Value', 2)), ...
  local_block('g', 'Goto', struct('GotoTag', 'A')), ...
  local_block('f', 'From', struct('GotoTag', 'A')), tw}, ...
  {local_conn('k', 'g'), local_conn('f', 'tw')});
assert_isequal(local_sim(d), '');
%=============================================================================
% Two Goto blocks with the same tag.
d = local_doc({local_block('k', 'Constant', struct('Value', 2)), ...
  local_block('g1', 'Goto', struct('GotoTag', 'A')), ...
  local_block('g2', 'Goto', struct('GotoTag', 'A')), ...
  local_block('f', 'From', struct('GotoTag', 'A')), tw}, ...
  {local_conn('k', 'g1'), local_conn('k', 'g2'), local_conn('f', 'tw')});
msg = local_sim(d);
assert_istrue(~isempty(strfind(msg, 'duplicateGotoTag')));
assert_istrue(~isempty(strfind(msg, '''g1''')) && ~isempty(strfind(msg, '''g2''')));
%=============================================================================
% The code generator reports it as well.
f = local_write(d);
ok = false;
try
  nflow_codegenerate(f, tempdir(), false, 'C');
catch e
  ok = ~isempty(strfind(e.message, 'share the tag'));
end
rmfile(f);
assert_istrue(ok);
%=============================================================================
% At the root level too, a From block whose tag no Goto writes is an error
% (a model input is an Inport block).
d = local_doc({local_block('k', 'Constant', struct('Value', 2)), ...
  local_block('g', 'Goto', struct('GotoTag', 'A')), ...
  local_block('f', 'From', struct('GotoTag', 'B')), tw}, ...
  {local_conn('k', 'g'), local_conn('f', 'tw')});
msg = local_sim(d);
assert_istrue(~isempty(strfind(msg, 'unmatchedFromTag')));
assert_istrue(~isempty(strfind(msg, '''f''')));
%=============================================================================
% A root Inport (the model input) runs.
d = local_doc({local_block('k', 'Constant', struct('Value', 2)), ...
  local_block('g', 'Goto', struct('GotoTag', 'A')), ...
  local_block('u', 'Inport', struct('Port', 1)), tw}, ...
  {local_conn('k', 'g'), local_conn('u', 'tw')});
assert_isequal(local_sim(d), '');
%=============================================================================
% Inside a subsystem, a From block whose tag no Goto of its level writes is an
% error; the Inport / Outport blocks of the subsystem are not concerned.
inner = local_doc({local_block('in1', 'Inport', struct('name', 'u', 'Port', 1)), ...
  local_block('f', 'From', struct('GotoTag', 'missing')), ...
  local_block('out1', 'Outport', struct('name', 'y', 'Port', 1))}, ...
  {local_conn('in1', 'out1')});
d = local_doc({local_block('k', 'Constant', struct('Value', 2)), ...
  local_block('ss', 'SubSystem', struct('subsystem', inner)), tw}, ...
  {local_conn('k', 'ss'), local_conn('ss', 'tw')});
msg = local_sim(d);
assert_istrue(~isempty(strfind(msg, 'unmatchedFromTag')));
assert_istrue(~isempty(strfind(msg, 'subsystem ''ss''')));
%=============================================================================
