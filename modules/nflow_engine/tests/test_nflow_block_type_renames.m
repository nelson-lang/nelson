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
% Block types take the names of the de facto standard. There is no alias: an
% old type name is an unknown type, and add_block, sim and NFlow.validate give
% the new name.
%=============================================================================
function f = local_model(type)
  d = struct();
  d.version = '1.0.0';
  d.format = 'nflow-3';
  d.name = 'renamed_types';
  d.runtime = 0.1;
  d.sampleTime = 0.1;
  d.blocks = {struct('id', 'c', 'type', 'Constant', 'x', 40, 'y', 60, 'rotation', 0, ...
    'params', struct('Value', 2)), ...
    struct('id', 'g', 'type', type, 'x', 200, 'y', 60, 'rotation', 0, ...
    'params', struct('Gain', 3)), ...
    struct('id', 'tw', 'type', 'ToWorkspace', 'x', 360, 'y', 60, 'rotation', 0, ...
    'params', struct('VariableName', 'y_ren', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))};
  d.connections = {struct('from', 'c', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'g', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
  f = [tempname(), '.nflow'];
  fid = fopen(f, 'wt');
  fwrite(fid, jsonencode(d));
  fclose(fid);
end
%=============================================================================
% add_block: the old name, bare or with its library, gives the new name.
bdclose('all');
new_system('renamed_types');
msg = '';
try
  add_block('gain', 'renamed_types/G');
catch e
  msg = e.message;
end
assert_istrue(~isempty(strfind(msg, 'Block type ''gain'' was renamed to ''Gain''.')));
msg = '';
try
  add_block('nflow/discrete/zoh', 'renamed_types/H');
catch e
  msg = e.message;
end
assert_istrue(~isempty(strfind(msg, '''ZeroOrderHold''')));
h = add_block('nflow/math/Gain', 'renamed_types/G');
assert_isequal(get_param(h, 'BlockType'), 'Gain');
bdclose('renamed_types');
%=============================================================================
% sim: the old name is an unsupported block that gives the new name.
f = local_model('gain');
msg = '';
try
  sim(f);
catch e
  msg = e.message;
end
assert_istrue(~isempty(strfind(msg, 'unsupported_block: gain')));
assert_istrue(~isempty(strfind(msg, 'renamed to ''Gain''')));
%=============================================================================
% NFlow.validate: a finding on the type of the block.
[tf, d] = NFlow.validate(f);
rmfile(f);
assert_isfalse(tf);
k = find(strcmp({d.path}, '/blocks/1/type'));
assert_isequal(numel(k), 1);
assert_isequal(d(k).message, 'Block type ''gain'' was renamed to ''Gain''.');
%=============================================================================
% The new name is valid.
f = local_model('Gain');
[tf, d] = NFlow.validate(f);
rmfile(f);
assert_istrue(tf);
%=============================================================================
