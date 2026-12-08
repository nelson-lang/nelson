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
% save_system writes the keys in the order of the loaded file: a load then a
% save of a model keeps every key in place, and a new block takes the
% canonical order (id, type, x, y, rotation, params).
%=============================================================================
function keys = local_keys(text)
  keys = regexp(text, '"([^"\\]*)"\s*:', 'tokens');
  keys = cellfun(@(c) c{1}, keys, 'UniformOutput', false);
end
%=============================================================================
root = modulepath('nflow_blocks');
files = {[root, '/examples/causal/PID_Demo.nflow'], ...
         [root, '/examples/acausal/Acausal_Subsystem_RC_Lowpass.nflow'], ...
         [root, '/examples/dashboard/Dashboard_Gallery_Demo.nflow']};
bdclose('all');
for k = 1:numel(files)
  original = fileread(files{k});
  h = load_system(files{k});
  name = get_param(h, 'Name');
  f = [tempname(), '.nflow'];
  save_system(name, f);
  bdclose(name);
  saved = fileread(f);
  rmfile(f);
  expected = local_keys(original);
  computed = local_keys(saved);
  % The loader adds the start time (0) when the file has none: it is written
  % after the keys of the file.
  if ~any(strcmp(expected, 'startTime'))
    assert_isequal(computed{end}, 'startTime');
    computed(end) = [];
  end
  assert_isequal(computed, expected);
end
%=============================================================================
% A new model: blocks take the canonical key order.
new_system('order_demo');
add_block('nflow/math/Gain', 'order_demo/G');
f = [tempname(), '.nflow'];
save_system('order_demo', f);
bdclose('order_demo');
m = fileread(f);
rmfile(f);
block = m(strfind(m, '"id": "G"') - 10:end);
assert_istrue(strfind(block, '"id"') < strfind(block, '"type"'));
assert_istrue(strfind(block, '"type"')(1) < strfind(block, '"params"')(1));
assert_istrue(strfind(m, '"format"') < strfind(m, '"blocks"'));
%=============================================================================
