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
% The FileName model parameter, and sim of a loaded model leaves its file name
% and its dirty flag unchanged.
%=============================================================================
bdclose('all');
new_system('nfsl');
assert_isequal(get_param('nfsl', 'FileName'), '');
add_block('nflow/source/constant', 'nfsl/C', 'Value', 3);
add_block('nflow/sink/toWorkspace', 'nfsl/T', 'VariableName', 'nfsl_y');
add_line('nfsl', 'C/1', 'T/1');
set_param('nfsl', 'StopTime', '1');
f = [tempname(), '.nflow'];
save_system('nfsl', f);
assert_isequal(get_param('nfsl', 'FileName'), f);
assert_isequal(get_param('nfsl', 'Dirty'), 'off');
try
  set_param('nfsl', 'FileName', 'other.nflow');
  error('nfsl:test', 'FileName was set');
catch e
  assert_isequal(e.identifier, 'Nelson:nflow_engine:readOnlyParameter');
end
set_param('nfsl', 'SampleTime', '0.1');
assert_isequal(get_param('nfsl', 'Dirty'), 'on');
out = sim('nfsl');
assert_isequal(out.logsout(1).values(end), 3);
assert_isequal(get_param('nfsl', 'FileName'), f);
assert_isequal(get_param('nfsl', 'Dirty'), 'on');
close_system('nfsl', 0);
load_system(f);
assert_isequal(get_param('nfsl', 'FileName'), f);
close_system('nfsl', 0);
delete(f);
%=============================================================================
