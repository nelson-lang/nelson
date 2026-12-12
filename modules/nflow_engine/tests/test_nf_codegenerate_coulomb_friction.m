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
% CoulombicandViscousFriction: y = Gain*u + Offset*sign(u). The C template
% named its sign local `s`, like the ModelState* parameter of the generated
% step function; the dead-code pass dropped that declaration and the program
% did not compile ('Offset * s' on the state pointer). The generated code must
% now compile and match the simulator, in C and in Rust.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('CoulombicandViscousFriction');
assert_istrue(hasC);
assert_istrue(hasRust);
%=============================================================================
d = struct();
d.blocks = {...
  struct('id', 'u', 'type', 'Sin', 'inputs', 0, 'outputs', 1, ...
    'params', struct('Amplitude', 2, 'Frequency', 3, 'Phase', 0, 'Bias', 0)), ...
  struct('id', 'fr', 'type', 'CoulombicandViscousFriction', 'inputs', 1, 'outputs', 1, ...
    'params', struct('Gain', 0.5, 'Offset', 1.5)), ...
  struct('id', 'y', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct()), ...
  struct('id', 'w', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'nfcvf_y', 'SaveFormat', 'Array', ...
      'Decimation', 1, 'MaxDataPoints', 'inf'))};
d.connections = {...
  struct('from', 'u', 'to', 'fr', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'fr', 'to', 'y', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'fr', 'to', 'w', 'fromIndex', 0, 'toIndex', 0)};
d.sampleTime = 0.01;
d.duration = 2;
d.variables = struct();
%=============================================================================
% The C step keeps the sign declaration.
f = [tempname(), '.nflow'];
[~, fstem] = fileparts(f);
fid = fopen(f, 'wt');
fwrite(fid, jsonencode(d));
fclose(fid);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'double sgn = ')));
assert_istrue(isempty(strfind(src, '* s;')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
%=============================================================================
% Compiled numeric equivalence vs the simulator (both targets).
if nelson.nflow.internal.codegenToolchain('C')
  nflow_codegen_check_numeric(d, 'nfcvf_num', 'C', {'y'}, {'nfcvf_y'}, 1e-12, 1e-12);
  if nelson.nflow.internal.codegenToolchain('rust')
    nflow_codegen_check_numeric(d, 'nfcvf_num', 'rust', {'y'}, {'nfcvf_y'}, 1e-12, 1e-12);
  end
end
%=============================================================================
