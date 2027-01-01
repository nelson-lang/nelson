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
% <--SEQUENTIAL TEST REQUIRED-->
% <--C/C++ COMPILER REQUIRED-->
%=============================================================================
% The FMUs of the bundled GainChain.ssp carry binaries for Windows, Linux and
% macOS (x86_64 and ARM64), list one source file in buildDescription.xml and
% build from it.
%=============================================================================
fmiReady = false;
try
  fmiReady = __nflow_fmi_available__();
catch
end
skip_testsuite(~fmiReady, 'nflow_fmi runtime not available');
ex = [modulepath('nflow_fmi', 'root'), '/examples'];
work = [tempname(), '_sspexport_gainchain'];
mkdir(work);
%=============================================================================
u3 = [work, '/gc'];
unzip([ex, '/GainChain.ssp'], u3);
for f = {'Source', 'Gain'}
  d = [u3, '/fmu_', f{1}];
  unzip([u3, '/resources/', f{1}, '.fmu'], d);
  assert_istrue(isfile([d, '/binaries/x86_64-windows/', f{1}, '.dll']));
  assert_istrue(isfile([d, '/binaries/aarch64-windows/', f{1}, '.dll']));
  assert_istrue(isfile([d, '/binaries/x86_64-linux/', f{1}, '.so']));
  assert_istrue(isfile([d, '/binaries/aarch64-linux/', f{1}, '.so']));
  assert_istrue(isfile([d, '/binaries/aarch64-darwin/', f{1}, '.dylib']));
  bd = fileread([d, '/sources/buildDescription.xml']);
  assert_isequal(numel(regexp(bd, '<SourceFile ', 'match')), 1);
  built = [work, '/', f{1}, '_built.fmu'];
  NFlow.fmi.build([u3, '/resources/', f{1}, '.fmu'], built);
  assert_istrue(isfile(built));
end
w3 = [work, '/gc_import'];
mkdir(w3);
out3 = sim(NFlow.ssp.import([ex, '/GainChain.ssp'], w3));
% b = 2 * 3 once both FMUs have done their first internal step of 0.1 s.
settled = out3.b(out3.tout >= 0.2 - 1e-9);
assert_isequal(settled, 6 * ones(numel(settled), 1));
%=============================================================================
rmdir(work, 's');
%=============================================================================
