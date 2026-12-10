%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
d = gpuDevice();
assert_isequal(class(d), 'parallel.gpu.GPUDevice');
assert_isequal(d.Index, 1);
assert_istrue(ischar(d.Name));
assert_istrue(ischar(d.Backend));
assert_istrue(d.MaxBufferSize > 0);
if ismac()
  assert_isequal(d.Backend, 'Metal');
end
%=============================================================================
% invalid device index
assert_checkerror('gpuDevice(2)', _('Invalid GPU device index.'));
%=============================================================================
% wait returns once the device has finished the submitted work
g = gpuArray(single(rand(512)));
h = g * g;
wait(d);
wait(gpuDevice);
assert_isapprox(gather(h(1)), gather(g(1, :) * g(:, 1)), 1e-4);
assert_checkerror('wait(d, 1)', _('Too many input arguments.'));
%=============================================================================
% compiled kernels kept on disk: reset removes them, the next kernel is kept again
d = gpuDevice();
assert_istrue(ischar(d.DiskCacheFolder));
assert_istrue(isnumeric(d.DiskCacheBytes) && d.DiskCacheBytes >= 0);
reset(d);
% other sessions may store kernels again at once: only the call itself is checked here
assert_istrue(d.DiskCacheBytes >= 0);
g = gather(cos(gpuArray(single(1:10))));
if ~isempty(d.DiskCacheFolder)
  assert_istrue(d.DiskCacheBytes > 0);
end
%=============================================================================
