%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
skip_testsuite((strcmp(getenv('NELSON_PORTABLE_TEST_RUN'), '1') || iswasm()), ...
  'Dynamic gateway loading is not available in the static portable runtime.');
%=============================================================================
% unloading the gateway may unload the library state: fft must load it again
gateway_path = modulepath('fftw', 'builtin');
removegateway(gateway_path);
addgateway(gateway_path, 'auto');
asserts.isequal(fft([1 0 0 0]), [1 1 1 1]);
removegateway(gateway_path);
addgateway(gateway_path, 'loaded');
asserts.isequal(ifft(single([4 0 0 0])), single([1 1 1 1]));
x = sin(1:64);
asserts.isapprox(real(ifft(fft(x))), x, 1e-12);
%=============================================================================
