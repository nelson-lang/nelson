%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(nargin('FFTWwrapper'), 3);
asserts.isequal(nargout('FFTWwrapper'), 1);
%=============================================================================
asserts.istrue(FFTWwrapper('free'));
asserts.istrue(FFTWwrapper('load'));
asserts.isequal(fft([1 0 0 0]), [1 1 1 1]);
%=============================================================================
% a transform loads the library again once it was freed
asserts.istrue(FFTWwrapper('free'));
asserts.isequal(ifft(single([4 0 0 0])), single([1 1 1 1]));
asserts.istrue(ischar(fftw('dwisdom')));
%=============================================================================
