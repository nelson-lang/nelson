%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% default values, abbreviations and errors
opts = c2dOptions();
asserts.isequal(opts.Method, 'zoh');
asserts.isequal(opts.FitOrder, 'auto');
opts = c2dOptions('Method', 'tus', 'Prewarp', 3);
asserts.isequal(opts.Method, 'tustin');
asserts.isequal(opts.PrewarpFrequency, 3);
asserts.isequal(c2dOptions('Method', 'damped').Method, 'damped');
msg = _('The method ''damped'' is reserved for sparse models. Use ''tustin'' for this model.');
asserts.checkerror("c2d(tf(1, [1 1]), 0.1, 'damped')", msg);
asserts.checkerror("c2d(ss(-1, 1, 1, 0), 0.1, c2dOptions('Method', 'damped'))", msg);
asserts.checkerror("c2dOptions('Foo', 1)", sprintf(_('Unknown option: %s.'), 'Foo'));
asserts.checkerror("c2dOptions('PrewarpFrequency', -1)", sprintf(_('Invalid value for the option %s: %s expected.'), 'PrewarpFrequency', 'nonnegative scalar'));
asserts.checkerror("c2dOptions('Method')", _('Options must be given as pairs of names and values.'));
%=============================================================================
% same result as the prewarp method
sys = tf([1 2], [1 3 5]);
R = c2d(sys, 0.1, c2dOptions('Method', 'tustin', 'PrewarpFrequency', 3));
REF = c2d(sys, 0.1, 'prewarp', 3);
asserts.isapprox(R.Numerator{1}, REF.Numerator{1}, 1e-12);
asserts.isapprox(R.Denominator{1}, REF.Denominator{1}, 1e-12);
%=============================================================================
% least-squares: close to the continuous response, and stable even for a long sample time
sys = tf([1 2], [1 3 5]);
R = c2d(sys, 0.1, 'least-squares');
w = logspace(-1, 1, 50);
asserts.istrue(max(abs(squeeze(freqresp(R, w)) - squeeze(freqresp(sys, w)))) < 1e-2);
asserts.istrue(isstable(c2d(sys, 1, c2dOptions('Method', 'least-squares', 'FitOrder', 3))));
%=============================================================================
% integrator
R = c2d(tf(1, [1 0]), 0.1, 'least-squares');
asserts.isapprox(R.Numerator{1}, [0.05 0.05], 1e-3);
asserts.isapprox(R.Denominator{1}, [1 -1], 1e-10);
%=============================================================================
% fraction of a sample time in the delay: unit gain filter
sys = tf(1, [1 1], 'InputDelay', 0.25);
R = c2d(sys, 0.1, c2dOptions('Method', 'tustin', 'ThiranOrder', 1));
asserts.isapprox(abs(squeeze(freqresp(R, w))), abs(squeeze(freqresp(c2d(tf(1, [1 1]), 0.1, 'tustin'), w))), 1e-10);
%=============================================================================
