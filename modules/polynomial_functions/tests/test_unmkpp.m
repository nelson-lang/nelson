%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(nargin('unmkpp'), 1);
asserts.isequal(nargout('unmkpp'), 5);
%=============================================================================
pp = mkpp(int16([0; 1; 2]), single([1 0; 2 0; 3 1; 4 1]), int16([2 1]));

[breaks, coefs, pieces, order, dim] = unmkpp(pp);

asserts.isequal(breaks, pp.breaks);
asserts.isequal(size(breaks), [1 3]);
asserts.isequal(class(breaks), 'int16');
asserts.isequal(coefs, pp.coefs);
asserts.isequal(class(coefs), 'single');
asserts.isequal(pieces, pp.pieces);
asserts.isequal(order, pp.order);
asserts.isequal(dim, pp.dim);
asserts.isequal(size(dim), [1 2]);
asserts.isequal(class(dim), 'int16');
asserts.isequal(unmkpp(pp), pp.breaks);
[first, second] = unmkpp(pp);
asserts.isequal(first, pp.breaks);
asserts.isequal(second, pp.coefs);
unmkpp(pp);
%=============================================================================
pp = spline([0 1 2], [1 2 5]);

[breaks, coefs, pieces, order, dim] = unmkpp(pp);

asserts.isequal(breaks, pp.breaks);
asserts.isequal(coefs, pp.coefs);
asserts.isequal(pieces, pp.pieces);
asserts.isequal(order, pp.order);
asserts.isequal(dim, pp.dim);
asserts.isequal(class(breaks), 'double');
asserts.isequal(class(coefs), 'double');
%=============================================================================
complex_coefs = complex(single([1 2; 3 4]), single([5 6; 7 8]));
pp = mkpp([0 1 2], complex_coefs);

[breaks, coefs] = unmkpp(pp);

asserts.isequal(breaks, pp.breaks);
asserts.isequal(coefs, complex_coefs);
asserts.isequal(class(coefs), 'single');
asserts.istrue(~isreal(coefs));
%=============================================================================
plain = struct('form', 'pp', 'breaks', single([0 1]), 'coefs', single([2 3]), ...
  'pieces', int16(1), 'order', int16(2), 'dim', uint8([1 1]));

[breaks, coefs, pieces, order, dim] = unmkpp(plain);

asserts.isequal(breaks, plain.breaks);
asserts.isequal(coefs, plain.coefs);
asserts.isequal(pieces, plain.pieces);
asserts.isequal(order, plain.order);
asserts.isequal(dim, plain.dim);
asserts.isequal(class(pieces), 'int16');
asserts.isequal(class(dim), 'uint8');
%=============================================================================
bad = rmfield(plain, 'coefs');
asserts.checkerror('unmkpp(bad)', _('Piecewise polynomial structure expected.'), 'Nelson:unmkpp:invalidStructure');
bad = plain;
bad.form = "pp";
asserts.checkerror('unmkpp(bad)', _('Piecewise polynomial structure expected.'), 'Nelson:unmkpp:invalidStructure');
bad = plain;
bad.form = 'not-pp';
asserts.checkerror('unmkpp(bad)', _('Piecewise polynomial structure expected.'), 'Nelson:unmkpp:invalidStructure');
bad = [plain plain];
asserts.checkerror('unmkpp(bad)', _('Piecewise polynomial structure expected.'), 'Nelson:unmkpp:invalidStructure');
asserts.checkerror('unmkpp(1)', _('Piecewise polynomial structure expected.'), 'Nelson:unmkpp:invalidStructure');
asserts.checkerror('unmkpp()', _('Not enough input arguments.'));
asserts.checkerror('unmkpp(plain, plain)', _('Too many input arguments.'));
asserts.checkerror('[a, b, c, d, e, f] = unmkpp(plain)', _('Too many output arguments.'));
%=============================================================================
