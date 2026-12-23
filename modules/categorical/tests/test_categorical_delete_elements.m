%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
A = categorical({'a', 'b', 'c'});
B = A;
B(2) = [];
asserts.isequal(B, A([1 3]));
s.a = A;
s.a(2) = [];
asserts.isequal(s.a, A([1 3]));
%=============================================================================
% only a literal [] deletes
msg = _('Invalid categorical assignment.');
asserts.checkerror('e = []; B = categorical({''a'', ''b''}); B(2) = e;', msg);
asserts.checkerror('B = categorical({''a'', ''b''}); B(2) = zeros(0, 0);', msg);
asserts.checkerror('B = categorical({''a'', ''b''}); B(2) = zeros(1, 0);', msg);
asserts.checkerror('e = []; s.a = categorical({''a'', ''b''}); s.a(2) = e;', msg);
%=============================================================================
