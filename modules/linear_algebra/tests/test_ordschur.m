%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
M = [1 2 3 4; 0 -2 1 1; 0 0 3 -5; 0 0 5 3] + 0.01 * magic(4);
[U, T] = schur(M);
%=============================================================================
[US, TS] = ordschur(U, T, 'lhp');
asserts.isapprox(US * TS * US', M, 1e-12);
asserts.isapprox(US' * US, eye(4), 1e-12);
E = ordeig(TS);
asserts.istrue(real(E(1)) < 0);
asserts.istrue(all(real(E(2:end)) >= 0));
%=============================================================================
[US, TS] = ordschur(U, T, 'rhp');
E = ordeig(TS);
asserts.istrue(all(real(E(1:3)) >= 0));
asserts.istrue(real(E(4)) < 0);
%=============================================================================
[US, TS] = ordschur(U, T, 'udi');
asserts.isapprox(US * TS * US', M, 1e-12);
[US, TS] = ordschur(U, T, 'UDO');
asserts.isapprox(US * TS * US', M, 1e-12);
%=============================================================================
% logical selection: the selected eigenvalues move to the leading block
E = ordeig(T);
[US, TS] = ordschur(U, T, abs(E) < 2);
ES = ordeig(TS);
asserts.isapprox(abs(ES(1)), min(abs(E)), 1e-12);
asserts.isapprox(US * TS * US', M, 1e-12);
%=============================================================================
% clusters: the highest index goes to the upper left corner
[Uc, Tc] = schur(M, 'complex');
Ec = ordeig(Tc);
[~, index] = sort(real(Ec));
clusters = zeros(4, 1);
clusters(index) = 1:4;
[US, TS] = ordschur(Uc, Tc, clusters);
asserts.istrue(norm(US * TS * US' - M, 1) <= 1e-12 * norm(M, 1));
asserts.istrue(issorted(real(ordeig(TS)), 'descend'));
%=============================================================================
% a conjugate pair is kept together in the real Schur form
[US, TS] = ordschur(U, T, [1 2 3 3]);
asserts.isapprox(US * TS * US', M, 1e-12);
asserts.istrue(isreal(TS));
%=============================================================================
US = ordschur(U, T, 'lhp');
asserts.isequal(size(US), [4 4]);
%=============================================================================
asserts.checkerror('ordschur(U, T, ''xyz'')', _('Keyword must be ''lhp'', ''rhp'', ''udi'' or ''udo''.'));
asserts.checkerror('ordschur(U, T, [true false])', _('A logical vector or a real vector of cluster indices with one element per eigenvalue expected.'));
%=============================================================================
