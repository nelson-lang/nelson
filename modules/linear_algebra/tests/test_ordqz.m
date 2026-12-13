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
A = [0 1 0 0; -1 0 0 0; 0 0 2 1; 0 0 0 3];
B = eye(4) + 0.1 * magic(4);
%=============================================================================
[AA, BB, Q, Z] = qz(A, B, 'real');
[AAS, BBS, QS, ZS] = ordqz(AA, BB, Q, Z, 'udi');
asserts.isapprox(QS * A * ZS, AAS, 1e-12);
asserts.isapprox(QS * B * ZS, BBS, 1e-12);
asserts.isapprox(QS * QS', eye(4), 1e-12);
asserts.isapprox(ZS * ZS', eye(4), 1e-12);
E = ordeig(AAS, BBS);
asserts.istrue(all(abs(E(1:2)) < 1));
asserts.istrue(all(abs(E(3:4)) >= 1));
asserts.istrue(isreal(AAS));
%=============================================================================
[AA, BB, Q, Z] = qz(A, B);
[AAS, BBS, QS, ZS] = ordqz(AA, BB, Q, Z, 'rhp');
asserts.isapprox(QS * A * ZS, AAS, 1e-12);
asserts.isapprox(QS * B * ZS, BBS, 1e-12);
E = ordeig(AAS, BBS);
asserts.istrue(all(real(E(1:2)) >= 0));
asserts.istrue(all(real(E(3:4)) < 0));
%=============================================================================
[AAS, BBS, QS, ZS] = ordqz(AA, BB, Q, Z, 'lhp');
E = ordeig(AAS, BBS);
asserts.istrue(all(real(E(1:2)) < 0));
%=============================================================================
select = abs(ordeig(AA, BB)) > 5;
[AAS, BBS, QS, ZS] = ordqz(AA, BB, Q, Z, select);
E = ordeig(AAS, BBS);
asserts.istrue(abs(E(1)) > 5);
asserts.isapprox(QS * A * ZS, AAS, 1e-12);
%=============================================================================
[AAS, BBS, QS, ZS] = ordqz(AA, BB, Q, Z, [1 3 2 4]);
asserts.isapprox(QS * A * ZS, AAS, 1e-12);
asserts.isapprox(QS * B * ZS, BBS, 1e-12);
%=============================================================================
AAS = ordqz(AA, BB, Q, Z, 'udo');
asserts.isequal(size(AAS), [4 4]);
asserts.checkerror('ordqz(AA, BB, Q, Z, ''abc'')', _('Keyword must be ''lhp'', ''rhp'', ''udi'' or ''udo''.'));
%=============================================================================
