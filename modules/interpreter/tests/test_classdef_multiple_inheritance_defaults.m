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
path_test = [modulepath('interpreter', 'tests'), '/classdef'];
addpath(path_test);
%=============================================================================
% Multiple inheritance: an explicit superclass constructor call must not drop
% the property defaults contributed by the other superclass. Here the child
% calls only the first base constructor; the second base default must remain.
c = ClassdefMIDefaultChild(7);
asserts.isequal(c.x, 7);
asserts.isequal(c.color, "red");
%=============================================================================
% Single inheritance with an implicit (default) constructor still applies the
% base default.
d = ClassdefMIDefaultSingle();
asserts.isequal(d.color, "red");
%=============================================================================
% Swapped superclass order: the base whose constructor is not called is now
% listed first, and its default must still be applied.
s = ClassdefMIDefaultSwapped(5);
asserts.isequal(s.x, 5);
asserts.isequal(s.color, "red");
%=============================================================================
% The derived class's own property default must survive an explicit superclass
% constructor call alongside the other base default.
o = ClassdefMIDefaultOwn(3);
asserts.isequal(o.x, 3);
asserts.isequal(o.own, "self");
asserts.isequal(o.color, "red");
%=============================================================================
% Explicitly calling both superclass constructors must combine their state
% rather than letting the last call discard the first one's.
b = ClassdefMIDefaultBothCalls(9);
asserts.isequal(b.x, 9);
asserts.isequal(b.color, "red");
%=============================================================================
