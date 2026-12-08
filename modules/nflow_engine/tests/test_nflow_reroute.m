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
%=============================================================================
% Programmatic reroute: nflow_reroute recomputes the wire routes of
% a (sub)system with the router and stores its route on each connection, as
% the 'points' of the file format ([x, y] rows).
%=============================================================================
bdclose('all');
new_system('rr');
add_block('nflow/source/Sin', 'rr/S');
add_block('nflow/math/Gain', 'rr/G');
add_line('rr', 'S/1', 'G/1');
% Arrange then route.
nflow_layout('rr');
nflow_reroute('rr');
%=============================================================================
% Persist and inspect: the connection now carries a route.
f = [tempname(), '.nflow'];
save_system('rr', f);
m = jsondecode(fileread(f));
c = m.connections;
if iscell(c)
  c1 = c{1};
else
  c1 = c(1);
end
assert_istrue(isfield(c1, 'points'));
assert_isfalse(isfield(c1, 'waypoints'));
assert_isequal(size(c1.points, 2), 2);
assert_istrue(size(c1.points, 1) >= 2);
bdclose('all');
rmfile(f);
%=============================================================================
% An unknown system path is rejected.
new_system('rr2');
assert_checkerror('nflow_reroute(''rr2/Nope'')', _('No block named ''Nope''.'));
bdclose('all');
%=============================================================================
