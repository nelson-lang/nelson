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
% <--SEQUENTIAL TEST REQUIRED-->
% <--C CPP COMPILER REQUIRED-->
%=============================================================================
% FMU clocks (FMI 3.0). The test FMU, built from source, has a periodic input
% clock tick (interval 0.2 s), a triggered input clock trig, an output clock
% every2 (every second tick), a Float64 input u and outputs acc / count
% clocked by tick, an output trigCount clocked by trig, the time y, a Binary
% input / output pair (binOut = every byte of binIn plus one) and a String
% input tag / output label clocked by tick (label = '<tag>:<count>'). Its
% clocked variables are only reachable in Event Mode. It runs with
% Co-Simulation (Event Mode), Scheduled Execution and Model Exchange.
%=============================================================================
fmiReady = false;
try
  fmiReady = nelson.nflow.internal.fmiAvailable();
catch
end
skip_testsuite(~fmiReady, 'nflow_fmi runtime not available');
work = [tempname(), '_fmu_clocks'];
mkdir(work);
fixture = [modulepath('nflow_fmi', 'root'), '/tests/fixtures/clocked'];
srcFmu = [work, '/clocked_src.fmu'];
zip(srcFmu, {'modelDescription.xml', 'sources'}, fixture);
stage = [work, '/stage'];
mkdir([stage, '/resources']);
fmu = [stage, '/resources/clocked.fmu'];
NFlow.fmi.build(srcFmu, fmu);
%=============================================================================
% Inspection reports the clock attributes and the clocks of the variables.
j = jsondecode(nelson.nflow.internal.fmiInspectJson(fmu));
assert_istrue(j.scheduledExecution);
vars = j.variables;
if ~iscell(vars)
  vars = num2cell(vars);
end
byName = @(n) vars{find(cellfun(@(v) strcmp(v.name, n), vars), 1)};
tick = byName('tick');
assert_isequal(tick.intervalVariability, 'constant');
assert_isequal(tick.intervalDecimal, 0.2);
assert_isequal(byName('trig').intervalVariability, 'triggered');
assert_isequal(byName('count').clocks, 1);
assert_isequal(byName('trigCount').clocks, 2);
%=============================================================================
% The periodic input clock has no port; the triggered clock is an input, the
% output clock an output.
blk = NFlow.fmi.toBlock(fmu);
assert_isequal(blk.defaultParams.inputNames, {'trig', 'u', 'binIn', 'tag'});
assert_isequal(blk.defaultParams.outputNames, {'every2', 'acc', 'count', 'trigCount', 'y', 'binOut', 'label'});
assert_isequal(blk.defaultParams.outputDataTypes, {'double', 'double', 'double', 'double', 'double', 'string', 'string'});
% Model Exchange sizing: one state, no event indicator, one surface per input clock.
assert_isequal(blk.defaultParams.numContinuousStates, 1);
assert_isequal(blk.defaultParams.numEventIndicators, 0);
assert_isequal(blk.defaultParams.numClockSurfaces, 2);
assert_isfalse(isfield(blk.defaultParams, 'interfaceType'));
%=============================================================================
% Diagram: trig rises at t = 0.4 (step at 0.35), u = 2, binIn = 0x0a 0x0b,
% tag = 'a'.
names = blk.defaultParams.outputNames;
d = struct();
d.blocks = {...
  struct('id', 'trig', 'type', 'Step', 'inputs', 0, 'outputs', 1, 'params', struct('Time', 0.35)), ...
  struct('id', 'u', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 2)), ...
  struct('id', 'b', 'type', 'stringConstant', 'inputs', 0, 'outputs', 1, 'params', struct('String', '0a0b')), ...
  struct('id', 'tg', 'type', 'stringConstant', 'inputs', 0, 'outputs', 1, 'params', struct('String', 'a')), ...
  struct('id', 'f', 'type', 'fmu', 'inputs', 4, 'outputs', 7, 'params', blk.defaultParams)};
d.connections = {struct('from', 'trig', 'to', 'f', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'u', 'to', 'f', 'fromIndex', 0, 'toIndex', 1), ...
  struct('from', 'b', 'to', 'f', 'fromIndex', 0, 'toIndex', 2), ...
  struct('from', 'tg', 'to', 'f', 'fromIndex', 0, 'toIndex', 3)};
for k = 1:numel(names)
  d.blocks{end + 1} = struct('id', ['w', int2str(k)], 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', ['nflow_clk_', names{k}], 'SaveFormat', 'Array'));
  d.connections{end + 1} = struct('from', 'f', 'to', ['w', int2str(k)], 'fromIndex', k - 1, 'toIndex', 0);
end
d.sampleTime = 0.1; d.duration = 1; d.solver = 'discrete'; d.variables = struct();
% tick ticks at 0, 0.2, ..., 1.0; a clocked output holds its value between
% ticks; every2 is 1 over the step it ticked in; trig ticks at the step that
% sees its rising edge.
expected = struct();
expected.every2 = [0 0 1 0 0 0 1 0 0 0 1];
expected.count = [1 1 2 2 3 3 4 4 5 5 6];
expected.acc = 2 * expected.count;
expected.trigCount = [0 0 0 0 0 1 1 1 1 1 1];
for itf = {'coSimulation', 'scheduledExecution'}
  dk = d;
  dk.blocks{5}.params.interfaceType = itf{1};
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(dk)));
  assert_isequal(r.status, 'done');
  got = struct();
  for k = 1:numel(names)
    got.(names{k}) = evalin('base', ['nflow_clk_', names{k}]);
    evalin('base', ['clear(''nflow_clk_', names{k}, ''')']);
  end
  assert_isequal(got.every2(:)', expected.every2);
  assert_isequal(got.count(:)', expected.count);
  assert_isequal(got.acc(:)', expected.acc);
  assert_isequal(got.trigCount(:)', expected.trigCount);
  assert_istrue(all(got.binOut == "0b0c"));
  % The clocked String variables are exchanged in Event Mode at the ticks.
  assert_isequal(string(got.label(:)'), "a:" + string(expected.count));
  if strcmp(itf{1}, 'coSimulation')
    % Co-Simulation steps the time; Scheduled Execution has no doStep and
    % the time is the one of the last activation.
    assert_isapprox(got.y(:)', 0:0.1:1, 1e-12);
  else
    assert_isapprox(got.y(:)', [0 0 0.2 0.2 0.4 0.4 0.6 0.6 0.8 0.8 1], 1e-12);
  end
end
%=============================================================================
% A communication step of 0.3 s does not divide the 0.2 s interval: the step
% is split at each tick, so every tick counts (two ticks, at 0.4 and 0.6, fall
% in the step that ends at 0.6). Over the 11 communication points 0:0.3:3,
% the count at t is the number of ticks in [0, t].
d3 = d;
d3.sampleTime = 0.3;
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d3)));
assert_isequal(r.status, 'done');
got = struct();
for k = 1:numel(names)
  got.(names{k}) = evalin('base', ['nflow_clk_', names{k}]);
  evalin('base', ['clear(''nflow_clk_', names{k}, ''')']);
end
c = floor(1.5 * (0:10) + 1e-9) + 1;
assert_isequal(c(1:5), [1 2 4 5 7]);
assert_isequal(got.count(:)', c);
assert_isequal(got.acc(:)', 2 * c);
% every2 is 1 at a point whose step saw an even count.
e2 = [0, arrayfun(@(k) double(any(mod(c(k) + 1:c(k + 1), 2) == 0)), 1:10)];
assert_isequal(got.every2(:)', e2);
assert_isapprox(got.y(:)', 0:0.3:3, 1e-12);
assert_isequal(string(got.label(:)'), "a:" + string(c));
%=============================================================================
% Model Exchange: the FMU joins the diagram solver. Each input clock is a
% zero-crossing surface: the solver stops at each tick of tick and at the
% rising edge of trig (0.35), where the clocks tick in Event Mode. Text
% variables have no port with Model Exchange.
pm = struct('path', blk.defaultParams.path, 'numInputs', 2, 'inputNames', {{'trig', 'u'}}, ...
  'numOutputs', 5, 'outputNames', {{'every2', 'acc', 'count', 'trigCount', 'y'}}, ...
  'numContinuousStates', 1, 'numEventIndicators', 0, 'numClockSurfaces', 2);
dm = struct();
dm.blocks = {d.blocks{1}, d.blocks{2}, ...
  struct('id', 'f', 'type', 'fmuMe', 'inputs', 2, 'outputs', 5, 'params', pm)};
dm.connections = {d.connections{1}, d.connections{2}};
meNames = pm.outputNames;
for k = 1:numel(meNames)
  dm.blocks{end + 1} = struct('id', ['w', int2str(k)], 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', ['nflow_clk_', meNames{k}], 'SaveFormat', 'Array'));
  dm.connections{end + 1} = struct('from', 'f', 'to', ['w', int2str(k)], 'fromIndex', k - 1, 'toIndex', 0);
end
dm.sampleTime = 0.1; dm.duration = 1; dm.solver = 'ode45'; dm.variables = struct();
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(dm)));
assert_isequal(r.status, 'done');
got = struct();
for k = 1:numel(meNames)
  got.(meNames{k}) = evalin('base', ['nflow_clk_', meNames{k}]);
  evalin('base', ['clear(''nflow_clk_', meNames{k}, ''')']);
end
assert_isequal(got.count(:)', expected.count);
assert_isequal(got.acc(:)', expected.acc);
assert_isequal(got.every2(:)', expected.every2);
% trig ticks at the located edge (0.35), seen from the next output point.
assert_isequal(got.trigCount(:)', [0 0 0 0 1 1 1 1 1 1 1]);
% y integrates dy/dt = 1; each located event restarts the solver 1e-9 past it.
assert_istrue(max(abs(got.y(:)' - (0:0.1:1))) < 1e-7);
% A Model Exchange block whose clock surfaces are not declared is refused.
dm2 = dm;
dm2.blocks{3}.params = rmfield(pm, 'numClockSurfaces');
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(dm2)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'numClockSurfaces'));
for k = 1:numel(meNames)
  evalin('base', ['clear(''nflow_clk_', meNames{k}, ''')']);
end
%=============================================================================
% Model Exchange without continuous state: the same FMU built with
% CLOCKED_NO_STATE (y is then the time). The variable-step solver integrates
% a placeholder state and still stops at the clock surfaces. The tick at the
% start time happens at the initial event, before the first output point, so
% a block downstream of the FMU (a gain on count) sees it at t = 0.
ns = [work, '/nostate'];
mkdir([ns, '/sources']);
copyfile([fixture, '/sources/clocked.c'], [ns, '/sources/clocked.c']);
copyfile([fixture, '/sources/buildDescription.xml'], [ns, '/sources/buildDescription.xml']);
md = fileread([fixture, '/modelDescription.xml']);
md = regexprep(md, '\s*<Float64 name="der\(y\)"[^>]*/>', '');
md = regexprep(md, '\s*<ContinuousStateDerivative[^>]*/>', '');
filewrite([ns, '/modelDescription.xml'], md);
bd = fileread([ns, '/sources/buildDescription.xml']);
bd = strrep(bd, '<SourceFile name="clocked.c"/>', ...
  '<SourceFile name="clocked.c"/><PreprocessorDefinition name="CLOCKED_NO_STATE"/>');
filewrite([ns, '/sources/buildDescription.xml'], bd);
nsSrc = [work, '/clocked_nostate_src.fmu'];
zip(nsSrc, {'modelDescription.xml', 'sources'}, ns);
nsFmu = [stage, '/resources/clocked_nostate.fmu'];
NFlow.fmi.build(nsSrc, nsFmu);
blk0 = NFlow.fmi.toBlock(nsFmu);
assert_isequal(blk0.defaultParams.numContinuousStates, 0);
assert_isequal(blk0.defaultParams.numClockSurfaces, 2);
pm0 = pm;
pm0.path = blk0.defaultParams.path;
pm0.numContinuousStates = 0;
dn = dm;
dn.blocks{3}.params = pm0;
dn.blocks{end + 1} = struct('id', 'k10', 'type', 'Gain', 'inputs', 1, 'outputs', 1, 'params', struct('Gain', 10));
dn.blocks{end + 1} = struct('id', 'wk', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
  'params', struct('VariableName', 'nflow_clk_count10', 'SaveFormat', 'Array'));
dn.blocks = [dn.blocks(end - 1:end), dn.blocks(1:end - 2)];
dn.connections{end + 1} = struct('from', 'f', 'to', 'k10', 'fromIndex', 2, 'toIndex', 0);
dn.connections{end + 1} = struct('from', 'k10', 'to', 'wk', 'fromIndex', 0, 'toIndex', 0);
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(dn)));
assert_isequal(r.status, 'done');
got = struct();
for k = 1:numel(meNames)
  got.(meNames{k}) = evalin('base', ['nflow_clk_', meNames{k}]);
  evalin('base', ['clear(''nflow_clk_', meNames{k}, ''')']);
end
count10 = evalin('base', 'nflow_clk_count10');
evalin('base', 'clear(''nflow_clk_count10'')');
assert_isequal(got.count(:)', expected.count);
assert_isequal(got.acc(:)', expected.acc);
assert_isequal(got.every2(:)', expected.every2);
assert_isequal(got.trigCount(:)', [0 0 0 0 1 1 1 1 1 1 1]);
assert_isequal(count10(:)', 10 * expected.count);
assert_isapprox(got.y(:)', 0:0.1:1, 1e-12);
%=============================================================================
% A periodic input clock cannot be a port.
d2 = d;
d2.blocks{5}.params.inputNames = {'tick', 'u', 'binIn', 'tag'};
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d2)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'periodic clock'));
for k = 1:numel(names)
  evalin('base', ['clear(''nflow_clk_', names{k}, ''')']);
end
%=============================================================================
% SSP 2.0: a component with the ScheduledExecution implementation becomes an
% fmu block run with that interface; export keeps the implementation, the
% clock connectors and the clocks of the clocked connectors.
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon"'];
ssd = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="2.0" name="clksys" ', NS, '>', newline, ...
  '<ssd:System name="clksys">', ...
  '<ssd:Connectors><ssd:Connector name="count" kind="output"><ssc:Int32/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:Elements>', ...
  '<ssd:Component name="C" source="resources/clocked.fmu" type="application/x-fmu-sharedlibrary" ', ...
  'implementation="ScheduledExecution">', ...
  '<ssd:Connectors>', ...
  '<ssd:Connector name="count" kind="output"><ssc:Int32/><ssd:Clock name="tick"/></ssd:Connector>', ...
  '</ssd:Connectors>', ...
  '</ssd:Component></ssd:Elements>', ...
  '<ssd:Connections>', ...
  '<ssd:Connection startElement="C" startConnector="count" endConnector="count"/>', ...
  '</ssd:Connections>', ...
  '</ssd:System>', newline, ...
  '<ssd:DefaultExperiment startTime="0" stopTime="1"/>', newline, ...
  '</ssd:SystemStructureDescription>', newline];
fid = fopen([stage, '/SystemStructure.ssd'], 'wt');
fwrite(fid, ssd);
fclose(fid);
sspFile = [work, '/clksys.ssp'];
zip(sspFile, {[stage, '/SystemStructure.ssd'], [stage, '/resources']}, [stage, '/']);
[p, report] = NFlow.ssp.import(sspFile, work);
assert_istrue(~any(strcmp({report.level}, 'error')));
assert_istrue(~any(strcmp({report.code}, 'scheduledExecution')));
model = jsondecode(fileread(p));
blocks = model.blocks;
if ~iscell(blocks)
  blocks = num2cell(blocks);
end
fb = blocks{find(cellfun(@(b) strcmp(b.type, 'fmu'), blocks), 1)};
assert_isequal(fb.params.interfaceType, 'scheduledExecution');
% The component declares no input connector: the FMU inputs get no port and
% keep their start values.
assert_isequal(fb.params.numInputs, 0);
assert_istrue(isempty(fb.params.inputNames));
out = sim(p);
clog = out.logsout(find(strcmp({out.logsout.name}, 'count'), 1));
assert_isequal(max(clog.values(:)), 6);
sspOut = [work, '/clksys_out.ssp'];
NFlow.ssp.export(p, sspOut);
unzip(sspOut, [work, '/out']);
text = fileread([work, '/out/SystemStructure.ssd']);
assert_istrue(contains(text, 'implementation="ScheduledExecution"'));
assert_istrue(~isempty(regexp(text, ...
  '<ssd:Connector name="tick" kind="input">\s*<ssc:Clock intervalVariability="constant" intervalDecimal="0.2"/>', 'once')));
assert_istrue(~isempty(regexp(text, ...
  '<ssd:Connector name="count" kind="output">\s*<ssc:Int32/>\s*<ssd:Clock name="tick"/>', 'once')));
[p2, report2] = NFlow.ssp.import(sspOut, work, 'Name', 'clksys_again');
assert_istrue(~any(strcmp({report2.level}, 'error')));
out2 = sim(p2);
clog = out2.logsout(find(strcmp({out2.logsout.name}, 'count'), 1));
assert_isequal(max(clog.values(:)), 6);
%=============================================================================
rmdir(work, 's');
%=============================================================================
