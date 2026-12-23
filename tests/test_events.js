'use strict';

const assert = require('assert');

// Global FormatDef matching jamovi's analysisui runtime
global.FormatDef = {
    variable: { name: 'variable' },
    term: { name: 'term' }
};

const events = require('../jamovi/js/amossem.events.js');

function createHarness() {
    let customVarCalls = 0;
    let customVarHistory = [];
    let prunedCovCalls = [];
    let factorLabels = [''];
    let structuralLabels = [];

    const state = {
        factors: [{ label: '', vars: [] }],
        obsVars: [],
        groupVar: null,
        pathSupplier: [],
        modSupplier: [],
        covSupplier: [],
        structuralModels: [],
        moderations: [],
        covPairs: []
    };

    const ui = {
        factors: {
            value: () => state.factors,
            setValue: (v) => { state.factors = JSON.parse(JSON.stringify(v)); },
            applyToItems: (_lvl, fn) => {
                state.factors.forEach((f, idx) => {
                    fn({
                        controls: [{
                            value: () => f.label,
                            setValue: (lbl) => { f.label = lbl; factorLabels[idx] = lbl; }
                        }]
                    }, idx);
                });
            }
        },
        obsVars: {
            value: () => state.obsVars,
            setValue: (v) => { state.obsVars = JSON.parse(JSON.stringify(v)); }
        },
        groupVar: {
            value: () => state.groupVar,
            setValue: (v) => { state.groupVar = v; }
        },
        pathSupplier: {
            value: () => state.pathSupplier,
            setValue: (v) => { state.pathSupplier = JSON.parse(JSON.stringify(v)); }
        },
        modSupplier: {
            value: () => state.modSupplier,
            setValue: (v) => { state.modSupplier = JSON.parse(JSON.stringify(v)); }
        },
        covSupplier: {
            value: () => state.covSupplier,
            setValue: (v) => { state.covSupplier = JSON.parse(JSON.stringify(v)); }
        },
        structuralModels: {
            value: () => state.structuralModels,
            setValue: (v) => {
                state.structuralModels = JSON.parse(JSON.stringify(v));
                structuralLabels = new Array(state.structuralModels.length).fill('Outcome');
            },
            applyToItems: (_lvl, fn) => {
                state.structuralModels.forEach((_row, idx) => {
                    fn({
                        controls: [{
                            setPropertyValue: (prop, val) => {
                                if (prop === 'label') structuralLabels[idx] = val;
                            }
                        }]
                    }, idx);
                });
            }
        },
        moderations: {
            value: () => state.moderations,
            setValue: (v) => { state.moderations = JSON.parse(JSON.stringify(v)); }
        },
        covPairs: {
            value: () => state.covPairs,
            setValue: (v) => { state.covPairs = JSON.parse(JSON.stringify(v)); }
        }
    };

    const context = {
        workspace: {},
        cloneArray: (arr, ifNull) => {
            const c = JSON.parse(JSON.stringify(arr === undefined ? null : arr));
            return (c === null && ifNull !== undefined) ? ifNull : c;
        },
        valuesToItems: (values) => values.map((v) => ({ value: v })),
        itemsToValues: (items) => items.map((it) => (it && typeof it === 'object') ? it.value : it),
        checkPairsValue: (ctrl, validValues) => {
            const validSet = new Set(validValues);
            const cur = ctrl.value() || [];
            const next = cur.filter((p) => p && validSet.has(p.i1) && validSet.has(p.i2));
            prunedCovCalls.push({ validValues: validValues.slice(), before: cur.length, after: next.length });
            ctrl.setValue(next);
        },
        // Synchronous cascade mimicking jamovi's optionsview.dataChanged -> supplier.update
        setCustomVariables: (vars) => {
            customVarCalls++;
            customVarHistory.push(vars.map((v) => v.name));
            events.onUpdate_pathSupplier.call(context, ui);
            events.onUpdate_modSupplier.call(context, ui);
            events.onUpdate_covSupplier.call(context, ui);
        }
    };

    const call = (fnName, arg) => events[fnName].call(context, ui, arg);
    return {
        state,
        ui,
        context,
        call,
        getStructuralLabels: () => structuralLabels.slice(),
        getCustomVarCalls: () => customVarCalls,
        getCustomVarHistory: () => customVarHistory.slice(),
        getPrunedCovCalls: () => prunedCovCalls.slice()
    };
}

// 1. Observed-only drag (no active latents) -> zero stack overflow, all suppliers & labels updated
{
    const h = createHarness();
    h.call('update');
    assert.strictEqual(h.state.factors[0].label, 'F1', 'Blank factor label should auto-default to F1');
    const initCustomCalls = h.getCustomVarCalls();

    h.state.obsVars = ['x1', 'm1', 'y1'];
    h.call('onObsVarsChanged');

    assert.deepStrictEqual(h.context.itemsToValues(h.state.pathSupplier), ['x1', 'm1', 'y1']);
    assert.deepStrictEqual(h.context.itemsToValues(h.state.modSupplier), ['x1', 'm1', 'y1']);
    assert.deepStrictEqual(h.context.itemsToValues(h.state.covSupplier), ['x1', 'm1', 'y1']);
    assert.strictEqual(h.state.structuralModels.length, 3);
    assert.deepStrictEqual(h.getStructuralLabels(), ['Outcome: x1 ←', 'Outcome: m1 ←', 'Outcome: y1 ←']);
    assert.strictEqual(h.getCustomVarCalls(), initCustomCalls, 'activeLatents unchanged -> no extra setCustomVariables');
    console.log('[PASS] JS Test 1: Observed-only drag syncs suppliers & labels cleanly.');
}

// 2. Adding 4 latent factors + renaming + obsVars + groupVar preserves predictors by outcome name
{
    const h = createHarness();
    h.state.obsVars = ['x_obs', 'y_obs'];
    h.call('onObsVarsChanged');
    h.state.structuralModels[1] = [['x_obs']]; // y_obs <- x_obs

    const callsBeforeLatents = h.getCustomVarCalls();
    h.state.factors = [
        { label: 'Support', vars: ['s1', 's2'] },
        { label: 'Autonomy', vars: ['w1', 'w2'] },
        { label: 'Engagement', vars: ['e1', 'e2'] },
        { label: 'Performance', vars: ['p1', 'p2'] }
    ];
    h.state.groupVar = 'Group';
    h.call('onFactorChanged');

    assert.strictEqual(h.getCustomVarCalls(), callsBeforeLatents + 1, 'setCustomVariables called once on activeLatents change');
    assert.deepStrictEqual(h.context.itemsToValues(h.state.pathSupplier), ['Support', 'Autonomy', 'Engagement', 'Performance', 'x_obs', 'y_obs']);
    assert.deepStrictEqual(h.context.itemsToValues(h.state.modSupplier), ['Support', 'Autonomy', 'Engagement', 'Performance', 'x_obs', 'y_obs', 'Group']);
    assert.deepStrictEqual(
        h.context.itemsToValues(h.state.covSupplier),
        ['Support', 'Autonomy', 'Engagement', 'Performance', 'x_obs', 'y_obs', 's1', 's2', 'w1', 'w2', 'e1', 'e2', 'p1', 'p2']
    );
    // y_obs is now index 5 -> predictor ['x_obs'] must be preserved!
    assert.deepStrictEqual(h.state.structuralModels[5], [['x_obs']], 'Predictor rows preserved by outcome name');
    assert.strictEqual(h.getStructuralLabels()[5], 'Outcome: y_obs ←');

    // Re-triggering without changing activeLatents must NOT re-emit setCustomVariables
    h.call('onGroupVarChanged');
    assert.strictEqual(h.getCustomVarCalls(), callsBeforeLatents + 1, 'No redundant setCustomVariables call');
    console.log('[PASS] JS Test 2: 4 latents + obsVars + groupVar sync & preserve predictors.');
}

// 3. Self-loop stripping in onChange_structuralModels
{
    const h = createHarness();
    h.state.obsVars = ['x1', 'y1'];
    h.call('onObsVarsChanged');
    h.state.structuralModels = [[['x1'], ['y1']], [['x1'], ['y1']]];
    h.call('onChange_structuralModels');
    assert.deepStrictEqual(h.state.structuralModels, [[['y1']], [['x1']]], 'Self-loops must be stripped');
    console.log('[PASS] JS Test 3: onChange_structuralModels strips self-loops.');
}

// 4. Single-slot overwrite in onModChanged
{
    const h = createHarness();
    h.state.moderations = [
        { predictor: ['a', 'b'], outcome: ['y1', 'y2'], moderator: ['w1', 'w2'] }
    ];
    h.call('onModChanged');
    assert.deepStrictEqual(h.state.moderations, [
        { predictor: ['b'], outcome: ['y2'], moderator: ['w2'] }
    ]);
    console.log('[PASS] JS Test 4: onModChanged enforces single-slot overwrite.');
}

// 5. Removing an observed variable prunes suppliers, structuralModels, and covPairs
{
    const h = createHarness();
    h.state.obsVars = ['x1', 'm1', 'y1'];
    h.call('onObsVarsChanged');
    h.state.structuralModels = [[], [['x1']], [['x1'], ['m1']]];
    h.state.covPairs = [{ i1: 'x1', i2: 'm1' }, { i1: 'x1', i2: 'y1' }];

    h.state.obsVars = ['x1', 'y1'];
    h.call('onObsVarsChanged');

    assert.deepStrictEqual(h.context.itemsToValues(h.state.pathSupplier), ['x1', 'y1']);
    assert.deepStrictEqual(h.state.structuralModels, [[], [['x1']]], 'Removed m1 stripped from y1 predictors');
    assert.deepStrictEqual(h.state.covPairs, [{ i1: 'x1', i2: 'y1' }], 'Stale covPair referencing m1 pruned');
    assert.deepStrictEqual(h.getStructuralLabels(), ['Outcome: x1 ←', 'Outcome: y1 ←']);
    console.log('[PASS] JS Test 5: Removing obsVar prunes suppliers, predictors, and covPairs.');
}

console.log('\n=== ALL 5 AmosSEM JS EVENT TESTS PASSED! ===');
