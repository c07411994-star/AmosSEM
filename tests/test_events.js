'use strict';

const assert = require('assert');

// Global FormatDef matching jamovi's analysisui runtime
global.FormatDef = {
    variable: { name: 'variable' },
    term: { name: 'term' }
};

let checkPairsLog = [];

// Under jamovi jus: '3.0', utils is injected ONLY as a lexical global (NOT on View `this`/`context`).
global.utils = {
    // Mirror real jamovi utils.clone: JSON.parse(JSON.stringify(obj)) throws SyntaxError on undefined!
    clone: (obj, ifNull) => {
        let c = JSON.parse(JSON.stringify(obj));
        if (c === null && ifNull !== undefined) return ifNull;
        return c;
    },
    valuesToItems: (values) => values.map((v) => ({ value: v })),
    itemsToValues: (items) => items.map((it) => (it && typeof it === 'object') ? it.value : it),
    // Mirror real jamovi actions.ts checkPairsValue: sets removed side to null, leaving half-blank rows!
    checkPairsValue: (ctrl, validValues) => {
        const validSet = new Set(validValues);
        const cur = ctrl.value() || [];
        let changed = false;
        const next = [];
        for (let i = 0; i < cur.length; i++) {
            const p = cur[i];
            if (!p) continue;
            const i1 = validSet.has(p.i1) ? p.i1 : null;
            const i2 = validSet.has(p.i2) ? p.i2 : null;
            if (i1 !== p.i1 || i2 !== p.i2) changed = true;
            if (i1 === null && i2 === null) {
                changed = true;
            } else {
                next.push({ i1, i2 });
            }
        }
        checkPairsLog.push({ validValues: validValues.slice(), before: cur.length, after: next.length });
        if (changed) {
            ctrl.setValue(next);
        }
    }
};

const events = require('../jamovi/js/easysem.events.js');

function createHarness() {
    let customVarCalls = 0;
    let customVarHistory = [];
    let structuralSetCalls = 0;
    let medSupplierSetCalls = 0;
    let modSupplierSetCalls = 0;
    let factorLabels = [''];
    let structuralLabels = [];

    const state = {
        factors: [{ label: '', vars: [] }],
        obsVars: [],
        groupVar: null,
        pathSupplier: [],
        medSupplier: [],
        modSupplier: [],
        covSupplier: [],
        structuralModels: [],
        mediations: [],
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
        medSupplier: {
            value: () => state.medSupplier,
            setValue: (v) => {
                medSupplierSetCalls++;
                state.medSupplier = JSON.parse(JSON.stringify(v));
            }
        },
        modSupplier: {
            value: () => state.modSupplier,
            setValue: (v) => {
                modSupplierSetCalls++;
                state.modSupplier = JSON.parse(JSON.stringify(v));
            }
        },
        covSupplier: {
            value: () => state.covSupplier,
            setValue: (v) => { state.covSupplier = JSON.parse(JSON.stringify(v)); }
        },
        structuralModels: {
            value: () => state.structuralModels,
            setValue: (v) => {
                structuralSetCalls++;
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
        mediations: {
            value: () => state.mediations,
            setValue: (v) => { state.mediations = JSON.parse(JSON.stringify(v)); }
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

    // Strict jus: '3.0' View context: NO valuesToItems, itemsToValues, checkPairsValue, clone, or cloneArray!
    const context = {
        workspace: {},
        // Synchronous cascade mimicking jamovi's optionsview.dataChanged -> supplier.update
        setCustomVariables: (vars) => {
            customVarCalls++;
            customVarHistory.push(vars.map((v) => v.name));
            events.onUpdate_pathSupplier.call(context, ui);
            events.onUpdate_medSupplier.call(context, ui);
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
        getStructuralSetCalls: () => structuralSetCalls,
        getMedSupplierSetCalls: () => medSupplierSetCalls,
        getModSupplierSetCalls: () => modSupplierSetCalls,
        getCustomVarCalls: () => customVarCalls,
        getCustomVarHistory: () => customVarHistory.slice()
    };
}

// 1. Observed-only drag in jus: '3.0' (utils only on global, undefined-safe clone)
{
    const h = createHarness();
    // Simulate jamovi returning undefined before option initializes
    h.state.mediations = undefined;
    h.state.moderations = undefined;
    h.call('update');
    assert.strictEqual(h.state.factors[0].label, 'F1', 'Blank factor label should auto-default to F1');
    const initCustomCalls = h.getCustomVarCalls();

    h.state.obsVars = ['x1', 'm1', 'y1'];
    h.call('onObsVarsChanged');

    assert.deepStrictEqual(global.utils.itemsToValues(h.state.pathSupplier), ['x1', 'm1', 'y1']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.medSupplier), ['x1', 'm1', 'y1']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.modSupplier), ['x1', 'm1', 'y1']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.covSupplier), ['x1', 'm1', 'y1']);
    assert.strictEqual(h.state.structuralModels.length, 3);
    assert.deepStrictEqual(h.getStructuralLabels(), ['Outcome: x1 ←', 'Outcome: m1 ←', 'Outcome: y1 ←']);
    assert.strictEqual(h.getCustomVarCalls(), initCustomCalls, 'activeLatents unchanged -> no extra setCustomVariables');
    console.log('[PASS] JS Test 1: Observed-only drag syncs all 4 suppliers & labels under jus: 3.0.');
}

// 2. Adding a new latent does NOT steal predictors from existing outcomes
{
    const h = createHarness();
    h.state.factors = [{ label: 'F1', vars: ['x1', 'x2'] }];
    h.state.obsVars = ['Y'];
    h.call('onFactorChanged');
    // Set Y <- F1 (modelVars = ['F1', 'Y'])
    h.state.structuralModels = [[], [['F1']]];

    const callsBefore = h.getCustomVarCalls();
    // Add F2 -> modelVars becomes ['F1', 'F2', 'Y']
    // Index 1 was previously 'Y' with predictor [['F1']]. F2 MUST start as [], NOT steal [['F1']]!
    h.state.factors = [
        { label: 'F1', vars: ['x1', 'x2'] },
        { label: 'F2', vars: ['m1', 'm2'] }
    ];
    h.state.groupVar = 'Group';
    h.call('onFactorChanged');

    assert.strictEqual(h.getCustomVarCalls(), callsBefore + 1, 'setCustomVariables called once on activeLatents change');
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.pathSupplier), ['F1', 'F2', 'Y']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.medSupplier), ['F1', 'F2', 'Y']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.modSupplier), ['F1', 'F2', 'Y', 'Group']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.covSupplier), ['F1', 'F2', 'Y', 'x1', 'x2', 'm1', 'm2']);
    assert.deepStrictEqual(h.state.structuralModels, [[], [], [['F1']]], 'New latent F2 must start empty and Y must keep F1');
    assert.deepStrictEqual(h.getStructuralLabels(), ['Outcome: F1 ←', 'Outcome: F2 ←', 'Outcome: Y ←']);

    // Re-triggering without changing activeLatents must NOT re-emit setCustomVariables
    h.call('onGroupVarChanged');
    assert.strictEqual(h.getCustomVarCalls(), callsBefore + 1, 'No redundant setCustomVariables call');
    console.log('[PASS] JS Test 2: Adding a new latent does not steal predictors from existing outcomes.');
}

// 3. Renaming F1 -> Support preserves references in structuralModels, mediations, moderations, covPairs
{
    const h = createHarness();
    h.state.factors = [
        { label: 'F1', vars: ['s1', 's2'] },
        { label: 'M1', vars: ['m1', 'm2'] }
    ];
    h.state.obsVars = ['Y', 'W'];
    h.call('onFactorChanged');

    // Configure references to F1 across all 4 downstream structures
    // modelVars = ['F1', 'M1', 'Y', 'W']
    h.state.structuralModels = [[['W']], [['F1']], [['F1'], ['M1']], []];
    h.state.mediations = [
        { predictor: [['F1']], mediator: [['M1']], outcome: [['Y']] }
    ];
    h.state.moderations = [
        { predictor: [['F1']], outcome: [['Y']], moderator: [['W']] }
    ];
    h.state.covPairs = [
        { i1: 'F1', i2: 'W' },
        { i1: 's1', i2: 's2' }
    ];

    // Simulate user clearing F1 mid-typing (must NOT snap back or prune F1!)
    h.state.factors[0].label = '';
    h.call('onFactorNameChange');
    assert.strictEqual(h.state.factors[0].label, '', 'Clearing factor name mid-typing must not snap back to F1');
    assert.deepStrictEqual(h.state.structuralModels[1], [['F1']], 'Mid-typing clear must not prune F1 references');

    // Now user finishes typing 'Support'
    h.state.factors[0].label = 'Support';
    h.call('onFactorNameChange');

    assert.deepStrictEqual(global.utils.itemsToValues(h.state.pathSupplier), ['Support', 'M1', 'Y', 'W']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.medSupplier), ['Support', 'M1', 'Y', 'W']);
    // structuralModels: Support keeps its predictor ['W'], M1 keeps ['Support'], Y keeps ['Support', 'M1']
    assert.deepStrictEqual(h.state.structuralModels, [[['W']], [['Support']], [['Support'], ['M1']], []]);
    assert.deepStrictEqual(h.state.mediations, [
        { predictor: [['Support']], mediator: [['M1']], outcome: [['Y']] }
    ]);
    assert.deepStrictEqual(h.state.moderations, [
        { predictor: [['Support']], outcome: [['Y']], moderator: [['W']] }
    ]);
    assert.deepStrictEqual(h.state.covPairs, [
        { i1: 'Support', i2: 'W' },
        { i1: 's1', i2: 's2' }
    ]);
    assert.strictEqual(h.getStructuralLabels()[0], 'Outcome: Support ←');
    console.log('[PASS] JS Test 3: Renaming F1 -> Support preserves all downstream references.');
}

// 4. onMedChanged keeps multi-mediator parallel array, enforces single-slot X/Y, strips self-matches
{
    const h = createHarness();
    h.state.obsVars = ['X1', 'X2', 'M1', 'M2', 'Y1', 'Y2'];
    h.call('onObsVarsChanged');

    h.state.mediations = [
        // Parallel mediation with single-slot overwrite on X & Y, plus invalid M matching X2/Y2 & duplicate M1
        {
            predictor: [['X1'], ['X2']],
            mediator: [['M1'], ['X2'], ['M2'], ['Y2'], ['M1']],
            outcome: [['Y1'], ['Y2']]
        },
        // Self-match X == Y should clear outcome, and strip X from mediator
        {
            predictor: [['X1']],
            mediator: [['M1'], ['X1']],
            outcome: [['X1']]
        }
    ];
    h.call('onMedChanged');

    assert.deepStrictEqual(h.state.mediations, [
        {
            predictor: [['X2']],
            mediator: [['M1'], ['M2']],
            outcome: [['Y2']]
        },
        {
            predictor: [['X1']],
            mediator: [['M1']],
            outcome: []
        }
    ]);
    console.log('[PASS] JS Test 4: onMedChanged preserves parallel M, enforces single-slot X/Y, strips self-matches.');
}

// 5. onModChanged single-slot overwrite with real nested term arrays [['a'], ['b']] + self-match stripping
{
    const h = createHarness();
    h.state.moderations = [
        { predictor: [['a'], ['b']], outcome: [['y1'], ['y2']], moderator: [['w1'], ['w2']] },
        { predictor: [['x1']], outcome: [['x1']], moderator: [['x1']] }
    ];
    h.call('onModChanged');

    assert.deepStrictEqual(h.state.moderations, [
        { predictor: [['b']], outcome: [['y2']], moderator: [['w2']] },
        { predictor: [['x1']], outcome: [], moderator: [] }
    ]);
    console.log('[PASS] JS Test 5: onModChanged handles nested term arrays and strips self-matches.');
}

// 6. Removing variable prunes suppliers, structuralModels, mediations, moderations, and half-null covPairs
{
    const h = createHarness();
    h.state.obsVars = ['x1', 'm1', 'm2', 'y1', 'w1'];
    h.call('onObsVarsChanged');
    h.state.structuralModels = [[], [['x1']], [['x1']], [['x1'], ['m1']], []];
    h.state.mediations = [
        { predictor: [['x1']], mediator: [['m1'], ['m2']], outcome: [['y1']] }
    ];
    h.state.moderations = [
        { predictor: [['x1']], outcome: [['y1']], moderator: [['m1']] }
    ];
    h.state.covPairs = [
        { i1: 'x1', i2: 'm1' },
        { i1: 'x1', i2: 'y1' }
    ];

    // Remove m1 from obsVars
    h.state.obsVars = ['x1', 'm2', 'y1', 'w1'];
    h.call('onObsVarsChanged');

    assert.deepStrictEqual(global.utils.itemsToValues(h.state.pathSupplier), ['x1', 'm2', 'y1', 'w1']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.medSupplier), ['x1', 'm2', 'y1', 'w1']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.modSupplier), ['x1', 'm2', 'y1', 'w1']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.covSupplier), ['x1', 'm2', 'y1', 'w1']);
    assert.deepStrictEqual(h.state.structuralModels, [[], [['x1']], [['x1']], []], 'm1 stripped from structuralModels');
    assert.deepStrictEqual(h.state.mediations, [
        { predictor: [['x1']], mediator: [['m2']], outcome: [['y1']] }
    ], 'm1 pruned from parallel mediation');
    assert.deepStrictEqual(h.state.moderations, [
        { predictor: [['x1']], outcome: [['y1']], moderator: [] }
    ], 'm1 pruned from moderation');
    // Real jamovi checkPairsValue left { i1: 'x1', i2: null }; pruneCovPairs must delete the half-blank row!
    assert.deepStrictEqual(h.state.covPairs, [{ i1: 'x1', i2: 'y1' }], 'Half-null covPair cleanly deleted');

    // Also verify onChange_covSupplier runs cleanly under jus: '3.0'
    h.state.covPairs = [{ i1: 'x1', i2: 'm1' }, { i1: 'x1', i2: 'y1' }];
    h.call('onChange_covSupplier');
    assert.deepStrictEqual(h.state.covPairs, [{ i1: 'x1', i2: 'y1' }], 'onChange_covSupplier prunes half-null rows under jus: 3.0');
    console.log('[PASS] JS Test 6: Removing variable prunes all suppliers, models, mediations, moderations, and half-null covPairs.');
}

// 7. onMedAdded / onModAdded (fired 3x like jamovi 3-column ListBox) do NOT trigger redundant syncAll()
{
    const h = createHarness();
    h.state.obsVars = ['x1', 'm1', 'y1'];
    h.call('onObsVarsChanged');

    const structCallsBefore = h.getStructuralSetCalls();
    const customCallsBefore = h.getCustomVarCalls();

    // Simulate empty medSupplier / modSupplier before first row is added
    h.state.medSupplier = [];
    h.state.modSupplier = [];
    const medSupBefore = h.getMedSupplierSetCalls();
    const modSupBefore = h.getModSupplierSetCalls();

    // Jamovi fires listItemAdded 3x (once per column) when clicking "+ Add"
    h.call('onMedAdded');
    h.call('onMedAdded');
    h.call('onMedAdded');
    h.call('onModAdded');
    h.call('onModAdded');
    h.call('onModAdded');

    assert.strictEqual(h.getStructuralSetCalls(), structCallsBefore, 'onMedAdded/onModAdded must NOT invoke syncAll / structuralModels.setValue');
    assert.strictEqual(h.getCustomVarCalls(), customCallsBefore, 'onMedAdded/onModAdded must NOT invoke setCustomVariables');
    assert.strictEqual(h.getMedSupplierSetCalls(), medSupBefore + 1, 'medSupplier populated once when empty');
    assert.strictEqual(h.getModSupplierSetCalls(), modSupBefore + 1, 'modSupplier populated once when empty');
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.medSupplier), ['x1', 'm1', 'y1']);
    assert.deepStrictEqual(global.utils.itemsToValues(h.state.modSupplier), ['x1', 'm1', 'y1']);
    console.log('[PASS] JS Test 7: onMedAdded / onModAdded avoid redundant syncAll() on 3x column emission.');
}

// 8. Self-loop stripping in onChange_structuralModels
{
    const h = createHarness();
    h.state.obsVars = ['x1', 'y1'];
    h.call('onObsVarsChanged');
    h.state.structuralModels = [[['x1'], ['y1']], [['x1'], ['y1']]];
    h.call('onChange_structuralModels');
    assert.deepStrictEqual(h.state.structuralModels, [[['y1']], [['x1']]], 'Self-loops must be stripped');
    console.log('[PASS] JS Test 8: onChange_structuralModels strips self-loops.');
}

console.log('\n=== ALL 8 easySEM JS EVENT TESTS PASSED (jus: 3.0)! ===');
