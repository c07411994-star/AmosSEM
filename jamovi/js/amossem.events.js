const events = {

    update: function(ui) {
        updateFactorLabels(ui, this);
    },

    onFactorAdded: function(ui, data) {
        updateFactorLabels(ui, this);
        if (data && data.item && data.item.controls && data.item.controls[0] && data.item.controls[0].$input) {
            setTimeout(() => {
                data.item.controls[0].$input.focus();
            }, 0);
        }
    },

    onFactorChanged: function(ui) {
        updateFactorLabels(ui, this);
    },

    onFactorNameChange: function(ui) {
        updateFactorLabels(ui, this);
    }
};

const updateFactorLabels = function(ui) {
    if (!ui || !ui.factors || typeof ui.factors.applyToItems !== 'function')
        return;
    ui.factors.applyToItems(0, (item, index) => {
        if (!item || !item.controls || !item.controls[0])
            return;
        let value = item.controls[0].value();
        if (!value || value.trim() === '') {
            item.controls[0].setValue('F' + (index + 1));
        }
    });
};

module.exports = events;
