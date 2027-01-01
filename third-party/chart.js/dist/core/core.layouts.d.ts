import type Chart from './core.controller.js';
import type { LayoutItem, LayoutPosition } from '../types/index.js';
export type { Chart, LayoutItem };
declare const _default: {
    /**
     * Register a box to a chart.
     * A box is simply a reference to an object that requires layout. eg. Scales, Legend, Title.
     * @param chart - the chart to use
     * @param item - the item to add to be laid out
     */
    addBox(chart: Chart, item: LayoutItem): void;
    /**
     * Remove a layoutItem from a chart
     * @param chart - the chart to remove the box from
     * @param layoutItem - the item to remove from the layout
     */
    removeBox(chart: Chart, layoutItem: LayoutItem): void;
    /**
     * Sets (or updates) options on the given `item`.
     * @param _chart - the chart in which the item lives (or will be added to)
     * @param item - the item to configure with the given options
     * @param options - the new item options.
     */
    configure(_chart: Chart, item: LayoutItem, options: {
        fullSize?: boolean;
        position?: LayoutPosition;
        weight?: number;
    }): void;
    /**
     * Fits boxes of the given chart into the given size by having each box measure itself
     * then running a fitting algorithm
     * @param chart - the chart
     * @param width - the width to fit into
     * @param height - the height to fit into
     * @param minPadding - minimum padding required for each side of chart area
     */
    update(chart: Chart, width: number, height: number, minPadding?: number): void;
};
export default _default;
