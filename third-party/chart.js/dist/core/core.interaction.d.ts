import type PrivateChart from './core.controller.js';
import type Element from './core.element.js';
import type { ChartEvent, InteractionItem, InteractionOptions, Point, VisualElement } from '../types/index.js';
export type Chart = PrivateChart;
export type { ChartEvent, InteractionItem, InteractionOptions, Point };
/**
 * Helper function to select candidate elements for interaction
 * @param chart - the chart
 * @param axis - the axis mode. x|y|xy|r
 * @param position - the point to be nearest to, in relative coordinates
 * @param handler - the callback to execute for each visible item
 * @param [intersect] - consider intersecting items
 */
declare function evaluateInteractionItems(chart: Chart, axis: string, position: Point, handler: (element: Element & VisualElement, datasetIndex: number, index: number) => void, intersect?: boolean): void;
/**
 * Contains interaction related functions
 */
declare const _default: {
    evaluateInteractionItems: typeof evaluateInteractionItems;
    modes: {
        /**
             * Returns items at the same index. If the options.intersect parameter is true, we only return items if we intersect something
             * If the options.intersect mode is false, we find the nearest item and return the items at the same index as that item
             * @since v2.4.0
             * @param chart - the chart we are returning items from
             * @param e - the event we are find things at
             * @param options - options to use
             * @param [useFinalPosition] - use final element position (animation target)
             * @return - items that are found
             */
        index(chart: Chart, e: Event, options: InteractionOptions, useFinalPosition?: boolean): InteractionItem[];
        /**
             * Returns items in the same dataset. If the options.intersect parameter is true, we only return items if we intersect something
             * If the options.intersect is false, we find the nearest item and return the items in that dataset
             * @param chart - the chart we are returning items from
             * @param e - the event we are find things at
             * @param options - options to use
             * @param [useFinalPosition] - use final element position (animation target)
             * @return - items that are found
             */
        dataset(chart: Chart, e: Event, options: InteractionOptions, useFinalPosition?: boolean): InteractionItem[];
        /**
             * Point mode returns all elements that hit test based on the event position
             * of the event
             * @param chart - the chart we are returning items from
             * @param e - the event we are find things at
             * @param options - options to use
             * @param [useFinalPosition] - use final element position (animation target)
             * @return - items that are found
             */
        point(chart: Chart, e: Event, options: InteractionOptions, useFinalPosition?: boolean): InteractionItem[];
        /**
             * nearest mode returns the element closest to the point
             * @param chart - the chart we are returning items from
             * @param e - the event we are find things at
             * @param options - options to use
             * @param [useFinalPosition] - use final element position (animation target)
             * @return - items that are found
             */
        nearest(chart: Chart, e: Event, options: InteractionOptions, useFinalPosition?: boolean): InteractionItem[];
        /**
             * x mode returns the elements that hit-test at the current x coordinate
             * @param chart - the chart we are returning items from
             * @param e - the event we are find things at
             * @param options - options to use
             * @param [useFinalPosition] - use final element position (animation target)
             * @return - items that are found
             */
        x(chart: Chart, e: Event, options: InteractionOptions, useFinalPosition?: boolean): InteractionItem[];
        /**
             * y mode returns the elements that hit-test at the current y coordinate
             * @param chart - the chart we are returning items from
             * @param e - the event we are find things at
             * @param options - options to use
             * @param [useFinalPosition] - use final element position (animation target)
             * @return - items that are found
             */
        y(chart: Chart, e: Event, options: InteractionOptions, useFinalPosition?: boolean): InteractionItem[];
    };
};
export default _default;
