export default class LogarithmicScale extends Scale {
    static id: string;
    /**
     * @type {any}
     */
    static defaults: any;
    /** @type {number} */
    start: number;
    /** @type {number} */
    end: number;
    /** @type {number} */
    _startValue: number;
    _valueRange: number;
    parse(raw: any, index: any): number;
    handleTickRangeOptions(): void;
    /**
       * @param {number} value
       * @return {string}
       */
    getLabelForValue(value: number): string;
    /**
     * A tick value in the space of `_startValue` and `_valueRange`, decades.
     * @param {number} value
     * @private
     */
    private _valueToAxis;
    getPixelForValue(value: any): number;
    getValueForPixel(pixel: any): number;
}
import Scale from "../core/core.scale.js";
