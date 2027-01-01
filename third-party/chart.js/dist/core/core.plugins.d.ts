import type Chart from './core.controller.js';
export type filterCallback = (value: {
    plugin: object;
    options: object;
}, index?: number, array?: any[], thisArg?: object) => boolean;
export default class PluginService {
    _init: {
        plugin: any;
        options: any;
    }[];
    _cache: {
        plugin: any;
        options: any;
    }[];
    _oldCache: {
        plugin: any;
        options: any;
    }[];
    constructor();
    /**
       * Calls enabled plugins for `chart` on the specified hook and with the given args.
       * This method immediately returns as soon as a plugin explicitly returns false. The
       * returned value can be used, for instance, to interrupt the current action.
       * @param chart - The chart instance for which plugins should be called.
       * @param hook - The name of the plugin method to call (e.g. 'beforeUpdate').
       * @param [args] - Extra arguments to apply to the hook call.
     * @param [filter] - Filtering function for limiting which plugins are notified
       * @returns false if any of the plugins return false, else returns true.
       */
    notify(chart: Chart, hook: string, args?: object, filter?: filterCallback): boolean;
    /**
       * @internal
       */
    _notify(descriptors: {
        plugin: any;
        options: any;
    }[], chart: Chart, hook: string, args?: any): boolean;
    invalidate(): void;
    /**
       * @internal
       */
    _descriptors(chart: Chart): {
        plugin: any;
        options: any;
    }[];
    _createDescriptors(chart: Chart, all?: boolean): {
        plugin: any;
        options: any;
    }[];
    /**
       * @internal
       */
    _notifyStateChanges(chart: Chart): void;
}
