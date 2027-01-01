export function getIndexAxis(type: any, options: any): any;
/**
 * Decides the axis of the scale `id`: the id when it is exactly `x`, `y` or
 * `r`, then `axis`, `position`, the axis by which a dataset binds the id, and
 * what the scale's type gives it (see `axisFromType`).
 * @param {string} id
 * @param {object} scaleOptions - the scale's options, its `type` included
 * @param {string} [boundAxis] - the axis of the first dataset that names the id
 */
export function determineAxis(id: string, scaleOptions: object, boundAxis?: string): any;
export default class Config {
    constructor(config: any);
    _config: any;
    /**
     * The record of each stored scale entry, see `splitScaleConfig`.
     * @type {WeakMap<object, {implied: boolean}>}
     */
    _scaleRecords: WeakMap<any, {
        implied: boolean;
    }>;
    /**
     * The defaults each scale took at the last update, see `splitScaleConfig`.
     * @type {object}
     */
    _scaleSources: object;
    /**
     * The derived object once it is read after an update, see `_derivedOptions`.
     * @type {{scales: object} | undefined}
     */
    _derived: {
        scales: object;
    };
    _scopeCache: Map<any, any>;
    _resolverCache: Map<any, any>;
    /**
     * What the scales take from the defaults, `{scales: {[id]: object}}`: a
     * clone built from the sources of the last update when it is first read.
     * @type {{scales: object}}
     */
    get _derivedOptions(): {
        scales: object;
    };
    get platform(): any;
    set type(arg: any);
    get type(): any;
    set data(arg: any);
    get data(): any;
    set options(arg: any);
    get options(): any;
    get plugins(): any;
    update(): void;
    clearCache(): void;
    /**
     * Returns the option scope keys for resolving dataset options.
     * These keys do not include the dataset itself, because it is not under options.
     * @param {string} datasetType
     * @return {string[][]}
     */
    datasetScopeKeys(datasetType: string): string[][];
    /**
     * Returns the option scope keys for resolving dataset animation options.
     * These keys do not include the dataset itself, because it is not under options.
     * @param {string} datasetType
     * @param {string} transition
     * @return {string[][]}
     */
    datasetAnimationScopeKeys(datasetType: string, transition: string): string[][];
    /**
     * Returns the options scope keys for resolving element options that belong
     * to an dataset. These keys do not include the dataset itself, because it
     * is not under options.
     * @param {string} datasetType
     * @param {string} elementType
     * @return {string[][]}
     */
    datasetElementScopeKeys(datasetType: string, elementType: string): string[][];
    /**
     * Returns the options scope keys for resolving plugin options.
     * @param {{id: string, additionalOptionScopes?: string[]}} plugin
     * @return {string[][]}
     */
    pluginScopeKeys(plugin: {
        id: string;
        additionalOptionScopes?: string[];
    }): string[][];
    /**
     * @private
     */
    private _cachedScopes;
    /**
     * Resolves the objects from options and defaults for option value resolution.
     * @param {object} mainScope - The main scope object for options
     * @param {string[][]} keyLists - The arrays of keys in resolution order
     * @param {boolean} [resetCache] - reset the cache for this mainScope
     */
    getOptionScopes(mainScope: object, keyLists: string[][], resetCache?: boolean): any;
    /**
     * Returns the option scopes for resolving chart options
     * @return {object[]}
     */
    chartOptionScopes(): object[];
    /**
     * @param {object[]} scopes
     * @param {string[]} names
     * @param {function|object} context
     * @param {string[]} [prefixes]
     * @return {object}
     */
    resolveNamedOptions(scopes: object[], names: string[], context: Function | object, prefixes?: string[]): object;
    /**
     * @param {object[]} scopes
     * @param {object} [context]
     * @param {string[]} [prefixes]
     * @param {{scriptable: boolean, indexable: boolean, allKeys?: boolean}} [descriptorDefaults]
     */
    createResolver(scopes: object[], context?: object, prefixes?: string[], descriptorDefaults?: {
        scriptable: boolean;
        indexable: boolean;
        allKeys?: boolean;
    }): any;
}
