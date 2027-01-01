/**
 * Whether the `animations` of a resolver would resolve differently with an element's context.
 * Checks the options that `Animations.configure` reads, with the descriptors
 * that a resolver with a context would use for them. Not `needContext` of the config:
 * it counts any function in an object, so callbacks like `onComplete` would stop the sharing.
 * @param {object} resolver - options resolver without a context
 * @returns {boolean}
 * @private
 */
export function _animationsNeedContext(resolver: object): boolean;
export default class Animations {
    constructor(chart: any, config: any);
    _chart: any;
    _properties: Map<any, any>;
    configure(config: any): void;
    /**
       * Utility to handle animation of `options`.
       * @private
       */
    private _animateOptions;
    /**
       * @private
       */
    private _createAnimations;
    /**
       * Update `target` properties to new values, using configured animations
       * @param {object} target - object to update
       * @param {object} values - new target properties
       * @returns {boolean|undefined} - `true` if animations were started
       **/
    update(target: object, values: object): boolean | undefined;
}
