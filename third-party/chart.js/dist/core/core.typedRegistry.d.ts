type IChartComponent = {
    id: string;
    defaults: any;
    overrides?: any;
    defaultRoutes: any;
};
export default class TypedRegistry {
    type: any;
    scope: any;
    override: any;
    items: any;
    constructor(type: any, scope: string, override?: boolean);
    isForType(type: any): boolean;
    /**
       * @returns The scope where items defaults were registered to.
       */
    register(item: IChartComponent): string;
    get(id: string): object | null;
    unregister(item: IChartComponent): void;
}
export {};
