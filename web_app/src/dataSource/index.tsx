import type { IDataQueryPayload, IRow } from "@kanaries/graphic-walker/interfaces";
import { parser_dsl_with_meta } from "@kanaries/gw-dsl-parser";

export async function queryKernelSql(sql: string, endpointPath: string): Promise<IRow[]> {
    const response = await fetch(`${endpointPath}&sql=${encodeURIComponent(sql)}`);
    const data = await response.json();
    if (!response.ok) {
        throw new Error(data?.error ?? `Kernel query failed with status ${response.status}`);
    }
    return (data ?? []) as IRow[];
}

export function getDataFromKernelBySql(fieldMetas: { key: string; type: string }[], endpointPath: string) {
    return async (payload: IDataQueryPayload) => {
        const sql = parser_dsl_with_meta(
            "gwalkr_mid_table",
            JSON.stringify(payload),
            JSON.stringify({ gwalkr_mid_table: fieldMetas })
        );
        return queryKernelSql(sql, endpointPath);
    };
}
