/** Options of the in-browser ledger, as entered in the form. */
export interface NodeConfig {
  network: string;
  fuel: string;
  maxRequests: string;
  cardanoBlockHeight: string;
  cardanoCurrentSlot: string;
}

export const DEFAULT_CONFIG: NodeConfig = {
  network: "dev",
  fuel: "1000000000",
  maxRequests: "65535",
  cardanoBlockHeight: "0",
  cardanoCurrentSlot: "0",
};
