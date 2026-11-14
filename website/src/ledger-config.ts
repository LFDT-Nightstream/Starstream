/** Options of the in-browser ledger, as entered in the form. */
export interface NodeConfig {
  network: string;
  /** Hex-encoded admin public key, by default the one of `admin.key`. */
  admin: string;
  fuel: string;
  maxRequests: string;
  cardanoBlockHeight: string;
  cardanoCurrentSlot: string;
}

export const DEFAULT_CONFIG: NodeConfig = {
  network: "dev",
  admin: "",
  fuel: "",
  maxRequests: "",
  cardanoBlockHeight: "",
  cardanoCurrentSlot: "",
};
