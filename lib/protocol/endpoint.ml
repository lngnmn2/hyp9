let base_url = function
  | Hl_domain.Chain_environment.Mainnet -> "https://api.hyperliquid.xyz"
  | Hl_domain.Chain_environment.Testnet -> "https://api.hyperliquid-testnet.xyz"
  | Hl_domain.Chain_environment.Local -> "http://localhost:3001"
;;

let info_url env = base_url env ^ "/info"
let exchange_url env = base_url env ^ "/exchange"

let ws_url = function
  | Hl_domain.Chain_environment.Mainnet -> "wss://api.hyperliquid.xyz/ws"
  | Hl_domain.Chain_environment.Testnet -> "wss://api.hyperliquid-testnet.xyz/ws"
  | Hl_domain.Chain_environment.Local -> "ws://localhost:3001/ws"
;;
