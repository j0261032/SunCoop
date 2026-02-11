
Highlights
- Single Clarity contract (no traits, no cross‑contract calls)
- Simple fungible share ledger (transfer, balances, total‑supply)
- Farm registry with capped share issuance per farm (contributors mint up to each farm’s cap)
- Governance proposals (create, vote, execute) with voting power = current balance at vote time
- Clean, minimal design to demonstrate the core concept

Directories
- contracts/: Clarity contract(s)
- settings/: Clarinet network settings
- tests/: Clarinet tests scaffold (empty by default)
- docs/: GitHub PR artifacts (created by this setup)

Build and checks
- Install Clarinet: https://docs.hiro.so/clarinet
- From the project root, run: `clarinet check`

Contract overview
- Token
  - Symbol: `SUN`
  - Name: `SunCoop Share`
  - Decimals: 6
  - Functions: `transfer`, `get-balance`, `get-total-supply`, `get-decimals`
- Farms
  - Anyone can create a farm with a share cap and capacity metadata
  - Contributors mint shares via `contribute` until a farm’s cap is reached
  - Read APIs for farm and per‑account farm holdings
- Governance
  - Create proposals with a voting window (start/end block)
  - Vote for/against; weight = voter’s current balance at vote time
  - Execute marks proposal finalized after the voting window

Notes
- This is a minimal, educational implementation. No STX flows, payments, or custody.
- No external calls; state is local to the contract.
- Extend as needed: treasury STX flows, per‑farm revenue accounting, redemptions, audits.