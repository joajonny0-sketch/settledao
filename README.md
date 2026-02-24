It enables verified allocation of limited housing units to registered refugees, with transparent, auditable state.

- One contract, no cross-contract calls or traits
- Verifier registry managed by admin (deployer)
- Deterministic lifecycle: register → verify → allocate → accept → release
- Read-only getters for easy inspection

## Contract Features

- Refugee registry: adds refugees, tracks verification, household size, metadata
- Housing inventory: adds units with capacity and occupancy tracking
- Verifier management: add/remove verifiers (admin-only)
- Allocation workflow: propose/cancel/accept allocations, automatic capacity checks
- Pausable allocations by admin in emergencies

## Quickstart

- Install Clarinet: https://docs.hiro.so/clarinet
- Check contracts: `clarinet check`
- Create new contract scaffold (already done here): `clarinet contract new settledao`

## Files

- contracts/settledao.clar — main contract (>=200 LOC)
- Clarinet.toml — project configuration
- package.json — Clarinet project metadata
- docs/ — PR templates

## Security & Constraints

- Only admin can manage verifiers and pause allocations
- Verifiers only toggle verification flags; they cannot move assets
- No external calls; all state local to this contract

## Testing Notes

- Use Clarinet console or unit tests in `tests/` to exercise public functions
- Read-only views expose lists and details for refugees, units, and allocations
