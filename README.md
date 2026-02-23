# PadRep

PadRep is a Stacks smart contract protocol that tracks launchpad operator performance across token launch events and issues a composable SIP-010 fungible reputation token (REP) as an objective, on-chain benchmark.

Operators accumulate REP by running successful launches. Failed launches trigger a burn penalty. A weighted scoring algorithm converts raw performance data into a numeric reputation score (0–1000) and a corresponding tier rank.

---

## Features

- **SIP-010 Reputation Token** — `pad-rep-token` (symbol: `REP`, 6 decimals) is minted on successful outcomes and burned on failures, making reputation transferable and composable with other Stacks protocols.
- **Weighted Reputation Score** — Five factors (success rate, participant count, raise volume, operator longevity, community score) combine into a single 0–1000 score.
- **Tier System** — Scores map to five tiers: Unranked, Bronze, Silver, Gold, and Platinum.
- **Permissioned Recorders** — Only admin-approved recorder addresses may finalize event outcomes, preventing self-reporting abuse.
- **Operator Delegation** — Operators can authorize a delegate principal to create events and claim rewards on their behalf.
- **Performance Analytics** — Read-only views expose success/failure rates in basis points, averages per event, and live score previews without writing state.

---

## Reputation Score Weights

| Factor | Weight |
|---|---|
| Success rate | 40% |
| Participant count | 20% |
| Raise volume (STX) | 20% |
| Operator longevity | 10% |
| Community score | 10% |

---

## Tier Thresholds

| Tier | Minimum Score | Minimum Launches |
|---|---|---|
| Unranked | — | < 3 |
| Bronze | 300 | >= 3 |
| Silver | 500 | >= 3 |
| Gold | 700 | >= 3 |
| Platinum | 900 | >= 3 |

---

## Token Rewards and Penalties

| Outcome | REP Minted | REP Burned |
|---|---|---|
| Success | 1.000000 | — |
| Partial | 0.400000 | — |
| Cancelled | 0.100000 | — |
| Failed | 0 | up to 0.500000 |

---

## Contract Functions

### SIP-010 Token Interface

#### `transfer`