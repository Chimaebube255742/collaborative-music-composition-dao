# Collaborative Music DAO Smart Contracts

Implements core smart contracts for the collaborative music composition DAO.

## Contracts Overview

### contribution-tracking-ledger
- Records and values creative contributions (melody, harmony, lyrics, etc.)
- Manages ownership percentages based on contribution value
- Handles contribution voting system
- Maps composition ownership to contributors

### creative-governance-protocol  
- Manages proposal creation and voting
- Handles governance token distribution
- Tracks proposal lifecycles
- Implements token-weighted voting system

## Implementation Details

- Added data structures for compositions, contributions, and governance
- Implemented voting mechanisms for both contributions and proposals  
- Added ownership calculation based on contribution value
- Built token-based governance system
- Included proper error handling and input validation

## Testing
All contracts have been verified with `clarinet check`