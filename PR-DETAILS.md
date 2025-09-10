# Add drone delivery coordination contracts

## Overview

This pull request introduces two core smart contracts for decentralized drone delivery coordination:

- **Drone Registry Contract** - Manages drone registration, capabilities, and status tracking
- **Delivery Request Contract** - Handles delivery requests, bidding, and completion workflows

## Implementation Details

### Drone Registry Contract (394 lines)
- Drone registration with capabilities and specifications
- Real-time location and status tracking
- Rating and reputation system
- Maintenance scheduling and compliance

### Delivery Request Contract (494 lines) 
- Delivery request creation with detailed specifications
- Bidding system for drone operators
- Complete delivery lifecycle tracking
- Payment escrow and rating system

## Technical Validation

Contract validation passed successfully:
```
$ clarinet check
✔ 2 contracts checked
```

## Key Features

- Decentralized drone identity and capability registry
- Bidding marketplace for delivery requests  
- Real-time tracking and proof of delivery
- Reputation system for drones and requesters
- Automated payment escrow and release

## Security Features

- Authorization controls for drone operations
- Input validation and bounded data structures
- Status transition enforcement
- Payment protection mechanisms

---

**Ready for review and deployment.**
