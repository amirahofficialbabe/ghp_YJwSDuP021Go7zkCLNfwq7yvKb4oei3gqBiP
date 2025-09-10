# Decentralized Drone Delivery Coordination

A blockchain-backed coordination system for drone registration, routing, delivery requests, and fulfillment with transparent audit trails.

## Overview
This project defines two Clarity smart contracts:
- drone-registry: manages drone enrollment, status, location heartbeats, and capabilities
- delivery-request: manages delivery requests, bidding/assignment, pickup/dropoff confirmations, and ratings

## Features
- Decentralized identity for drones (on-chain registry)
- Delivery lifecycle: request -> assignment -> pickup -> in-flight -> delivered
- Ratings and reliability scoring for drones and requesters
- Immutable audit log of events and state transitions

## Development
- Validate: `clarinet check`
- Console: `clarinet console`
- Tests: `npm test`

## Security
- Authorization on sensitive state changes
- Input validation and bounded lists
- No cross-contract calls or traits used

