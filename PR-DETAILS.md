# Parametric Insurance Smart Contracts Implementation

This PR implements the core smart contracts for the parametric insurance protocol:

## Changes

- Created the parametric policy engine contract
  - Defines policy terms with specific trigger conditions
  - Manages premium collection and risk pooling
  - Handles automatic payout execution
  - Provides policy management functions

- Created the data feed aggregator contract
  - Integrates multiple oracle data sources
  - Validates data through consensus mechanisms
  - Triggers policy execution based on verified data
  - Maintains historical data records

## Technical Details

The implementation includes several key components:

1. Policy creation and management
   - Users can purchase policies with specific terms
   - Premium calculations and coverage amounts
   - Policy status tracking and activation

2. Data feed integration
   - Oracle registration and management
   - Consensus mechanisms for data validation
   - Historical data archiving
   - Feed verification triggers

3. Automated execution
   - Condition monitoring via verified data
   - Automatic payout processing
   - Pool management for fund distribution

## Testing

Both contracts pass `clarinet check` validations and include appropriate error handling.

## Future Work

- Unit tests for each contract function
- Integration with front-end application
- Extending to additional insurance use cases