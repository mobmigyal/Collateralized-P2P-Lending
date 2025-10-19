# Collateralized P2P Lending
A decentralized peer-to-peer lending platform built on Stacks blockchain where users can lend and borrow tokens with smart contract-enforced collateral.

## 🌟 Features

- Create loan requests with customizable terms
- Deposit and withdraw collateral
- Fund existing loan requests
- Repay loans with interest
- Automatic liquidation system
- Platform fee mechanism
- Secure collateral vault

## 🔒 Security Features

- Access control checks for admin functions
- Input validation for all public functions
- Secure STX transfer handling
- Collateral ratio requirements
- Protected collateral vault

## 🚀 Getting Started

1. Install Clarinet
```bash
curl -L https://github.com/hirosystems/clarinet/releases/download/v1.0.0/clarinet-linux-x64.tar.gz | tar -xz
```

2. Create new project
```bash
clarinet new collateralized-lending && cd collateralized-lending
```

3. Deploy contract
```bash
clarinet deploy
```

## 🧪 Testing

Run the test suite:
```bash
clarinet test
```

## 💻 UI Implementation Suggestion

Create a dashboard with:
- Loan creation form
- Active loans list
- Collateral management interface
- Loan statistics and metrics
- User portfolio overview
