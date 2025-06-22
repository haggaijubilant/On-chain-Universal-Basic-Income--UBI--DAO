# On-chain Universal Basic Income (UBI) DAO

A decentralized autonomous organization managing universal basic income distribution on the Stacks blockchain.

## 🎯 Features

- Transparent contribution system
- Automated UBI distribution
- Eligibility verification
- Secure fund management
- Period-based claiming system

## 🔧 Technical Details

### Smart Contract
- Implements secure fund management
- Access control for admin functions
- Period-based distribution logic
- Input validation and error handling
- Optimized storage using maps

### Security Features
- Admin-only privileged operations
- Balance checks before transfers
- Period-based claim restrictions
- Contribution minimum enforcement

## 🚀 Getting Started

1. Install Clarinet
```bash
curl -sL https://install.clarinet.sh | sh
```

2. Create new project
```bash
clarinet new ubi-dao && cd ubi-dao
```

3. Run tests
```bash
clarinet test
```

## 💻 UI Implementation Suggestions

- Dashboard showing:
  - Total contributions
  - Current distribution period
  - Claim status
  - Individual contribution history
- Interactive claim form
- Eligibility verification interface
- Admin management panel

## 🧪 Testing

Tests cover:
- Contribution functionality
- Claim mechanics
- Admin operations
- Edge cases
- Security assertions

## 📝 Git Details
