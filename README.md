# 🏦 PensionDAO - Decentralized Retirement Fund

A Clarity smart contract for managing a decentralized pension fund on the Stacks blockchain. Members can contribute STX tokens, participate in governance, and withdraw their pension after reaching retirement age.

## 🌟 Features

- 💰 **Contribute to Pension Fund**: Make STX contributions with minimum thresholds
- 🗳️ **DAO Governance**: Vote on proposals for fund management
- 🎯 **Retirement Withdrawals**: Withdraw pension after meeting age requirements
- 📊 **Transparent Fund Management**: Track contributions and fund statistics
- 🔒 **Emergency Controls**: Fund manager emergency withdrawal capabilities

## 📋 Contract Functions

### Public Functions

#### `contribute(amount)`
Contribute STX to your pension fund
- **Parameters**: `amount` (uint) - Amount in microSTX
- **Minimum**: 1 STX (1,000,000 microSTX)
- **Returns**: Contribution amount

#### `withdraw-pension()`
Withdraw your pension after retirement age
- **Requirements**: Must wait ~2 years (1,051,200 blocks) after joining
- **Returns**: Pension amount including interest

#### `create-proposal(title, description, amount, recipient)`
Create a governance proposal
- **Parameters**: 
  - `title` (string-ascii 100)
  - `description` (string-ascii 500) 
  - `amount` (uint) - Max 10% of total fund
  - `recipient` (principal)
- **Returns**: Proposal ID

#### `vote-proposal(proposal-id, vote-for)`
Vote on an active proposal
- **Parameters**: 
  - `proposal-id` (uint)
  - `vote-for` (bool) - true for yes, false for no
- **Voting Power**: Based on contribution amount

#### `execute-proposal(proposal-id)`
Execute a passed proposal after voting period
- **Requirements**: More yes votes than no votes

### Read-Only Functions

#### `get-member-info(member)`
Get member's pension information

#### `get-proposal(proposal-id)`
Get proposal details

#### `get-fund-stats()`
Get overall fund statistics

#### `calculate-pension-amount(member)`
Calculate member's current pension value

## 🚀 Getting Started

### Prerequisites
- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Stacks wallet for testing

### Installation

```bash
clarinet new pension-dao
cd pension-dao
```

Copy the contract code to `contracts/Pensiondao.clar`

### Testing

```bash
clarinet console
```

### Example Usage

```clarity
;; Contribute 5 STX to pension
(contract-call? .Pensiondao contribute u5000000)

;; Create a proposal
(contract-call? .Pensiondao create-proposal 
  "Fund Development" 
  "Allocate funds for platform development" 
  u1000000 
  'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM)

;; Vote on proposal
(contract-call? .Pensiondao vote-proposal u1 true)

;; Check your pension info
(contract-call? .Pensiondao get-member-info tx-sender)
```

## 🔧 Configuration

- **Retirement Age**: ~2 years (1,051,200 blocks)
- **Minimum Contribution**: 1 STX
- **Voting Period**: ~10 days (1,440 blocks)
- **Max Proposal Amount**: 10% of total fund

## ⚠️ Important Notes

- This is a demonstration contract for educational purposes
- Retirement age is shortened for testing (normally would be much longer)
- Always test thoroughly before using with real funds
- Fund manager has emergency withdrawal capabilities

## 🤝 Contributing

1. Fork the repository
2. Create your feature branch
3. Commit your changes
4. Push to the branch
5. Create a Pull Request

## 📄 License

This project is open source and available under the MIT License.

---

Built with ❤️ using Clarity and Stacks blockchain

