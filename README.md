# 📊 Decentralized Census

A blockchain-based census system built on Stacks with data validation and verification capabilities

## 🎯 Overview

The Decentralized Census smart contract enables secure, transparent, and tamper-proof collection of population data. Built with Clarity on the Stacks blockchain, it ensures data integrity while maintaining participant privacy and preventing duplicate submissions.

## ✨ Key Features

- 🔐 **Secure Data Collection**: Blockchain-based storage ensures data immutability
- ✅ **Data Validation**: Built-in validation for age, location, and household data
- 🚫 **Duplicate Prevention**: Prevents multiple submissions per census round
- 👥 **Admin Controls**: Multi-admin system for census management
- 📈 **Real-time Statistics**: Live tracking of census participation
- 🔍 **Verification System**: Admin verification of participant data
- 📋 **Multiple Rounds**: Support for multiple census cycles

## 🚀 Quick Start

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Stacks wallet for testing

### Installation

```bash
git clone <repository-url>
cd decentralized-census
clarinet console
```

## 📚 Usage Guide

### 🏁 Starting a Census

Only contract owners or authorized admins can start a census:

```clarity
(contract-call? .decentralized-census start-census)
```

### 📝 Submitting Census Data

Participants can submit their data when census is active:

```clarity
(contract-call? .decentralized-census submit-census-data
  u25                        ;; age
  "New York"                 ;; location
  "Software Engineer"        ;; occupation  
  "Bachelor's Degree"        ;; education level
  u3                         ;; household size
)
```

### ✏️ Updating Submission

Participants can update their data during active census:

```clarity
(contract-call? .decentralized-census update-census-data
  u26                        ;; updated age
  "San Francisco"            ;; updated location
  "Senior Engineer"          ;; updated occupation
  "Master's Degree"          ;; updated education
  u2                         ;; updated household size
)
```

### ✅ Verifying Participants

Admins can verify participant data:

```clarity
(contract-call? .decentralized-census verify-participant 'ST1PARTICIPANT...)
```

### 🔚 Ending a Census

Admins can end the current census round:

```clarity
(contract-call? .decentralized-census end-census)
```

## 📊 Data Queries

### Get Participant Data

```clarity
(contract-call? .decentralized-census get-participant 'ST1PARTICIPANT...)
```

### Check Census Status

```clarity
(contract-call? .decentralized-census is-census-active)
(contract-call? .decentralized-census get-total-participants)
(contract-call? .decentralized-census get-current-census-round)
```

### View Statistics

```clarity
(contract-call? .decentralized-census get-census-statistics u1)
(contract-call? .decentralized-census get-location-count "New York" u1)
(contract-call? .decentralized-census get-occupation-count "Engineer" u1)
```

## 👨‍💼 Admin Functions

### Add Admin

```clarity
(contract-call? .decentralized-census add-admin 'ST1NEWADMIN...)
```

### Remove Admin

```clarity
(contract-call? .decentralized-census remove-admin 'ST1ADMIN...)
```

## 🏗️ Contract Structure

### Data Maps

- **participants**: Stores individual census submissions
- **census-statistics**: Aggregated data per census round
- **location-counts**: Population distribution by location
- **occupation-counts**: Employment distribution
- **age-groups**: Age demographic breakdown
- **admin-list**: Authorized administrators

### Key Constants

- `err-owner-only`: Only contract owner/admin can perform action
- `err-already-submitted`: Participant already submitted for current round
- `err-census-not-active`: Census is not currently accepting submissions
- `err-invalid-data`: Submitted data failed validation

## 🔒 Security Features

- **Owner Controls**: Contract owner has ultimate authority
- **Admin System**: Delegated administration capabilities
- **Data Validation**: Age (0-150), household size (1-20), required location
- **Duplicate Prevention**: One submission per participant per round
- **Verification System**: Admin verification of submissions

## 📋 Validation Rules

- **Age**: Must be between 0 and 150
- **Location**: Cannot be empty
- **Household Size**: Must be between 1 and 20
- **Occupation**: Optional but tracked for statistics
- **Education Level**: Optional demographic data

## 🎭 Age Groups

The system automatically categorizes participants into age groups:
- 0-18: Minors
- 19-30: Young Adults  
- 31-45: Adults
- 46-60: Middle-aged
- 60+: Seniors

## 🧪 Testing

Run the test suite:

```bash
clarinet test
```

Check contract syntax:

```bash
clarinet check
```

## 🤝 Contributing

1. Fork the repository
2. Create your feature branch (`git checkout -b feature/amazing-feature`)
3. Commit your changes (`git commit -m 'Add amazing feature'`)
4. Push to the branch (`git push origin feature/amazing-feature`)
5. Open a Pull Request

## 📄 License

This project is licensed under the MIT License - see the LICENSE file for details.

## 🙋‍♀️ Support

For questions and support, please open an issue on GitHub.

---

Built with ❤️ on Stacks blockchain
