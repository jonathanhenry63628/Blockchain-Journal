# 📔 Blockchain Journal

A decentralized daily journaling application built on the Stacks blockchain using Clarity smart contracts. Write, store, and preserve your daily thoughts permanently on-chain! 

## ✨ Features

- 📝 **Daily Entries**: Create one journal entry per day (max 500 characters)
- 🔒 **Immutable Storage**: All entries are permanently stored on the blockchain
- ⏰ **Timestamped**: Each entry includes block height and timestamp
- 📊 **Statistics**: Track your writing habits with entry counts
- ✏️ **Edit & Delete**: Update or remove your entries as needed
- 🔍 **Historical Access**: Query any past entry by date

## 🚀 Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Basic understanding of Stacks blockchain

### Installation

1. Clone this repository
2. Navigate to the project directory
3. Deploy the contract using Clarinet

```bash
clarinet deploy
```

## 📖 Usage

### Creating a Journal Entry

```clarity
(contract-call? .blockchain-journal create-entry u20240315 "Today I learned about blockchain journaling!")
```

### Reading an Entry

```clarity
(contract-call? .blockchain-journal get-entry 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM u20240315)
```

### Updating an Entry

```clarity
(contract-call? .blockchain-journal update-entry u20240315 "Updated: Today was amazing learning about blockchain!")
```

### Deleting an Entry

```clarity
(contract-call? .blockchain-journal delete-entry u20240315)
```

### Getting User Statistics

```clarity
(contract-call? .blockchain-journal get-user-stats 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM)
```

## 📅 Date Format

Dates should be in YYYYMMDD format as unsigned integers:
- ✅ March 15, 2024 = `u20240315`
- ✅ January 1, 2023 = `u20230101`
- ❌ Invalid format = `u240315`

## 🛡️ Error Codes

| Code | Description |
|------|-------------|
| `u100` | Not authorized |
| `u101` | Entry not found |
| `u102` | Entry too long or empty |
| `u103` | Entry already exists for this date |
| `u104` | Invalid date format |

## 🎯 Contract Functions

### Public Functions
- `create-entry(date, content)` - Create a new journal entry
- `update-entry(date, new-content)` - Update existing entry
- `delete-entry(date)` - Delete an entry

### Read-Only Functions
- `get-entry(author, date)` - Get complete entry data
- `get-entry-content(author, date)` - Get only entry content
- `get-user-entry-count(author)` - Get user's total entries
- `get-total-entries()` - Get global entry count
- `has-entry-for-date(author, date)` - Check if entry exists
- `get-user-stats(author)` - Get user statistics
- `get-global-stats()` - Get global statistics

## 🏗️ Technical Details

- **Max Entry Length**: 500 characters
- **Date Range**: 2020-2100 (configurable)
- **Storage**: On-chain permanent storage
- **One Entry Per Day**: Users can only create one entry per date

## 🤝 Contributing

Feel free to submit issues and enhancement requests!

## 📜 License

This project is open source and available under the MIT License.

---

*Happy journaling on the blockchain! 🚀*
```

**Git Commit Message:**
```
feat: implement blockchain journal MVP with daily entries and historical logs
```

**GitHub Pull Request Title:**
```
🚀 Add Blockchain Journal MVP - Daily On-Chain Journaling
```

**GitHub Pull Request Description:**
```
## 📔 Blockchain Journal MVP

This PR introduces a complete MVP for a blockchain-based journaling application that allows users to store daily log entries permanently on-chain.

### ✨ What's Added

- **Smart Contract**: Complete Clarity contract with journal entry management
- **Daily Entries**: Users can create one entry per day (max 500 chars)
- **CRUD Operations**: Create, read, update, and delete journal entries
- **Historical Logs**: Permanent on-chain storage with timestamps and block heights
- **Statistics**: User and global entry tracking
- **Validation**: Date format validation and duplicate prevention

### 🎯 Core Features

- One entry per user per day limit
- Immutable blockchain storage
- Entry metadata (timestamp, block height)
- User statistics and global counters
- Comprehensive error handling

### 📖 Educational Value

Perfect for learning:
- Historical data storage on blockchain
- Time-series data management
- Permanent record keeping
- Decentralized application basics

Ready for deployment and testing! 🚀

