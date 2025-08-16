# 🔮 Oracredit - Oracle Reputation System

A Clarity smart contract for rating and tracking oracle performance on the Stacks blockchain. Oracredit provides a comprehensive reputation system that evaluates oracles based on accuracy, response time, and uptime metrics.

## ✨ Features

- 📊 **Oracle Registration**: Register oracles with unique identifiers
- 🎯 **Performance Tracking**: Monitor accuracy, response time, and uptime
- ⭐ **Reputation Scoring**: Weighted scoring system (60% accuracy, 25% response time, 15% uptime)
- 👥 **Community Rating**: Allow users to rate oracle performance
- 📈 **Historical Data**: Track performance over time
- 🔄 **Oracle Management**: Activate/deactivate oracles

## 🚀 Getting Started

### Prerequisites

- Clarinet CLI installed
- Stacks wallet for testing

### Installation

1. Clone this repository
2. Navigate to the project directory
3. Run Clarinet commands

```bash
clarinet check
```

```bash
clarinet test
```

```bash
clarinet console
```

## 📖 Usage

### Register an Oracle

```clarity
(contract-call? .Oracredit register-oracle "My Oracle Service")
```

### Submit Oracle Report

```clarity
(contract-call? .Oracredit submit-oracle-report u1 u25 true)
```

### Rate an Oracle

```clarity
(contract-call? .Oracredit rate-oracle u1 u95 u80 u90)
```

### Get Oracle Information

```clarity
(contract-call? .Oracredit get-oracle-info u1)
```

### Check Oracle Reputation Score

```clarity
(contract-call? .Oracredit get-oracle-reputation-score u1)
```

## 🏗️ Contract Structure

### Key Functions

- `register-oracle`: Register a new oracle service
- `submit-oracle-report`: Submit performance data for an oracle
- `rate-oracle`: Rate an oracle's performance (accuracy, response time, uptime)
- `deactivate-oracle`: Temporarily disable an oracle
- `reactivate-oracle`: Re-enable a disabled oracle

### Read-Only Functions

- `get-oracle-info`: Retrieve complete oracle information
- `get-oracle-by-owner`: Find oracle by owner address
- `get-oracle-reputation-score`: Get current reputation score
- `is-oracle-active`: Check if oracle is active

## 📊 Scoring System

The reputation score is calculated using a weighted average:

- **Accuracy**: 60% weight (based on correct vs total reports)
- **Response Time**: 25% weight (faster responses score higher)
- **Uptime**: 15% weight (based on blocks active vs total blocks)


