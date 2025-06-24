# 🧊 Coldflow - Cold Chain Monitoring Smart Contract

## 📋 Overview

Coldflow is a Clarity smart contract that enables **freshness tokenization** for cold chain logistics. Track product freshness in real-time and mint tokens based on quality maintenance! 🌡️

## ✨ Features

- 📦 **Product Registration**: Create trackable products with expiry times
- 🌡️ **Temperature Monitoring**: Record temperature readings throughout the supply chain  
- 🏆 **Freshness Scoring**: Dynamic freshness calculation based on time and temperature
- 🪙 **Token Rewards**: Mint freshness tokens for well-maintained products
- 👥 **Access Control**: Authorize monitors and manage permissions
- 📊 **Complete Audit Trail**: Full temperature and handling history

## 🚀 Quick Start

### Prerequisites
- Clarinet installed
- Stacks wallet for testing

### Installation

```bash
clarinet new coldflow-project
cd coldflow-project
```

Copy the contract code into `contracts/Coldflow.clar`

### Testing

```bash
clarinet check
clarinet test
```

## 📖 Usage Guide

### 1. 📦 Create a Product

```clarity
(contract-call? .Coldflow create-product "Fresh Salmon" "Norway" u48)
```
- Creates a product with 48-hour expiry
- Returns unique product ID

### 2. 👨‍💼 Authorize Monitors

```clarity
(contract-call? .Coldflow authorize-monitor 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)
```
- Only contract owner can authorize monitors
- Monitors can record temperatures

### 3. 🌡️ Record Temperature

```clarity
(contract-call? .Coldflow record-temperature u1 2)
```
- Records temperature for product ID 1
- Temperature in Celsius (range: -2°C to 8°C)

### 4. 🪙 Mint Freshness Tokens

```clarity
(contract-call? .Coldflow mint-freshness-tokens u1)
```
- Mints tokens based on current freshness score
- Only product owner can mint
- Requires freshness > 50%

### 5. 📊 Check Product Status

```clarity
(contract-call? .Coldflow get-current-freshness u1)
(contract-call? .Coldflow is-product-expired u1)
(contract-call? .Coldflow get-product u1)
```

## 🧮 Freshness Calculation

Freshness score (0-100%) is calculated based on:

- ⏰ **Time Decay**: Gradual decrease over product lifetime
- 🌡️ **Temperature Penalties**:
  - 0-4°C: No penalty ✅
  - 4-8°C: 20% penalty ⚠️  
  - >8°C: 50% penalty ❌

## 🎯 Token Economics

- 🪙 **Mint Rate**: Freshness score ÷ 10 tokens
- 🚫 **Minimum Freshness**: 50% required to mint
- 💰 **Transferable**: Tokens can be transferred between accounts
- 📈 **Supply Tracking**: Total supply and individual balances tracked

## 🔐 Security Features

- 👑 **Owner Controls**: Contract pause/unpause functionality
- 🔒 **Access Control**: Product owners and authorized monitors only
- ✅ **Input Validation**: Temperature ranges and data integrity checks
- 🛡️ **Error Handling**: Comprehensive error codes and validation

## 📋 Error Codes

| Code | Description |
|------|-------------|
| u100 | Owner only operation |
| u101 | Product not found |
| u102 | Already exists |
| u103 | Product expired |
| u104 | Invalid temperature |

