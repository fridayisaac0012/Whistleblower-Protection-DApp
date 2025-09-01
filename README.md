# 🛡️ Whistleblower Protection DApp

A decentralized application built on Stacks blockchain that enables anonymous evidence submissions with smart contract incentives for whistleblowers and verifiers.

## 🌟 Features

- 🔒 **Anonymous Submissions** - Submit evidence anonymously using cryptographic hashes
- 💰 **Reward System** - Earn STX tokens for valid submissions and accurate verifications  
- 🔍 **Decentralized Verification** - Community-driven evidence verification process
- 🛡️ **Protection Mechanism** - Hash-based identity protection for whistleblowers
- ⚖️ **Fair Distribution** - Automatic reward distribution based on verification outcomes

## 🚀 How It Works

### For Whistleblowers
1. **Submit Evidence**: Create a hash of your identity and evidence, submit with reward pool
2. **Wait for Verification**: Community verifiers review and vote on your submission
3. **Claim Rewards**: If verified as valid, claim 70% of the reward pool anonymously

### For Verifiers  
1. **Stake Tokens**: Put STX at risk to participate in verification process
2. **Review Cases**: Examine submitted evidence and vote on validity
3. **Earn Rewards**: Get stake back plus share of 30% verifier pool for correct votes

## 📋 Contract Functions

### 🔐 Core Functions

- `submit-case` - Submit anonymous evidence with reward pool
- `verify-case` - Verify submitted cases by staking tokens
- `claim-submitter-reward` - Claim rewards for verified submissions
- `claim-verifier-reward` - Claim rewards for accurate verification

### 📊 Read Functions

- `get-case` - Retrieve case information
- `get-case-rewards` - View reward distribution details
- `get-verifier-info` - Check verifier participation
- `get-contract-balance` - View total contract balance

## 🛠️ Usage Examples

### Submit a Case
```clarity
(contract-call? .whistleblower-protection submit-case 
  0x1234... ;; submitter hash
  0x5678... ;; evidence hash  
  u5000000) ;; reward amount (5 STX)
