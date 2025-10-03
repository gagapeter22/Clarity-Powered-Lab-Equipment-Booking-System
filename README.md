# 🔬 Clarity-Powered Lab Equipment Booking System

A decentralized smart contract system for tokenizing and managing access to laboratory equipment with transparent availability tracking.

## 🌟 Features

- **🛠️ Equipment Registration**: Labs can register their equipment (microscopes, 3D printers, etc.)
- **📅 Time-based Booking**: Book equipment by the hour with automatic availability checking
- **💰 Transparent Pricing**: Hourly rates set by equipment owners
- **🔒 Access Control**: Secure booking system with owner permissions
- **📊 Real-time Availability**: 24-hour slot tracking for each piece of equipment
- **🎫 Access Tokens**: Users receive booking tokens for equipment access
- **⚡ Instant Payments**: STX payments processed automatically

## 🚀 Getting Started

### Prerequisites
- Clarinet CLI installed
- Stacks wallet for testing

### Installation
1. Clone the repository
2. Run `clarinet check` to verify the contract
3. Use `clarinet console` to interact with the contract

## 📋 Contract Functions

### 🔧 Admin Functions
- `register-equipment`: Register new lab equipment
- `toggle-equipment-status`: Enable/disable equipment
- `update-equipment-rate`: Update hourly pricing

### 👤 User Functions
- `book-equipment`: Book equipment for specified hours
- `cancel-booking`: Cancel an active booking
- `get-equipment`: View equipment details
- `get-booking`: View booking information
- `get-equipment-availability`: Check 24-hour availability

## 💡 Usage Examples

### Register Equipment
```clarity
(contract-call? .lab-equipment register-equipment 
  "Electron Microscope" 
  "High-resolution scanning electron microscope" 
  u50)
```

### Book Equipment
```clarity
(contract-call? .lab-equipment book-equipment 
  u1    ;; equipment-id
  u9    ;; start-hour (9 AM)
  u3)   ;; duration (3 hours)
```

### Check Availability
```clarity
(contract-call? .lab-equipment get-equipment-availability u1)
```

## 🏗️ Contract Architecture

The contract manages three core data structures:
- **Equipment Registry**: Stores equipment details and ownership
- **Booking System**: Tracks active and historical bookings
- **Availability Matrix**: 24-hour slot tracking per equipment

## 🔐 Security Features

- Owner-only equipment registration
- User authorization for bookings
- Automatic payment processing
- Booking validation and time slot checking

## 📊 Data Models

### Equipment
- Name and description
- Hourly rate in STX
- Active status
- Owner principal

### Bookings
- Equipment reference
- User principal
- Start/end times
- Total cost
- Active status

## 🎯 Future Enhancements

- Multi-day booking support
- Equipment categories and filtering
- User reputation system
- Advanced scheduling algorithms
- Mobile app integration

## 📄 License

This project is open source and available under the MIT License.

---

*Built with ❤️ using Clarity smart contracts on Stacks blockchain*
