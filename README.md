
Goals
- Transparency: all payroll actions and salary claims are recorded on-chain.
- Simplicity: a single contract, no traits or cross-contract calls.
- Control: role-based access (owner/admin/HR) to manage employees and periods.

Core Concepts
- Employee: a registered principal with metadata (name, department), salary in uSTX, and status.
- Period: an integer that represents a payroll cycle. Admins increment it to open a new cycle.
- Claim: an employee can claim their salary once per current period if active.
- Treasury: the contract holds STX; admins/HR can deposit; the contract pays out during claims.

Roles
- Owner: the deployer; can manage roles and withdraw surplus funds.
- Admin: can manage employees, update settings, and roll periods.
- HR: can add/update/deactivate employees and deposit funds.
- Auditor: read-only by default (no special write privileges)—the chain is the audit log.

Key Operations
- add-employee/update-employee/remove-employee
- fund-treasury (deposit STX into the contract)
- roll-period (advance the payroll period)
- claim-salary (employee self-claim for current period)
- withdraw-surplus (owner-only)

Safety and Constraints
- One claim per employee per period.
- Role checks on admin/HR actions.
- Salary and balances use unsigned integers (uSTX).

Development
- Single .clar contract in `contracts/payaid.clar`.
- No cross-contract calls or traits.
- Run `clarinet check` to validate.

Disclaimer
This example is for demonstration and testing. Review, audit, and adapt before production use.
