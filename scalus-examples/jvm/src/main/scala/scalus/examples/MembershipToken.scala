package scalus.examples

import scalus.*
import scalus.compiler.Options
import scalus.uplc.PlutusV3
import scalus.uplc.builtin.Builtins.unBData
import scalus.cardano.onchain.plutus.prelude.*
import scalus.cardano.onchain.plutus.v3.*

// ============================================================================
// DATA MODELS
// ============================================================================

/** Script parameter: the allowlist commitment.
  *
  * The depth belongs to the commitment. A verifier that took the depth from the proof would accept
  * the 64-byte preimage of an internal node as an element.
  *
  * @param merkleRoot
  *   root hash of the Merkle tree of member key hashes
  * @param depth
  *   depth of that tree (`MerkleTree.depth` off-chain)
  */
case class MembershipParams(merkleRoot: ByteString, depth: BigInt) derives FromData, ToData

/** Datum stored with the deposit UTxO at the script's spending address.
  *
  * @param depositor
  *   public key hash of the member who deposited
  */
case class MembershipDatum(depositor: ByteString) derives FromData, ToData

@Compile
object MembershipDatum {
    given Eq[MembershipDatum] = Eq.derived
}

/** Redeemer for the membership token validator.
  *
  *   - Mint: provide a Merkle proof to mint a membership token + create deposit
  *   - Burn: burn the membership token and reclaim the deposit
  */
enum MembershipRedeemer derives FromData, ToData:
    case Mint(proof: Data)
    case Burn

// ============================================================================
// VALIDATOR
// ============================================================================

/** Membership token validator parameterized by [[MembershipParams]]: the Merkle root and the tree
  * depth.
  *
  * Both are baked into the script at deployment time. This single validator handles both minting
  * and spending purposes:
  *
  * '''Minting:'''
  *   - On `Mint(proof)`: verifies the signer is in the Merkle tree, mints exactly 1 token with
  *     tokenName = signer's pkh, and requires a deposit UTxO at the script address.
  *   - On `Burn`: verifies exactly 1 token is burned (quantity = -1).
  *
  * '''Spending (deposit withdrawal):'''
  *   - On `Burn`: verifies the membership token (policyId = own script hash, tokenName = depositor)
  *     is burned, releasing the deposit.
  */
@Compile
object MembershipTokenValidator extends DataParameterizedValidator {
    import scalus.cardano.onchain.plutus.crypto.tree.MerkleTree

    inline override def mint(
        param: Data,
        redeemer: Data,
        policyId: PolicyId,
        txInfo: TxInfo
    ): Unit = {
        val action = redeemer.to[MembershipRedeemer]
        action match
            case MembershipRedeemer.Mint(proofData) =>
                // The signer is the member being registered. Exactly one required signer is
                // allowed: the ledger orders required signers by key hash, so with two the
                // "first" one would be whichever hash sorts lower, not whoever the builder meant.
                val signer = txInfo.signatories.singleOrFail("Expected exactly one signatory")
                val proof = unBData(proofData)
                val params = param.to[MembershipParams]
                MerkleTree.verifyMembershipAtDepth(
                  params.merkleRoot,
                  signer.hash,
                  params.depth,
                  proof
                )

                // Verify exactly 1 token minted with tokenName = signer's pkh and no other
                // token under this policy
                require(
                  txInfo.mint.hasOnly(policyId, signer.hash, 1),
                  "Must mint exactly 1 membership token and nothing else"
                )

                // Verify deposit UTxO at script address
                val scriptCred = Credential.ScriptCredential(policyId)
                val depositOut = txInfo.outputs.findUniqueOrFail(
                  _.address.credential === scriptCred,
                  "Expected one deposit output"
                )
                require(
                  depositOut.value.getLovelace >= 2_000_000,
                  "Deposit must be at least 2 ADA"
                )
                require(
                  depositOut.hasInlineDatum(MembershipDatum(signer.hash)),
                  "Deposit datum must reference the signer"
                )

            case MembershipRedeemer.Burn =>
                // Verify exactly 1 token burned
                val (_, qty) =
                    txInfo.mint.tokens(policyId).singleOrFail("Expected exactly one burn entry")
                require(qty === BigInt(-1), "Must burn exactly 1 token")
    }

    inline override def spend(
        param: Data,
        datum: Option[Data],
        redeemer: Data,
        txInfo: TxInfo,
        txOutRef: TxOutRef
    ): Unit = {
        val action = redeemer.to[MembershipRedeemer]
        action match
            case MembershipRedeemer.Burn =>
                val depositDatum = datum.getOrFail("Expected datum").to[MembershipDatum]
                val ownInput = txInfo.findInputOrFail(txOutRef).resolved
                val policyId =
                    ownInput.address.credential.scriptHashOrFail("Expected script credential")

                // Verify the membership token is burned
                require(
                  txInfo.mint.quantityOf(policyId, depositDatum.depositor) === BigInt(-1),
                  "Membership token must be burned"
                )
            case _ => fail("Only Burn allowed for spending")
    }
}

// ============================================================================
// CONTRACT COMPILATION
// ============================================================================

private object MembershipTokenCompilation:
    private given Options = Options.release
    lazy val contract = PlutusV3.compile(MembershipTokenValidator.validate)

lazy val MembershipTokenContract = MembershipTokenCompilation.contract
