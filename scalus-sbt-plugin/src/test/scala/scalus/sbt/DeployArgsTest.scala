package scalus.sbt

import org.scalatest.funsuite.AnyFunSuite

class DeployArgsTest extends AnyFunSuite {

    private val required = Seq("MyContract", "--blockfrost-key", "key", "--mnemonic", "words")
    private val preprod = Seq("--network", "preprod")
    private val url = "https://cardano-preprod.blockfrost-m1.dmtr.host"

    test("--blockfrost-url selects the host of a Blockfrost-compatible API") {
        val args =
            ScalusSbtPlugin.parseDeployArgs(required ++ preprod ++ Seq("--blockfrost-url", url), Map.empty)
        assert(args.blockfrostUrl.contains(url))
    }

    test("BLOCKFROST_URL is used when --blockfrost-url is absent") {
        val args = ScalusSbtPlugin.parseDeployArgs(required ++ preprod, Map("BLOCKFROST_URL" -> url))
        assert(args.blockfrostUrl.contains(url))
    }

    test("without a URL the deploy uses the default host of the network") {
        val args = ScalusSbtPlugin.parseDeployArgs(required, Map.empty)
        assert(args.blockfrostUrl.isEmpty)
        assert(args.network == "preview")
    }

    // CI sets a variable that has no value to the empty string
    test("an empty BLOCKFROST_URL is the same as no URL") {
        val args = ScalusSbtPlugin.parseDeployArgs(required, Map("BLOCKFROST_URL" -> ""))
        assert(args.blockfrostUrl.isEmpty)
    }

    // The URL selects the chain, so the default network must not describe it
    test("a URL without a network is an error") {
        val error = intercept[RuntimeException] {
            ScalusSbtPlugin.parseDeployArgs(required, Map("BLOCKFROST_URL" -> url))
        }
        assert(error.getMessage.contains("--network"))
    }

    test("CARDANO_NETWORK names the network of a URL") {
        val env = Map("BLOCKFROST_URL" -> url, "CARDANO_NETWORK" -> "preprod")
        assert(ScalusSbtPlugin.parseDeployArgs(required, env).network == "preprod")
    }
}
