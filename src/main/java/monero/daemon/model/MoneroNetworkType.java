package monero.daemon.model;

import java.util.Locale;

import monero.common.MoneroError;

/**
 * Enumerates daemon networks.
 */
public enum MoneroNetworkType {
  MAINNET(18, 19, 42),
  TESTNET(53, 54, 63),
  STAGENET(24, 25, 36);

  private final int primaryAddressCode;
  private final int integratedAddressCode;
  private final int subaddressCode;

  private MoneroNetworkType(int primaryAddressCode, int integratedAddressCode, int subaddressCode) {
    this.primaryAddressCode = primaryAddressCode;
    this.integratedAddressCode = integratedAddressCode;
    this.subaddressCode = subaddressCode;
  }

  public int getPrimaryAddressCode() {
    return primaryAddressCode;
  }

  public int getIntegratedAddressCode() {
    return integratedAddressCode;
  }
  
  public int getSubaddressCode() {
    return subaddressCode;
  }
  
  public static MoneroNetworkType parse(String networkTypeStr) {
    if (networkTypeStr == null) throw new MoneroError("Cannot parse null network type");
    switch (networkTypeStr.toLowerCase(Locale.ROOT)) {
      case "mainnet": return MoneroNetworkType.MAINNET;
      case "testnet": return MoneroNetworkType.TESTNET;
      case "stagenet": return MoneroNetworkType.STAGENET;
      default: throw new MoneroError("Invalid network type to parse: " + networkTypeStr);
    }
  }
}
