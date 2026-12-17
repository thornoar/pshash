## Synopsis

`pshash` is a hash-based format-preserving encryption algorithm. Its main purpose is to serve as a deterministic password generator.

In its main mode of operation, the program accepts three arguments:
- the _public key_ $p$;
- the _secret key_ $k$;
- the _source configuration_ $\mathfrak{L}$ (see the corresponding [source configuration section](##source-configurations))

The inputs $p$ and $k$ are parsed as arbitrary-precision integers and reduced modulo $N$, where $N$ is the number of all possible distinct passwords derivable from $\mathfrak{L}$. The public and secret keys are parsed differently. For details, see the [key parsing section](##key-parsing).

Then the keys $p$ and $k$ are used to produce $k' = E(p, k)$, where $E : [N] \times [N] \to [N]$ is a format-preserving block cipher constructed using a Feistel scheme, using the BLAKE2b keyed hash function as PRF.

Finally, the number $k'$ is used to select a password $h$ from the currently used source configuration: $h = \mathcal{MC}(\mathfrak{L}, k')$, where $\mathcal{MC}$ is a decoding function that makes a password selection based on a key in $[N]$. The program then returns the string $h$.

## Key Parsing

## Source Configurations
