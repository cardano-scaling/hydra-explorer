Secrets for the NixOS machine configuration.

If you need to change a token:

``` shell
agenix -e github-runner-token.age -i ~/.ssh/your-private-key
```

This opens your editor and you can add a new GitHub personal access token, or token from the "create new self-hosted runner" UI on the cardano-scaling org.

See https://github.com/ryantm/agenix for more instructions how to use.
