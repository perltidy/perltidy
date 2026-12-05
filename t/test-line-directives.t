# Test that -dbc and -dac keep the comments which perl reads as line
# directives, such as '# line 42 "foo.pl"', which set the line number and
# file name used by warn, die, caller, __LINE__ and __FILE__.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
#!/usr/bin/perl
# a comment
#line 100 "foo.pl"
warn "oops";
  # line 7 "not a directive, since it does not start in column 1"
# line 20
warn "two";
## no critic
EOS

my $expect = <<'EOS';
#!/usr/bin/perl
#line 100 "foo.pl"
warn "oops";
# line 20
warn "two";
## no critic
EOS

my @cases = (
    [ '-dbc',          $expect ],
    [ '-dac',          $expect ],
    [ '-io -dbc',      $expect ],
    [ '--mangle -dac', <<'EOS' ],
#!/usr/bin/perl
#line 100 "foo.pl"
warn"oops";
# line 20
warn"two";
## no critic
EOS
);

plan tests => scalar(@cases);

foreach my $case (@cases) {
    my ( $params, $expect_output ) = @{$case};
    my $output;
    my $stderr_string;
    Perl::Tidy::perltidy(
        argv        => "-npro $params",
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
    );
    is( $output, $expect_output, "line directives kept with $params" );
}
