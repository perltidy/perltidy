# Test that -ame and -cscw do not add lines after a line which starts a
# here-doc: these lines would go into the text of the here-doc.  They are
# still added after other lines.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (
    {
        name   => 'add missing else',
        params => [qw( -ame -wme )],
        source => <<'EOS',
if ($x) { print <<EOT }
first
EOT
elsif ($y) { print <<EOT }
second
EOT
if ($x) { print "a\n" }
elsif ($y) { print "b\n" }
print <<EOT;
c
EOT
EOS
        expect => <<'EOS',
if ($x) { print <<EOT }
first
EOT
elsif ($y) { print <<EOT }
second
EOT
if    ($x) { print "a\n" }
elsif ($y) { print "b\n" }
else {
    ##FIXME - added with perltidy -ame
}
print <<EOT;
c
EOT
EOS
        messages =>
          [ qr/^4: No else block\n/m, qr/^8: Adding missing else block\n/m, ],
    },
    {
        name   => 'closing side comment warnings',
        params => [qw( -csc -cscw -csci=1 -nts )],
        source => <<'EOS',
if ($x) {
    print <<EOT; } ## end if (old)
first
EOT
if ($y) {
    print "second\n";
} ## end if (old)
EOS
        expect => <<'EOS',
if ($x) {
    print <<EOT; } ## end if (old)
first
EOT
if ($y) {
    print "second\n";
} ## end if ($y)
## perltidy -cscw : ## end if (old)
EOS
        messages => [
            qr/^2: perltidy -cscw kept, as a here-doc follows/m,
            qr/^7: perltidy -cscw replaced: ## end if \(old\)\n/m,
        ],
    },
);

plan tests => 4 * @cases;

sub tidy {
    my ( $input, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @params ],
        source      => \$input,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return ( $output, $errorfile_string );
} ## end sub tidy

# Note: the messages above end with \n rather than $: with perl 5.8.1, $
# ignores the /m of a qr// pattern and only matches at the end of the string.
foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my ( $first, $errors ) = tidy( $case->{source}, @params );
    my ($second) = tidy( $first, @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $case->{expect}, "$case->{name}: second run" );
    foreach my $message ( @{ $case->{messages} } ) {
        like( $errors, $message, "$case->{name}: message" );
    }
}
