# Test that -dp, -dac and -trp leave the pod after __DATA__ unchanged: the
# program can read it, and some modules read data from their own pod there
# (Opcode, I18N::LangTags::List, Net::LDAP::Constant...).  The pod before
# __DATA__, or after __END__, is still deleted or trimmed.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $data_source = <<'EOS';
my %table = map { /^=item (\w+)/ ? ( $1 => 1 ) : () } <DATA>;

=head1 DESCRIPTION

Reads its table from its pod.

=cut

print join( ',', sort keys %table ), "\n";
__DATA__

=head1 TABLE

=over

=item first

=item second

=back

=cut
EOS

my $end_source = <<'EOS';
print "ok\n";
__END__

=head1 NAME

Documentation only.

=cut
EOS

my $data_expect = <<'EOS';
my %table = map { /^=item (\w+)/ ? ( $1 => 1 ) : () } <DATA>;

print join( ',', sort keys %table ), "\n";
__DATA__

=head1 TABLE

=over

=item first

=item second

=back

=cut
EOS

# Add trailing spaces to the =head1 lines, for -trp
foreach ( $data_source, $data_expect, $end_source ) {
    s/^(=head1 \w+)\n/$1  \n/mg;
}

my $data_trimmed = $data_source;
$data_trimmed =~ s/DESCRIPTION  \n/DESCRIPTION\n/;

my $end_expect = <<'EOS';
print "ok\n";
__END__

EOS

my $end_trimmed = $end_source;
$end_trimmed =~ s/NAME  \n/NAME\n/;

my @cases = (
    [ 'data, -dp',  $data_source, '-dp',  $data_expect ],
    [ 'data, -dac', $data_source, '-dac', $data_expect ],
    [ 'data, -trp', $data_source, '-trp', $data_trimmed ],
    [ 'end, -dp',   $end_source,  '-dp',  $end_expect ],
    [ 'end, -trp',  $end_source,  '-trp', $end_trimmed ],
);

plan tests => scalar(@cases);

foreach my $case (@cases) {
    my ( $name, $source, $param, $expect ) = @{$case};
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', $param ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    is( $output, $expect, $name );
}
